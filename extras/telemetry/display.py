#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = []
# ///
"""Draw what a running extempore is doing, in a terminal.

Extempore sends its telemetry as OSC over UDP (include/Telemetry.h has the
messages). This listens for it and draws the spectrum and level of the audio
output, a lane for each function which is being called back, and the code as it
is evaluated. Run it in a terminal pane:

    extras/telemetry/display.py

and start extempore with --telemetry, or evaluate (sys:telemetry-start) in one
which is already running.

It draws with block characters in 24-bit colour, and asks the terminal to show
each frame whole (synchronised output), which terminals without it ignore.
"""

import argparse
import math
import os
import re
import select
import shutil
import signal
import socket
import struct
import sys
import time
from collections import deque
from dataclasses import dataclass, field

FPS = 60
BLOCKS = " ▁▂▃▄▅▆▇█"

# where the telemetry goes by default, and its bands (include/Telemetry.h)
DEFAULT_PORT = 7770
LOW_HZ = 30.0
HIGH_HZ = 16000.0

# Music has less energy the higher you go, so a spectrum drawn as measured is
# a slope with nothing on the right. This many dB per octave, pivoting at
# 1 kHz, is added for the display: pink noise then draws flat.
TILT_DB_PER_OCTAVE = 3.0
SPECTRUM_FLOOR_DB = -70.0
LEVEL_FLOOR_DB = -60.0

# how fast the bars fall, in dB per second (they rise at once)
FALL_DB_PER_SECOND = 90.0

# A lane shows this many seconds either side of now: more of the past, where
# the rhythm of what has just sounded is, than of the future, which a temporal
# recursion only knows a callback or two ahead.
PAST_SECONDS = 3.0
FUTURE_SECONDS = 1.5
# how wide a callback's mark is, in columns, and how long its lane's name
# stays lit after it
MARK_COLUMNS = 0.75
FLASH_SECONDS = 0.25
# callbacks which get no lane: the note-offs an instrument schedules for itself,
# and the studio's clock
HIDDEN = re.compile(r"^(xtm_|studio:tick$)")
ANONYMOUS = "(lambda)"

RESET = "\x1b[0m"
ESCAPES = re.compile(r"\x1b\[[0-9;?]*[A-Za-z]")
DIM = "\x1b[38;2;110;110;120m"
BRIGHT = "\x1b[38;2;230;230;235m"
GOOD = "\x1b[38;2;120;200;140m"
BAD = "\x1b[38;2;240;100;100m"
BUSY = "\x1b[38;2;240;200;110m"

# the spectrum's colours, bottom row to top
LOW_COLOUR = (40, 130, 200)
HIGH_COLOUR = (250, 120, 170)

# a colour for each lane, in the order they appear
LANE_COLOURS = [
    (250, 180, 90),
    (120, 200, 230),
    (240, 130, 170),
    (150, 220, 140),
    (190, 160, 250),
    (240, 220, 120),
]
LEFT_BLOCKS = " ▏▎▍▌▋▊▉█"


# --- OSC ---------------------------------------------------------------------


def osc_string(data: bytes, offset: int) -> tuple[str, int]:
    """The NUL-terminated, 4-byte-padded string at offset, and where the next
    thing starts."""
    end = data.index(b"\0", offset)
    return data[offset:end].decode("utf-8", "replace"), (end + 4) & ~3


def osc_message(data: bytes) -> tuple[str, list]:
    """An OSC message's address and arguments."""
    address, offset = osc_string(data, 0)
    tags, offset = osc_string(data, offset)
    args: list = []
    for tag in tags[1:]:
        match tag:
            case "f":
                args.append(struct.unpack_from(">f", data, offset)[0])
                offset += 4
            case "i":
                args.append(struct.unpack_from(">i", data, offset)[0])
                offset += 4
            case "h":
                args.append(struct.unpack_from(">q", data, offset)[0])
                offset += 8
            case "d":
                args.append(struct.unpack_from(">d", data, offset)[0])
                offset += 8
            case "s":
                value, offset = osc_string(data, offset)
                args.append(value)
            case "T":
                args.append(True)
            case "F":
                args.append(False)
            case _:
                raise ValueError(f"OSC type {tag!r} in {address}")
    return address, args


# --- what has been heard -----------------------------------------------------


@dataclass
class Eval:
    ident: int
    code: str
    status: str = "running"  # or "ok", "error"
    detail: str = ""


@dataclass
class Lane:
    """One function which is being called back."""

    name: str
    colour: tuple[int, int, int]
    args: str = ""
    # when each callback is for, by this program's clock, oldest first
    due: deque[float] = field(default_factory=lambda: deque(maxlen=512))


@dataclass
class State:
    bands: list[float] = field(default_factory=list)  # dB, as received
    shown: list[float] = field(default_factory=list)  # dB, per column, as drawn
    rms: float = -100.0
    peak: float = -100.0
    shown_peak: float = -100.0
    evals: list[Eval] = field(default_factory=list)
    lanes: dict[str, Lane] = field(default_factory=dict)  # in the order they appeared
    lanes_made: int = 0
    heard: float = 0.0  # when the last message arrived


MAX_EVALS = 50


def apply(state: State, address: str, args: list, now: float) -> None:
    """Take one message into the state."""
    state.heard = now
    match address:
        case "/extempore/audio/spectrum":
            state.bands = args
        case "/extempore/audio/level":
            state.rms, state.peak = args[0], args[1]
        case "/extempore/eval/start":
            state.evals.append(Eval(args[0], args[1]))
            del state.evals[:-MAX_EVALS]
        case "/extempore/eval/done":
            for entry in reversed(state.evals):
                if entry.ident == args[0]:
                    entry.status = args[1]
                    entry.detail = args[2] if len(args) > 2 else ""
                    break
        case "/extempore/callback":
            name, _runs_in, due_in, arguments = args
            if HIDDEN.match(name):
                return
            name = name or ANONYMOUS
            if name not in state.lanes:
                colour = LANE_COLOURS[state.lanes_made % len(LANE_COLOURS)]
                state.lanes[name] = Lane(name, colour)
                state.lanes_made += 1
            lane = state.lanes[name]
            lane.args = arguments.removeprefix("(").removesuffix(")")
            lane.due.append(now + due_in)


def forget(state: State, now: float) -> None:
    """Drop the callbacks which have left the lanes, and the lanes with none
    left: a function which has stopped calling itself back."""
    for name, lane in list(state.lanes.items()):
        while lane.due and lane.due[0] < now - PAST_SECONDS:
            lane.due.popleft()
        if not lane.due:
            del state.lanes[name]


# --- drawing -----------------------------------------------------------------


def band_hz(position: float, count: int) -> float:
    """The frequency at a (fractional) band position."""
    return LOW_HZ * (HIGH_HZ / LOW_HZ) ** (position / count)


def columns_from_bands(bands: list[float], width: int) -> list[float]:
    """The bands stretched (or squeezed) to one level per column, tilted for
    the display."""
    if not bands or width <= 0:
        return [SPECTRUM_FLOOR_DB] * max(width, 0)
    count = len(bands)
    levels = []
    for column in range(width):
        position = (column + 0.5) * count / width - 0.5
        low = min(max(math.floor(position), 0), count - 1)
        high = min(low + 1, count - 1)
        mix = min(max(position - low, 0.0), 1.0)
        level = bands[low] * (1.0 - mix) + bands[high] * mix
        if width < count:
            # several bands to a column: don't lose a peak between samples
            first = int(column * count / width)
            last = max(int((column + 1) * count / width), first + 1)
            level = max(level, *bands[first:last])
        tilt = TILT_DB_PER_OCTAVE * math.log2(band_hz(position + 0.5, count) / 1000.0)
        levels.append(level + tilt)
    return levels


def fall(shown: list[float], target: list[float], elapsed: float) -> list[float]:
    """Bars rise at once and fall at a steady rate."""
    if len(shown) != len(target):
        return list(target)
    drop = FALL_DB_PER_SECOND * elapsed
    return [max(new, old - drop) for old, new in zip(shown, target)]


def colour(row: int, height: int) -> str:
    mix = row / max(height - 1, 1)
    red, green, blue = (
        round(low + (high - low) * mix) for low, high in zip(LOW_COLOUR, HIGH_COLOUR)
    )
    return f"\x1b[38;2;{red};{green};{blue}m"


def spectrum_rows(levels: list[float], height: int) -> list[str]:
    """The spectrum as lines of block characters, top row first."""
    span = -SPECTRUM_FLOOR_DB
    eighths = [
        round(min(max((level - SPECTRUM_FLOOR_DB) / span, 0.0), 1.0) * height * 8)
        for level in levels
    ]
    rows = []
    for row in range(height - 1, -1, -1):
        cells = "".join(BLOCKS[min(max(value - row * 8, 0), 8)] for value in eighths)
        rows.append(colour(row, height) + cells)
    return rows


def level_row(rms: float, peak: float, width: int) -> str:
    """One meter: a bar for the RMS level, a tick for the peak."""
    label = f" {rms:6.1f} dB" if rms > LEVEL_FLOOR_DB else "    -inf dB"
    if width < 3 * len(label):
        label = ""  # a narrow pane is all meter
    room = max(width - len(label), 1)

    def place(level: float) -> int:
        return round(
            min(max((level - LEVEL_FLOOR_DB) / -LEVEL_FLOOR_DB, 0.0), 1.0) * room
        )

    filled = place(rms)
    tick = min(place(peak), room - 1)
    cells = ["━" if i < filled else " " for i in range(room)]
    hot = peak > -1.0
    if peak > LEVEL_FLOOR_DB:
        cells[tick] = "┃"
    bar = "".join(cells)
    tint = BAD if hot else GOOD
    return (
        tint
        + bar[:tick]
        + (BAD if hot else BRIGHT)
        + bar[tick : tick + 1]
        + DIM
        + bar[tick + 1 :]
        + DIM
        + label
    )


def one_line(text: str) -> str:
    return " ".join(text.split())


def clip(text: str, width: int) -> str:
    return text if len(text) <= width else text[: max(width - 1, 0)] + "…"


def eval_rows(evals: list[Eval], width: int, height: int) -> list[str]:
    """The newest evals, the latest at the bottom. An error keeps a line for
    what went wrong."""
    rows: list[str] = []
    for age, entry in enumerate(reversed(evals)):
        mark, tint = {
            "running": ("…", BUSY),
            "ok": ("✓", GOOD),
            "error": ("✗", BAD),
        }.get(entry.status, ("?", DIM))
        text = BRIGHT if age == 0 else DIM
        lines = [f"{tint}{mark} {text}{clip(one_line(entry.code), width - 2)}"]
        if entry.status == "error" and entry.detail:
            lines.append(f"  {BAD}{clip(one_line(entry.detail), width - 2)}")
        if len(rows) + len(lines) > height:
            break
        rows = lines + rows
    return [""] * (height - len(rows)) + rows


def shade(colour: tuple[int, int, int], brightness: float) -> str:
    red, green, blue = (round(min(part * brightness, 255)) for part in colour)
    return f"\x1b[38;2;{red};{green};{blue}m"


def timeline(lane: Lane, width: int, now: float) -> str:
    """A lane's callbacks as marks on a strip of time: the past to the left of
    a line for now, the future to the right, each mark moving left as its time
    comes and goes. Marks are placed to an eighth of a column."""
    per_second = width / (PAST_SECONDS + FUTURE_SECONDS)
    now_column = PAST_SECONDS * per_second
    covered = [False] * (width * 8)
    for due in lane.due:
        start = round((now_column + (due - now) * per_second) * 8)
        for eighth in range(
            max(start, 0), min(start + round(MARK_COLUMNS * 8), width * 8)
        ):
            covered[eighth] = True
    cells = []
    for column in range(width):
        eighths = covered[column * 8 : column * 8 + 8]
        count = sum(eighths)
        if count == 0:
            cells.append(DIM + "│" if column == int(now_column) else " ")
            continue
        # what is to come is dim; what has sounded starts bright and fades
        if column > now_column:
            brightness = 0.55
        else:
            brightness = 0.35 + 0.65 * (column + 1) / (now_column + 1)
        if all(eighths[:count]):  # filled from its left edge
            glyph = LEFT_BLOCKS[count]
        elif all(eighths[8 - count :]):  # from its right: the left block, reversed
            glyph = "\x1b[7m" + LEFT_BLOCKS[8 - count] + "\x1b[27m"
        else:
            glyph = "█" if count > 4 else "▌"
        cells.append(shade(lane.colour, brightness) + glyph)
    # a callback too far off to be on the strip yet: say how long it will be
    coming = [due - now for due in lane.due if due > now]
    if coming and min(coming) > FUTURE_SECONDS:
        wait = f"{min(coming):.0f}s"
        if len(wait) < width - int(now_column) - 1:
            cells[width - len(wait) :] = [DIM + wait]
    return "".join(cells)


def lane_rows(lanes: list[Lane], width: int, height: int, now: float) -> list[str]:
    """A row for each lane: its name, lit as each callback's time comes; its
    arguments; and its timeline."""
    if height <= 0 or not lanes:
        return []
    # with more lanes than rows, the ones with the latest news
    latest = {
        lane.name for lane in sorted(lanes, key=lambda lane: lane.due[-1])[-height:]
    }
    shown = [lane for lane in lanes if lane.name in latest]
    name_width = min(max(len(lane.name) for lane in shown), max(width // 4, 4))
    args_width = (
        min(max(len(lane.args) for lane in shown), width // 5) if width >= 60 else 0
    )
    strip_width = width - name_width - 1 - (args_width + 1 if args_width else 0)
    rows = []
    for lane in shown:
        sounded = [due for due in lane.due if due <= now]
        lit = max(1.0 - (now - sounded[-1]) / FLASH_SECONDS, 0.0) if sounded else 0.0
        row = shade(lane.colour, 0.6 + 0.9 * lit) + clip(lane.name, name_width).ljust(
            name_width
        )
        if args_width:
            row += " " + DIM + clip(lane.args, args_width).ljust(args_width)
        if strip_width >= 8:
            row += " " + timeline(lane, strip_width, now)
        rows.append(row)
    return rows


def frame(state: State, width: int, height: int, now: float, port: int) -> str:
    """Everything on screen, as one string to write."""
    if now - state.heard > 2.0:
        port_option = "" if port == DEFAULT_PORT else f"-port {port}"
        port_argument = "" if port == DEFAULT_PORT else f" {port}"
        waiting = [
            "no telemetry yet: start extempore with",
            f"--telemetry{port_option}",
            "or evaluate",
            f"(sys:telemetry-start{port_argument})",
        ]
        top = max((height - len(waiting)) // 2, 0)
        lines = [""] * top + [DIM + clip(line, width).center(width) for line in waiting]
        lines += [""] * (height - len(lines))
    else:
        # the spectrum and the meter, then the lanes, and the evals in what is
        # left, with three rows kept for them
        spectrum_height = max(min(height // 3, 12), 2)
        lines = spectrum_rows(state.shown, spectrum_height)
        lines.append(level_row(state.rms, state.shown_peak, width))
        lanes = list(state.lanes.values())
        lines += lane_rows(lanes, width, height - len(lines) - 3, now)
        lines += eval_rows(state.evals, width, height - len(lines))
    # Home, then each line and a clear to its end: nothing is erased before it
    # is redrawn, so there is nothing to flicker. A line which fills the width
    # leaves the cursor on its last column, where a clear would take the last
    # character with it.
    body = "\r\n".join(
        line + RESET + ("" if len(ESCAPES.sub("", line)) >= width else "\x1b[K")
        for line in lines[:height]
    )
    return "\x1b[?2026h\x1b[H" + body + "\x1b[?2026l"


# --- running -----------------------------------------------------------------


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument(
        "--port", type=int, default=DEFAULT_PORT, help="the UDP port to listen on"
    )
    parser.add_argument(
        "--host", default="127.0.0.1", help="the address to listen on (0.0.0.0 for any)"
    )
    options = parser.parse_args()

    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    sock.bind((options.host, options.port))
    sock.setblocking(False)

    out = sys.stdout
    state = State()

    def restore(*_: object) -> None:
        out.write("\x1b[?2026l\x1b[?25h\x1b[?1049l")
        out.flush()
        os._exit(0)

    signal.signal(signal.SIGINT, restore)
    signal.signal(signal.SIGTERM, restore)
    out.write("\x1b[?1049h\x1b[?25l\x1b[2J")

    last = time.monotonic()
    while True:
        deadline = last + 1.0 / FPS
        while (wait := deadline - time.monotonic()) > 0:
            if not select.select([sock], [], [], wait)[0]:
                break
            while True:
                try:
                    data = sock.recv(65536)
                except BlockingIOError:
                    break
                try:
                    apply(state, *osc_message(data), time.monotonic())
                except (ValueError, IndexError, struct.error):
                    pass  # not a message this understands: draw the rest

        now = time.monotonic()
        forget(state, now)
        width, height = shutil.get_terminal_size()
        state.shown = fall(
            state.shown, columns_from_bands(state.bands, width), now - last
        )
        state.shown_peak = max(state.peak, state.shown_peak - 20.0 * (now - last))
        last = now
        out.write(frame(state, width, height, now, options.port))
        out.flush()


if __name__ == "__main__":
    main()
