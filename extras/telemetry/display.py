#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = [
#   "tree-sitter>=0.25",
#   "tree-sitter-extempore @ git+https://github.com/extemporelang/tree-sitter-extempore@v0.2.7",
# ]
# ///
"""Draw what a running extempore is doing, in a terminal.

Extempore sends its telemetry as OSC over UDP (include/Telemetry.h has the
messages). This listens for it and draws the spectrum and level of the audio
output, a lane for each name which has events (a function which is being called
back, a pattern), and the code as it is evaluated: the newest eval as it was
written, in the colours of tree-sitter-extempore's highlights, under a line for
each of the few before it, each with a bar in the colour of whoever sent it.
A lane's name is underlined in the lane's colour wherever the code has it, and
lit with the lane as each event starts. Run it in a terminal pane:

    extras/telemetry/display.py

and start extempore with --telemetry, or evaluate (sys:telemetry-start) in one
which is already running.

It has no timer and no clock of its own. Extempore sends a datagram thirty
times a second, an OSC bundle of whatever has happened since the last and then
a frame: its time, and the level and spectrum of its output. Each frame is one
to draw, and where everything is drawn follows from the time it carries.

It draws with block characters in 24-bit colour, and asks the terminal to show
each frame whole (synchronised output), which terminals without it ignore.
"""

import argparse
import functools
import math
import os
import re
import select
import shutil
import signal
import socket
import struct
import sys
import textwrap
from dataclasses import dataclass, field

# The script's dependencies, which uv installs. Run by a Python without them,
# it draws the code in one colour.
try:
    import tree_sitter
    import tree_sitter_extempore
except ImportError:
    tree_sitter = None

# with no telemetry for this long, say how to start it
WAIT_SECONDS = 1.0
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
# how wide the mark where an event starts is, in columns, and how long its
# lane's name stays lit after it
MARK_COLUMNS = 0.75
FLASH_SECONDS = 0.25
MAX_EVENTS = 512  # in one lane

RESET = "\x1b[0m"
ESCAPES = re.compile(r"\x1b\[[0-9;?]*[A-Za-z]")
UNDERLINE = "\x1b[4m"
PLAIN = "\x1b[24m"
DIM = "\x1b[38;2;110;110;120m"
BRIGHT = "\x1b[38;2;230;230;235m"
GOOD = "\x1b[38;2;120;200;140m"
METER = GOOD
BAD = "\x1b[38;2;240;100;100m"
BUSY = "\x1b[38;2;240;200;110m"

# the spectrum's colours, bottom row to top
SPECTRUM_COLOURS = [(40, 130, 200), (250, 120, 170)]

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

# a colour for each client which sends evals, in the order they appear: none
# of them a colour an eval's mark has
CLIENT_COLOURS = [
    (225, 225, 235),
    (110, 150, 250),
    (250, 150, 70),
    (200, 130, 250),
]

# The newest eval has this many rows for its code, and this many of the evals
# before it have a row each.
NEWEST_ROWS = 10
OLDER_EVALS = 3

# The colour of each of the scopes highlights.scm gives the code (they are
# Helix's): a scope takes the colour of the longest of these it starts with.
CODE = "\x1b[38;2;205;205;215m"
THEME = {
    "comment": (125, 125, 138),
    "punctuation": (140, 140, 152),
    "keyword": (190, 160, 250),
    "function": (120, 200, 230),
    "operator": (120, 200, 230),
    "string": (150, 220, 140),
    "string.special.symbol": (250, 180, 90),
    "constant": (250, 180, 90),
    "type": (240, 220, 120),
    "constructor": (240, 220, 120),
    "variable.parameter": (240, 160, 190),
}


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


def osc_packet(data: bytes) -> list[tuple[str, list]]:
    """The messages of a datagram, which is one message or a bundle of them."""
    if not data.startswith(b"#bundle\0"):
        return [osc_message(data)]
    messages = []
    offset = 16  # past the bundle's time, which is always "now"
    while offset < len(data):
        (size,) = struct.unpack_from(">i", data, offset)
        messages += osc_packet(data[offset + 4 : offset + 4 + size])
        offset += 4 + size
    return messages


# --- what has been heard -----------------------------------------------------


@dataclass
class Eval:
    process: str  # the Scheme process it runs on, which numbers its own evals
    ident: int
    code: str
    # its client's colour, or None for a client which gave no name
    colour: tuple[int, int, int] | None = None
    status: str = "running"  # or how it ended
    detail: str = ""


@dataclass
class Lane:
    """The events with one name."""

    name: str
    colour: tuple[int, int, int]
    args: str = ""  # the newest event's, as text
    # when each event starts and how long it lasts, in frames of extempore's
    # clock, in the order they arrived
    events: list[tuple[int, int]] = field(default_factory=list)


@dataclass
class State:
    bands: list[float] = field(default_factory=list)  # dB, as received
    shown: list[float] = field(default_factory=list)  # dB, per column, as drawn
    rms: float = -100.0
    peak: float = -100.0
    shown_peak: float = -100.0
    evals: list[Eval] = field(default_factory=list)
    clients: list[str] = field(default_factory=list)  # in the order they appeared
    lanes: dict[str, Lane] = field(default_factory=dict)  # in the order they appeared
    lanes_made: int = 0
    # extempore's clock in frames, how far it moved since the frame before,
    # and its sample rate
    clock: int = 0
    moved: int = 0
    rate: int = 48000


MAX_EVALS = OLDER_EVALS + 1


def argument_text(argument: object) -> str:
    """One of an event's arguments, as Scheme would write it."""
    match argument:
        case bool():
            return "#t" if argument else "#f"
        case float():
            return f"{argument:.6g}"
        case _:
            return str(argument)


def apply(state: State, address: str, args: list) -> None:
    """Take one message into the state."""
    match address:
        case "/extempore/eval/start":
            process, ident, code, *client = args
            colour = None
            if client and client[0]:
                if client[0] not in state.clients:
                    state.clients.append(client[0])
                colour = CLIENT_COLOURS[
                    state.clients.index(client[0]) % len(CLIENT_COLOURS)
                ]
            for entry in state.evals:
                # a process runs one eval at a time, so an earlier one of its
                # own which never said how it ended has ended
                if entry.process == process and entry.status == "running":
                    entry.status = "unknown"
            state.evals.append(Eval(process, ident, code, colour))
            del state.evals[:-MAX_EVALS]
        case "/extempore/eval/done":
            process, ident, status, detail = args
            for entry in reversed(state.evals):
                if (entry.process, entry.ident) == (process, ident):
                    entry.status, entry.detail = status, detail
                    break
        case "/extempore/event":
            name, start, length, *arguments = args
            if name not in state.lanes:
                colour = LANE_COLOURS[state.lanes_made % len(LANE_COLOURS)]
                state.lanes[name] = Lane(name, colour)
                state.lanes_made += 1
            lane = state.lanes[name]
            lane.args = " ".join(argument_text(argument) for argument in arguments)
            lane.events.append((start, length))
            del lane.events[:-MAX_EVENTS]
        case "/extempore/frame":
            clock, state.rate, state.rms, state.peak, *state.bands = args
            if clock < state.clock:
                state.lanes = {}  # another extempore, with another clock
            # a display started late, or one whose extempore stopped for a
            # while, has no last frame to move on from
            state.moved = min(max(clock - state.clock, 0), state.rate // 10)
            state.clock = clock


def move_on(state: State, width: int) -> None:
    """What a frame changes by itself: the bars fall, and the events which
    have left the lanes go, with the lanes which have none left."""
    seconds = state.moved / state.rate
    state.shown = fall(state.shown, columns_from_bands(state.bands, width), seconds)
    state.shown_peak = max(state.peak, state.shown_peak - 20.0 * seconds)
    gone = state.clock - PAST_SECONDS * state.rate
    for name, lane in list(state.lanes.items()):
        lane.events = [
            (start, length) for start, length in lane.events if start + length >= gone
        ]
        if not lane.events:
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
    at = row / max(height - 1, 1) * (len(SPECTRUM_COLOURS) - 1)
    below = min(int(at), len(SPECTRUM_COLOURS) - 2)
    red, green, blue = (
        round(low + (high - low) * (at - below))
        for low, high in zip(SPECTRUM_COLOURS[below], SPECTRUM_COLOURS[below + 1])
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
    tint = BAD if hot else METER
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


def tidy(code: str) -> str:
    """Code as the editor sent it, without what would spoil the drawing: blank
    lines around it, indentation the whole of it shares, tabs and control
    characters."""
    lines = [line.rstrip() for line in code.expandtabs().split("\n")]
    while lines and not lines[0]:
        del lines[0]
    while lines and not lines[-1]:
        del lines[-1]
    return re.sub(r"[\x00-\x09\x0b-\x1f\x7f]", " ", textwrap.dedent("\n".join(lines)))


@functools.cache
def highlighter() -> tuple | None:
    """tree-sitter-extempore's parser and its highlights query."""
    if tree_sitter is None:
        return None
    language = tree_sitter.Language(tree_sitter_extempore.language())
    query = tree_sitter.Query(language, tree_sitter_extempore.HIGHLIGHTS_QUERY)
    return tree_sitter.Parser(language), query


def scope_colour(scope: str | None) -> str:
    parts = scope.split(".") if scope else []
    for count in range(len(parts), 0, -1):
        if rgb := THEME.get(".".join(parts[:count])):
            return "\x1b[38;2;{};{};{}m".format(*rgb)
    return CODE


def byte_colours(code: bytes) -> list[str]:
    """A colour for each byte of some code. Where two captures cover a byte,
    the one of the smaller node has it, and of two on one node the later
    pattern's, as highlights.scm expects."""
    colours = [CODE] * len(code)
    if highlighter() is None:
        return colours
    parser, query = highlighter()
    matches = tree_sitter.QueryCursor(query).matches(parser.parse(code).root_node)
    captures = sorted(
        (node.start_byte - node.end_byte, pattern, node.start_byte, node.end_byte, name)
        for pattern, captured in matches
        for name, nodes in captured.items()
        for node in nodes
    )
    for _, _, start, end, name in captures:
        colours[start:end] = [scope_colour(name)] * (end - start)
    return colours


# A string, a comment or an atom, which is how the reader divides code: an atom
# ends at a bracket, a double quote, a semicolon or whitespace.
TOKENS = re.compile(
    rb'"(?:\\.|[^"\\])*"?|;[^\n]*|#\|.*?(?:\|#|\Z)|[^\s()";]+', re.DOTALL
)


def byte_atoms(code: bytes) -> list[str | None]:
    """For each byte of some code, the atom it is part of, if it is part of
    one: what a lane could be named after. The quote before a quoted symbol
    is no part of it."""
    atoms: list[str | None] = [None] * len(code)
    for token in TOKENS.finditer(code):
        if token.group().startswith((b'"', b";", b"#|")):
            continue
        name = token.group().lstrip(b"'`,@")
        atoms[token.end() - len(name) : token.end()] = [
            name.decode("utf-8", "replace")
        ] * len(name)
    return atoms


@functools.lru_cache(maxsize=MAX_EVALS)
def code_lines(code: str) -> list[list[tuple[str, str, str | None]]]:
    """Code as lines of (colour, text, atom) runs, where a run which is an
    atom has it and any other has None. It is asked for on every frame, and
    worked out once."""
    data = tidy(code).encode()
    marks = list(zip(byte_colours(data), byte_atoms(data)))
    lines: list[list[tuple[str, str, str | None]]] = []
    offset = 0
    for line in data.split(b"\n"):
        runs: list[tuple[str, str, str | None]] = []
        start = 0
        for at in range(1, len(line) + 1):
            if at == len(line) or marks[offset + at] != marks[offset + start]:
                text = line[start:at].decode("utf-8", "replace")
                runs.append((marks[offset + start][0], text, marks[offset + start][1]))
                start = at
        lines.append(runs)
        offset += len(line) + 1
    return lines


def tinted(
    runs: list[tuple[str, str, str | None]], tints: dict[str, str]
) -> list[tuple[str, str]]:
    """The runs as (colour, text), with each atom which is a lane's name in
    that lane's colour."""
    return [(tints.get(atom, tint), text) for tint, text, atom in runs]


def summary_runs(
    lines: list[list[tuple[str, str, str | None]]], tints: dict[str, str], width: int
) -> list[tuple[str, str]]:
    """The start of some code as one line of (colour, text) runs: dim but for
    the lanes' names, each stretch of whitespace one space, and no more of it
    than it takes to fill the width."""
    runs: list[tuple[str, str]] = []
    plain = ""
    length = 0

    def flush() -> None:
        nonlocal plain, length
        text = re.sub(r"\s+", " ", plain)
        text = text.lstrip() if not runs else text
        if text:
            runs.append((DIM, text))
            length += len(text)
        plain = ""

    for line in lines:
        for _, text, atom in line:
            if atom in tints:
                flush()
                runs.append((tints[atom], text))
                length += len(text)
            else:
                plain += text
        plain += "\n"
        if length + len(re.sub(r"\s+", " ", plain)) > width + 1:
            break
    plain = plain.rstrip()
    flush()
    return runs


def clip_runs(runs: list[tuple[str, str]], width: int) -> str:
    """The runs as one string of at most width characters, in their colours."""
    if sum(len(text) for _, text in runs) > width:
        room = max(width - 1, 0)
        kept = []
        for tint, text in runs:
            kept.append((tint, text[:room]))
            room -= len(text[:room])
        runs = [*kept, (DIM, "…" if width > 0 else "")]
    return "".join(
        tint + text + (PLAIN if tint.startswith(UNDERLINE) else "")
        for tint, text in runs
        if text
    )


EVAL_MARKS = {"running": ("…", BUSY), "ok": ("✓", GOOD), "error": ("✗", BAD)}


def client_bar(entry: Eval) -> str:
    """The first column of each of an eval's rows: a thin bar in the colour of
    the client which sent it."""
    return shade(entry.colour, 1.0) + "▎" if entry.colour else " "


def eval_summary(entry: Eval, width: int, tints: dict[str, str]) -> str:
    """One line for an eval which is no longer the newest: its client's bar,
    its mark, the start of its code and, if it went wrong, how."""
    mark, tint = EVAL_MARKS.get(entry.status, ("?", DIM))
    room = width - 3
    failed = entry.status == "error" and entry.detail
    code_room = room // 2 if failed else room
    code = summary_runs(code_lines(entry.code), tints, code_room)
    row = f"{client_bar(entry)}{tint}{mark} {clip_runs(code, code_room)}"
    if failed:
        used = min(sum(len(text) for _, text in code), code_room)
        row += f"  {BAD}{clip(one_line(entry.detail), room - used - 2)}"
    return row


def eval_rows(
    evals: list[Eval], width: int, height: int, tints: dict[str, str]
) -> list[str]:
    """The newest eval as it was written, with a line for what went wrong if
    it failed, under a line each for the few before it. They sit at the
    bottom, each row behind its client's bar. tints has the colour for each
    lane's name."""
    if not evals or height <= 0:
        return [""] * max(height, 0)
    *older, newest = evals
    mark, tint = EVAL_MARKS.get(newest.status, ("?", DIM))
    failed = newest.status == "error" and newest.detail
    code = code_lines(newest.code)
    room = max(min(NEWEST_ROWS, height - (1 if failed else 0)), 1)
    bar = client_bar(newest)
    rows = [clip_runs(tinted(runs, tints), width - 3) for runs in code[:room]]
    if len(code) > room > 1:
        rows[-1] = f"{DIM}… {len(code) - room + 1} more lines"
    rows = [f"{bar}{tint}{mark} {rows[0]}"] + [f"{bar}  {row}" for row in rows[1:]]
    if failed:
        rows.append(f"{bar}  {BAD}{clip(one_line(newest.detail), width - 3)}")
    before = older[len(older) - min(OLDER_EVALS, len(older), height - len(rows)) :]
    rows = [eval_summary(entry, width, tints) for entry in before] + rows
    return [""] * (height - len(rows)) + rows[:height]


def shade(colour: tuple[int, int, int], brightness: float) -> str:
    red, green, blue = (round(min(part * brightness, 255)) for part in colour)
    return f"\x1b[38;2;{red};{green};{blue}m"


def timeline(lane: Lane, width: int, clock: int, rate: int) -> str:
    """A lane's events on a strip of time: the past to the left of a line for
    now, the future to the right, each event moving left as its time comes and
    goes. A mark, placed to an eighth of a column, is where an event starts,
    and a low line after it is how long it lasts."""
    columns_per_frame = width / ((PAST_SECONDS + FUTURE_SECONDS) * rate)
    now_column = PAST_SECONDS * rate * columns_per_frame
    started = [False] * (width * 8)
    lasting = [False] * width
    for start, length in lane.events:
        at = now_column + (start - clock) * columns_per_frame
        first = round(at * 8)
        for eighth in range(
            max(first, 0), min(first + round(MARK_COLUMNS * 8), width * 8)
        ):
            started[eighth] = True
        # the columns whose middle the event covers
        until = at + length * columns_per_frame
        for column in range(
            max(math.ceil(at - 0.5), 0), min(math.ceil(until - 0.5), width)
        ):
            lasting[column] = True
    cells = []
    for column in range(width):
        # what is to come is dim; what has sounded starts bright and fades
        if column > now_column:
            brightness = 0.55
        else:
            brightness = 0.35 + 0.65 * (column + 1) / (now_column + 1)
        eighths = started[column * 8 : column * 8 + 8]
        count = sum(eighths)
        if count == 0:
            if column == int(now_column):
                cells.append(
                    (shade(lane.colour, 1.0) if lasting[column] else DIM) + "│"
                )
            elif lasting[column]:
                cells.append(shade(lane.colour, 0.6 * brightness) + "▂")
            else:
                cells.append(" ")
        elif all(eighths[:count]):  # filled from its left edge
            cells.append(shade(lane.colour, brightness) + LEFT_BLOCKS[count])
        elif all(eighths[8 - count :]):  # from its right: the left block, reversed
            cells.append(
                shade(lane.colour, brightness)
                + "\x1b[7m"
                + LEFT_BLOCKS[8 - count]
                + "\x1b[27m"
            )
        else:
            cells.append(shade(lane.colour, brightness) + ("█" if count > 4 else "▌"))
    return "".join(cells)


def lane_tint(lane: Lane, clock: int, rate: int) -> str:
    """The colour of a lane's name: the lane's, lit as each event starts."""
    started = [start for start, _ in lane.events if start <= clock]
    since = (clock - max(started)) / rate if started else FLASH_SECONDS
    lit = max(1.0 - since / FLASH_SECONDS, 0.0)
    return shade(lane.colour, 0.6 + 0.9 * lit)


def lane_rows(
    lanes: list[Lane], width: int, height: int, clock: int, rate: int
) -> list[str]:
    """A row for each lane: its name, lit as each event starts; the newest
    event's arguments; and its timeline."""
    if height <= 0 or not lanes:
        return []
    shown = lanes[:height]
    name_width = min(max(len(lane.name) for lane in shown), max(width // 4, 4))
    args_width = (
        min(max(len(lane.args) for lane in shown), width // 5) if width >= 60 else 0
    )
    strip_width = width - name_width - 1 - (args_width + 1 if args_width else 0)
    rows = []
    for lane in shown:
        row = lane_tint(lane, clock, rate) + clip(lane.name, name_width).ljust(
            name_width
        )
        if args_width:
            row += " " + DIM + clip(lane.args, args_width).ljust(args_width)
        if strip_width >= 8:
            row += " " + timeline(lane, strip_width, clock, rate)
        rows.append(row)
    return rows


def frame(state: State | None, width: int, height: int, port: int) -> str:
    """Everything on screen, as one string to write. With no state, how to
    start the telemetry."""
    if state is None:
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
        lines += lane_rows(
            lanes, width, height - len(lines) - 3, state.clock, state.rate
        )
        # in the code, a lane's name is underlined and in the colour its lane
        # has it in
        tints = {
            lane.name: UNDERLINE + lane_tint(lane, state.clock, state.rate)
            for lane in lanes
        }
        lines += eval_rows(state.evals, width, height - len(lines), tints)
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


Colour = tuple[int, int, int]


def colours(text: str) -> list[Colour]:
    """The colours in an option: two or more as RRGGBB, with commas between."""
    found = []
    for code in text.split(","):
        digits = code.strip().removeprefix("#")
        if not re.fullmatch("[0-9a-fA-F]{6}", digits):
            raise argparse.ArgumentTypeError(f"{code!r} isn't a colour like #f6821f")
        found.append((int(digits[:2], 16), int(digits[2:4], 16), int(digits[4:], 16)))
    if len(found) < 2:
        raise argparse.ArgumentTypeError("at least two colours are needed")
    return found


def recolour(chosen: list[Colour]) -> None:
    """Draw in these colours: the spectrum runs through them from the bottom,
    the meter has the middle one, and the lanes and the kinds of code take the
    brighter ones in turn. What says how an eval ended, or who sent it, stays
    as it is."""
    SPECTRUM_COLOURS[:] = chosen
    bright = sorted(chosen, key=sum, reverse=True)[: max(2, len(chosen) - 1)]
    LANE_COLOURS[:] = bright
    global METER
    METER = "\x1b[38;2;{};{};{}m".format(*chosen[len(chosen) // 2])
    kinds = [kind for kind in THEME if kind not in ("comment", "punctuation")]
    turns = {
        tint: turn for turn, tint in enumerate(dict.fromkeys(THEME[k] for k in kinds))
    }
    THEME.update({kind: bright[turns[THEME[kind]] % len(bright)] for kind in kinds})


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument(
        "--port", type=int, default=DEFAULT_PORT, help="the UDP port to listen on"
    )
    parser.add_argument(
        "--host", default="127.0.0.1", help="the address to listen on (0.0.0.0 for any)"
    )
    parser.add_argument(
        "--colours",
        type=colours,
        metavar="RRGGBB,RRGGBB,...",
        help="two or more colours to draw in, from the bottom of the spectrum to the top",
    )
    options = parser.parse_args()
    if options.colours:
        recolour(options.colours)

    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    sock.bind((options.host, options.port))
    sock.settimeout(WAIT_SECONDS)

    out = sys.stdout
    state = State()

    def restore(*_: object) -> None:
        out.write("\x1b[?2026l\x1b[?25h\x1b[?1049l")
        out.flush()
        os._exit(0)

    signal.signal(signal.SIGINT, restore)
    signal.signal(signal.SIGTERM, restore)
    out.write("\x1b[?1049h\x1b[?25l\x1b[2J")

    def take(data: bytes) -> bool:
        """Take a datagram's messages into the state. True if one is a
        frame, which is one to draw."""
        try:
            messages = osc_packet(data)
        except (ValueError, IndexError, struct.error):
            return False  # not OSC this understands: draw the rest
        ended = False
        for address, args in messages:
            try:
                apply(state, address, args)
            except (ValueError, TypeError):
                continue  # not the arguments this expects
            ended = ended or address == "/extempore/frame"
        return ended

    while True:
        try:
            ended = take(sock.recv(65536))
        except TimeoutError:
            width, height = shutil.get_terminal_size()
            out.write(frame(None, width, height, options.port))
            out.flush()
            continue
        # A terminal which draws slower than the frames arrive skips some,
        # rather than falling behind: take what is waiting before drawing.
        while select.select([sock], [], [], 0)[0]:
            ended = take(sock.recv(65536)) or ended
        if ended:
            width, height = shutil.get_terminal_size()
            move_on(state, width)
            out.write(frame(state, width, height, options.port))
            out.flush()


if __name__ == "__main__":
    main()
