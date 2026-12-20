#!/usr/bin/env python3
"""Type code into a set's buffer a word at a time, as a person would.

  type.py set.xtm --send --append "(d1 (sound '(bd sd)))"
  type.py set.xtm --send --old "'(bd sd)" --new "'(bd*2 sd)"

It takes what `extempore buffer` takes and makes the same edits with it, in
small steps: a bracket is closed as it is opened, so the buffer can be read and
evaluated at every one. --send evaluates the code once it is all there. The
person can type elsewhere in the buffer meanwhile. If they change the code which
is being typed, it stops and leaves the rest to them (exit status 1).

The editor's cursor follows the typing, which keeps it on the screen, unless the
person has typed in the last few seconds. --no-show leaves the cursor alone, and
so does a command in $EXTEMPORE_SHOW_UNLESS for as long as it succeeds: one which
asks whether the person is in the editor, say.
"""

import argparse
import os
import re
import shlex
import subprocess
import sys
import time

TOKEN = re.compile(
    r"""(?P<space>\s+)
      | (?P<comment>;[^\n]*|\#\|.*?\|\#)
      | (?P<open>(?:'|`|,@|,)*\#?\()
      | (?P<close>\))
      | (?P<atom>"(?:\\.|[^"\\])*" | \#\\(?:\w+|.) | (?:[^\s()";\\]|\\.)+)""",
    re.VERBOSE | re.DOTALL,
)


class Stopped(Exception):
    pass


def tokens(code: str) -> list[tuple[str, str]]:
    """(kind, text) for each token; raises ValueError if some of it isn't one."""
    found, at = [], 0
    while at < len(code):
        match = TOKEN.match(code, at)
        if not match:
            raise ValueError(f"can't read the code at {code[at : at + 20]!r}")
        found.append((str(match.lastgroup), match[0]))
        at = match.end()
    return found


def balanced(code: str) -> bool:
    depth = 0
    try:
        for kind, _ in tokens(code):
            depth += {"open": 1, "close": -1}.get(kind, 0)
            if depth < 0:
                return False
    except ValueError:
        return False
    return depth == 0


def steps(code: str) -> list[str]:
    """The code as it is after each word is typed, every bracket closed."""
    typed, depth, states = "", 0, []
    for kind, text in tokens(code):
        typed += text
        depth += {"open": 1, "close": -1}.get(kind, 0)
        if kind in ("open", "atom", "comment"):
            gap = "\n" if depth and text.startswith(";") else ""
            states.append(typed + gap + ")" * depth)
    return [*states[:-1], code] if states else [code]


def changed_part(old: str, new: str) -> tuple[int, str, str]:
    """What to retype to turn old into new: (offset in old, old part, new part)."""
    a, b = [t for _, t in tokens(old)], [t for _, t in tokens(new)]
    start = 0
    while start < min(len(a), len(b)) and a[start] == b[start]:
        start += 1
    end = 0
    while end < min(len(a), len(b)) - start and a[-1 - end] == b[-1 - end]:
        end += 1
    was, now = "".join(a[start : len(a) - end]), "".join(b[start : len(b) - end])
    return (
        (len("".join(a[:start])), was, now)
        if balanced(was) and balanced(now)
        else (0, old, new)
    )


def moved(before: str, after: str, at: int, length: int) -> int:
    """Where before[at : at + length] is in after, which someone has edited."""
    same = 0
    while same < min(len(before), len(after)) and before[same] == after[same]:
        same += 1
    if at + length <= same:
        return at
    tail = 0
    while (
        tail < min(len(before), len(after)) - same
        and before[-1 - tail] == after[-1 - tail]
    ):
        tail += 1
    if at >= len(before) - tail:
        return at + len(after) - len(before)
    raise Stopped("what was being typed has been edited, so the rest of it wasn't")


class Buffer:
    def __init__(self, file: str, options: list[str], show: bool) -> None:
        self.file, self.options = file, options
        self.show = show
        self.unless = shlex.split(os.environ.get("EXTEMPORE_SHOW_UNLESS", ""))
        self.asked, self.unwanted = float("-inf"), False
        self.text = self.read()

    def run(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            ["extempore", *args, *self.options],
            capture_output=True,
            check=False,
            encoding="utf-8",
        )

    def following(self) -> bool:
        """Whether the editor's cursor is to follow the next edit."""
        if self.show and self.unless and time.monotonic() - self.asked > 0.5:
            asked = subprocess.run(self.unless, capture_output=True, check=False)
            self.asked, self.unwanted = time.monotonic(), asked.returncode == 0
        return self.show and not self.unwanted

    def read(self) -> str:
        result = self.run("buffer", self.file)
        if result.returncode:
            raise Stopped(result.stderr.strip())
        return result.stdout

    def replace(self, at: int, was: str, now: str) -> int:
        """Replace `was`, which was at an offset, and return where it is now."""
        for _ in range(10):
            text = self.read()
            at = moved(self.text, text, at, len(was))
            self.text = text
            # enough of what is around it to be the only such text
            left, right = at, at + len(was)
            while left == right or text.count(text[left:right]) > 1:
                if left == 0 and right == len(text):
                    raise Stopped("the buffer is empty")
                left, right = (
                    max(0, left - 8),
                    right if left else min(len(text), right + 8),
                )
            end = at + len(was)
            new = text[left:at] + now + text[end:right]
            show = ["--show"] if self.following() else []
            result = self.run(
                "buffer", self.file, "--old", text[left:right], "--new", new, *show
            )
            if result.returncode == 0:
                self.text = text[:at] + now + text[end:]
                return at
        raise Stopped(result.stderr.strip())


def main() -> int:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("file")
    parser.add_argument("--append", metavar="CODE", help="type this at the end")
    parser.add_argument(
        "--old", metavar="TEXT", help="replace this, which is in the buffer once,"
    )
    parser.add_argument("--new", metavar="CODE", help="with this")
    parser.add_argument("--send", action="store_true", help="then evaluate it")
    parser.add_argument(
        "--no-show",
        dest="show",
        action="store_false",
        help="leave the editor's cursor where it is",
    )
    parser.add_argument(
        "--as", dest="name", default="claude", help="who the eval is from [%(default)s]"
    )
    parser.add_argument("--port", help="the extempore's nREPL port")
    parser.add_argument(
        "--speed", type=float, default=30, help="characters a second [%(default)s]"
    )
    parser.add_argument(
        "--within",
        type=float,
        default=6,
        help="seconds it may take at most [%(default)s]",
    )
    args = parser.parse_args()
    if (args.append is None) == (args.old is None) or (args.old is None) != (
        args.new is None
    ):
        parser.error("give --append, or --old and --new")

    buffer = Buffer(args.file, ["--port", args.port] if args.port else [], args.show)
    if args.append is not None:
        new = args.append.strip()
        gap = (
            ""
            if not buffer.text.strip()
            else "\n" * (2 - min(2, len(buffer.text) - len(buffer.text.rstrip("\n"))))
        )
        at, was, lead, trail = len(buffer.text), "", gap, "\n"
    else:
        if buffer.text.count(args.old) != 1:
            raise Stopped(
                f"that text is in the buffer {buffer.text.count(args.old)} times, not once"
            )
        offset, was, new = changed_part(args.old, args.new)
        at, lead, trail = buffer.text.index(args.old) + offset, "", ""
    if not balanced(new):
        raise Stopped("the brackets in that don't match")

    states = steps(new)
    pace = min(1 / args.speed, args.within / max(1, len(new)))
    due = time.monotonic()
    typed = 0
    for state in states:
        now = lead + state + trail
        at = buffer.replace(at, was, now)
        was = now
        # in time with the whole, however long the edits themselves take
        due += pace * max(0, len(state) - typed)
        typed = len(state)
        time.sleep(max(0, due - time.monotonic()))

    at += len(lead)
    line = buffer.text.count("\n", 0, at) + 1
    last = line + new.count("\n")
    print(f"edited {args.file}:{line}" + (f"-{last}" if last > line else ""))
    if not args.send:
        return 0

    # the top-level forms it is in: its own, or the one around it. Only the form
    # it is in is looked at, as the person may be half way through another.
    top = buffer.text.rfind("\n(", 0, at) + 1
    depth = 0 if args.old is None or balanced(buffer.text[top:at]) else 1
    starts, offset = [at] if depth else [], at
    for kind, text in tokens(new) if not depth else []:
        if depth == 0 and kind in ("open", "atom"):
            starts.append(offset)
        depth += {"open": 1, "close": -1}.get(kind, 0)
        offset += len(text)
    for start in starts:
        place = ["--line", str(buffer.text.count("\n", 0, start) + 1)]
        place += ["--column", str(start - buffer.text.rfind("\n", 0, start))]
        result = buffer.run(
            "send", "--as", args.name, "--file", args.file, "--buffer", *place
        )
        print(result.stdout + result.stderr, end="")
        if result.returncode:
            return result.returncode
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (Stopped, ValueError) as problem:
        sys.exit(f"type.py: {problem}")
