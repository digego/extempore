"""Telemetry (include/Telemetry.h): the OSC messages a running extempore sends
a display, the evals runtime/nrepl.xtm reports through it and the events
runtime/scheme.xtm and the pattern languages do, and the display
(extras/telemetry/display.py) drawing them."""

from __future__ import annotations

import importlib.util
import itertools
import re
import socket
import struct
import time
import unittest
from pathlib import Path

from harness import Extempore, values

DISPLAY = Path(__file__).parents[2] / "extras" / "telemetry" / "display.py"


def osc(data: bytes) -> tuple[str, list]:
    """An OSC message's address and arguments."""

    def string(at: int) -> tuple[str, int]:
        end = data.index(b"\0", at)
        return data[at:end].decode(), (end + 4) & ~3

    address, at = string(0)
    tags, at = string(at)
    args: list = []
    for tag in tags[1:]:
        if tag == "s":
            value, at = string(at)
        elif tag in "TF":
            value = tag == "T"
        else:
            layout = {"i": ">i", "h": ">q", "f": ">f", "d": ">d"}[tag]
            (value,) = struct.unpack_from(layout, data, at)
            at += struct.calcsize(layout)
        args.append(value)
    return address, args


def error_messages(replies: list[dict]) -> list[str]:
    """The messages of the errors an eval's replies report."""
    return [r["extempore/error"]["message"] for r in replies if "extempore/error" in r]


def error_message(replies: list[dict]) -> str:
    return error_messages(replies)[0]


def plain_lines(frame: str) -> list[str]:
    """A frame the display drew, as lines of text without their colours."""
    return re.sub(r"\x1b\[[0-9;?]*[A-Za-z]", "", frame).split("\r\n")


class Listener:
    """A UDP socket for extempore to send its telemetry to."""

    def __init__(self) -> None:
        self.sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        self.sock.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 1 << 20)
        self.sock.bind(("127.0.0.1", 0))
        self.port = self.sock.getsockname()[1]

    def close(self) -> None:
        self.sock.close()

    def arrivals(self, seconds: float) -> list[tuple[float, bytes]]:
        """Every datagram which arrives in the next SECONDS, with the
        time.monotonic() it arrived at."""
        arrivals = []
        deadline = time.monotonic() + seconds
        while (left := deadline - time.monotonic()) > 0:
            self.sock.settimeout(left)
            try:
                data = self.sock.recv(65536)
            except TimeoutError:
                break
            arrivals.append((time.monotonic(), data))
        return arrivals

    def datagrams(self, seconds: float) -> list[bytes]:
        """Every datagram which arrives in the next SECONDS."""
        return [data for _, data in self.arrivals(seconds)]

    def receive(self, seconds: float) -> list[tuple[str, list]]:
        """Every message which arrives in the next SECONDS."""
        return [osc(data) for data in self.datagrams(seconds)]

    def wait_for(
        self, address: str, match=lambda args: True, timeout: float = 30
    ) -> list:
        """The arguments of the next message to ADDRESS which MATCH accepts."""
        deadline = time.monotonic() + timeout
        while (left := deadline - time.monotonic()) > 0:
            self.sock.settimeout(left)
            try:
                got, args = osc(self.sock.recv(65536))
            except TimeoutError:
                break
            if got == address and match(args):
                return args
        raise TimeoutError(f"no {address} message")


class Telemetry(unittest.TestCase):
    """One extempore, sending to one listener. It has no audio device, so its
    output is silence."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()
        cls.listener = Listener()
        with cls.xtm.client() as c:
            c.request(
                op="eval", code=f'(sys:telemetry-start "127.0.0.1" {cls.listener.port})'
            )

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()
        cls.listener.close()

    def eval(self, code: str) -> list[dict]:
        with self.xtm.client() as c:
            return c.request(op="eval", code=code)

    def eval_events(self, code: str, shown: str | None = None) -> tuple[list, list]:
        """Evaluate CODE, and return the arguments of its start and done
        messages."""
        self.eval(code)
        start = self.listener.wait_for(
            "/extempore/eval/start", lambda a: a[1] == (shown or code)
        )
        done = self.listener.wait_for(
            "/extempore/eval/done", lambda a: a[0] == start[0]
        )
        return start, done

    # --- the audio output -----------------------------------------------

    def test_level_and_spectrum_arrive_many_times_a_second(self) -> None:
        self.listener.receive(0.2)  # whatever was waiting
        messages = self.listener.receive(1.0)
        levels = [
            args for address, args in messages if address == "/extempore/audio/level"
        ]
        spectra = [
            args for address, args in messages if address == "/extempore/audio/spectrum"
        ]
        # sixty a second, but a macOS CI runner wakes the thread so late that
        # it sends ten
        self.assertGreater(len(levels), 5)
        self.assertLess(len(levels), 90)
        self.assertLessEqual(abs(len(levels) - len(spectra)), 1)
        self.assertEqual(levels[-1], [-100.0, -100.0])
        self.assertEqual(spectra[-1], [-100.0] * 64)

    def test_the_time_ends_each_sixtieth_of_a_second(self) -> None:
        self.listener.receive(0.2)
        messages = self.listener.receive(1.0)
        addresses = [address for address, _ in messages]
        times = [args for address, args in messages if address == "/extempore/time"]
        self.assertGreater(len(times), 5)
        # after that moment's level and spectrum, for a display to draw on
        at = addresses.index("/extempore/audio/level")
        self.assertEqual(
            addresses[at : at + 6],
            ["/extempore/audio/level", "/extempore/audio/spectrum", "/extempore/time"]
            * 2,
        )
        (rate,) = values(self.eval("*samplerate*"))
        self.assertEqual({args[1] for args in times}, {int(rate)})

    def test_the_time_is_extempores_clock_and_moves_evenly(self) -> None:
        self.listener.receive(0.5)
        arrived, times = [], []
        for at, data in self.listener.arrivals(2.0):
            address, args = osc(data)
            if address == "/extempore/time":
                arrived.append(at)
                times.append(args[0])
        (now,) = values(self.eval("(now)"))
        (rate,) = values(self.eval("*samplerate*"))
        # (now) was read a moment after the last of them
        self.assertLess(abs(int(now) - times[-1]), int(rate))
        steps = [b - a for a, b in itertools.pairwise(times)]
        self.assertGreaterEqual(min(steps), 0)
        # as far apart as they arrived
        self.assertAlmostEqual(
            (times[-1] - times[0]) / int(rate) / (arrived[-1] - arrived[0]),
            1.0,
            delta=0.15,
        )

    # --- sys:telemetry-send ---------------------------------------------

    def test_send_takes_strings_symbols_numbers_and_booleans(self) -> None:
        self.assertEqual(
            values(
                self.eval(
                    '(sys:telemetry-send "/test/values" "héllo" \'sym 42 1.5 #t #f)'
                )
            ),
            ["#t"],
        )
        self.assertEqual(
            self.listener.wait_for("/test/values"),
            ["héllo", "sym", 42, 1.5, True, False],
        )

    def test_send_widens_an_integer_which_needs_it(self) -> None:
        self.eval('(sys:telemetry-send "/test/wide" 99999999999 -1)')
        self.assertEqual(self.listener.wait_for("/test/wide"), [99999999999, -1])

    def test_send_cuts_a_long_string_short(self) -> None:
        self.eval('(sys:telemetry-send "/test/long" (make-string 5000 #\\a))')
        self.assertEqual(self.listener.wait_for("/test/long"), ["a" * 2048])

    def test_send_does_not_split_a_character(self) -> None:
        # 2047 bytes, then a two-byte character across the limit
        self.eval(
            '(sys:telemetry-send "/test/split" (string-append (make-string 2047 #\\a) "é"))'
        )
        self.assertEqual(self.listener.wait_for("/test/split"), ["a" * 2047])

    def test_send_refuses_what_is_not_an_address(self) -> None:
        self.assertIn(
            "must be an OSC address",
            error_message(self.eval('(sys:telemetry-send "no-slash" 1)')),
        )

    def test_send_refuses_what_it_cannot_encode(self) -> None:
        self.assertIn(
            "argument 2 must be",
            error_message(self.eval('(sys:telemetry-send "/test/list" (list 1 2))')),
        )

    # --- evals ----------------------------------------------------------

    def test_an_eval_is_reported_with_its_code(self) -> None:
        _start, done = self.eval_events("(+ 1 2 ;; three\n   0)")
        self.assertEqual(done[1:], ["ok", ""])

    def test_an_error_is_reported_with_its_message(self) -> None:
        _start, done = self.eval_events("(car 'telemetry-test)")
        self.assertEqual(done[1], "error")
        self.assertIn("car", done[2])

    def test_evals_are_numbered_in_order(self) -> None:
        first, _ = self.eval_events("(+ 10 1)")
        second, _ = self.eval_events("(+ 10 2)")
        self.assertGreater(second[0], first[0])

    def test_a_load_file_is_reported_by_name(self) -> None:
        with self.xtm.client() as c:
            c.request(op="load-file", file="(+ 1 2)", **{"file-name": "piece.xtm"})
        start = self.listener.wait_for(
            "/extempore/eval/start", lambda a: a[1] == "load piece.xtm"
        )
        done = self.listener.wait_for(
            "/extempore/eval/done", lambda a: a[0] == start[0]
        )
        self.assertEqual(done[1:], ["ok", ""])

    def test_an_interrupted_eval_is_reported(self) -> None:
        loop = "(let loop ((i 0)) (set! telemetry-spin i) (loop (+ i 1)))"
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            c.request(op="eval", code="(define telemetry-spin 0)", session=session)
            eval_id = c.send(op="eval", code=loop, session=session)
            start = self.listener.wait_for(
                "/extempore/eval/start", lambda a: a[1] == loop
            )
            c.request(op="interrupt", session=session, **{"interrupt-id": eval_id})
            list(c.responses(eval_id))
        done = self.listener.wait_for(
            "/extempore/eval/done", lambda a: a[0] == start[0]
        )
        self.assertEqual(done[1:], ["interrupted", ""])


class Events(unittest.TestCase):
    """runtime/scheme.xtm sends an event for telemetry:event, and for each
    callback which names its function."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()
        cls.listener = Listener()
        with cls.xtm.client() as c:
            c.request(
                op="eval",
                code="(begin (define (telemetry-noop . args) #t)"
                f" (sys:telemetry-start {cls.listener.port}))",
            )
            (rate,) = values(c.request(op="eval", code="*samplerate*"))
        cls.rate = int(rate)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()
        cls.listener.close()

    def eval(self, code: str) -> list[str]:
        with self.xtm.client() as c:
            replies = c.request(op="eval", code=code)
        self.assertEqual(error_messages(replies), [])
        return values(replies)

    def event(self, code: str, name: str) -> list:
        """Evaluate CODE, which gives the time it used, and return that with
        the arguments of the event called NAME which it sends."""
        (time_used,) = self.eval(code)
        event = self.listener.wait_for("/extempore/event", lambda a: a[0] == name)
        return [int(time_used), *event]

    def test_an_event_has_a_name_time_duration_and_arguments(self) -> None:
        now, _name, start, length, arguments = self.event(
            """(let ((t (now)))
                 (telemetry:event 'section (+ t 1000.4) 2000.6 'coda "b" 3/4)
                 t)""",
            "section",
        )
        # in whole frames
        self.assertEqual((start - now, length), (1000, 2001))
        self.assertEqual(arguments, '(coda "b" 3/4)')

    def test_a_named_callback_is_an_event_when_it_runs(self) -> None:
        now, _name, start, length, arguments = self.event(
            "(let ((t (now))) (callback (+ t 5000) 'telemetry-noop 'a 1) t)",
            "telemetry-noop",
        )
        self.assertEqual((start - now, length), (5000, 0))
        self.assertEqual(arguments, "(a 1)")

    def test_a_piece_can_say_when_its_callbacks_are_due(self) -> None:
        # a temporal recursion called back half a duration before its beat,
        # which it passes itself first
        beat_time, _name, start, _length, _arguments = self.event(
            """(let ((kept telemetry:callback-due)
                     (beat (+ (*metro* 'get-beat) 8)))
                 (set! telemetry:callback-due (lambda (time args) (*metro* (car args))))
                 (callback (+ (now) *samplerate*) 'telemetry-noop beat 'beat)
                 (set! telemetry:callback-due kept)
                 (inexact->exact (round (*metro* beat))))""",
            "telemetry-noop",
        )
        self.assertEqual(start, beat_time)

    def test_only_a_callback_which_names_its_function_is_an_event(self) -> None:
        # one by its function, one unreported, and then one by name
        self.eval(
            """(begin
                 (callback (+ (now) 1000) telemetry-noop 'unnamed)
                 (callback-unreported (+ (now) 1000) 'telemetry-noop 'unreported)
                 (callback (+ (now) 1000) 'telemetry-noop 'last))"""
        )
        _name, _start, _length, arguments = self.listener.wait_for(
            "/extempore/event", lambda a: a[0] == "telemetry-noop"
        )
        self.assertEqual(arguments, "(last)")

    def test_an_unreported_callback_still_runs(self) -> None:
        self.eval(
            """(begin
                 (define telemetry-ran #f)
                 (define (telemetry-mark value) (set! telemetry-ran value))
                 (callback-unreported (now) 'telemetry-mark 'by-name)
                 #t)"""
        )
        deadline = time.monotonic() + 30
        while time.monotonic() < deadline:
            if self.eval("telemetry-ran") == ["by-name"]:
                return
            time.sleep(0.05)
        self.fail("the callback never ran")

    def test_long_arguments_are_cut_short(self) -> None:
        _now, _name, _start, _length, arguments = self.event(
            "(begin (telemetry:event 'long (now) 0 (make-string 500 #\\a)) 0)", "long"
        )
        self.assertLessEqual(len(arguments), 100)

    def test_a_broken_callback_due_still_schedules_the_callback(self) -> None:
        self.eval(
            """(begin
                 (define telemetry-survived #f)
                 (define (telemetry-survive) (set! telemetry-survived #t))
                 (define kept telemetry:callback-due)
                 (set! telemetry:callback-due (lambda (time args) (car 'broken)))
                 (callback (now) 'telemetry-survive)
                 (set! telemetry:callback-due kept)
                 #t)"""
        )
        deadline = time.monotonic() + 30
        while time.monotonic() < deadline:
            if self.eval("telemetry-survived") == ["#t"]:
                return
            time.sleep(0.05)
        self.fail("the callback never ran")

    def test_the_pattern_language_sends_each_note_under_its_patterns_name(
        self,
    ) -> None:
        self.eval('(begin (sys:load "libs/core/pattern-language.xtm") #t)')
        self.listener.receive(0.1)
        # three notes to two beats, the last held for the fourth step
        self.eval("(begin (:> telemetry-pat 2 0 (begin #t) '(60 63 67 |)) #t)")
        (beat,) = self.eval("(inexact->exact (round (*metro* 'dur 1)))")
        events = [
            args
            for address, args in self.listener.receive(3.0)
            if address == "/extempore/event"
        ]
        self.eval("(begin (:| telemetry-pat 2 0 (begin #t) '(60 63 67 |)) #t)")
        # nothing but the pattern's notes: not the callbacks which run it
        self.assertEqual({name for name, *_ in events}, {"telemetry-pat"})
        self.assertGreaterEqual(len(events), 3)
        step = int(beat) // 2
        lengths = {arguments: length for _name, _start, length, arguments in events}
        self.assertEqual(set(lengths), {"(60)", "(63)", "(67)"})
        self.assertAlmostEqual(lengths["(60)"], step, delta=2)
        self.assertAlmostEqual(lengths["(67)"], 2 * step, delta=2)
        starts = {arguments: start for _name, start, _length, arguments in events}
        self.assertAlmostEqual(
            (starts["(63)"] - starts["(60)"]) % (4 * step), step, delta=2
        )


class StudioEvents(unittest.TestCase):
    """The studio's patterns send their events too (libs/studio/pattern.xtm)."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()
        cls.listener = Listener()
        with cls.xtm.client() as c:
            replies = c.request(
                op="eval",
                code=f"""(begin (sys:load "libs/studio/studio.xtm")
                                (studio:start)
                                (track 'drums 'kit808)
                                (cps 1)
                                (sys:telemetry-start {cls.listener.port}))""",
            )
        assert error_messages(replies) == [], replies

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()
        cls.listener.close()

    def test_a_pattern_sends_each_event_under_its_name(self) -> None:
        with self.xtm.client() as c:
            replies = c.request(
                op="eval", code="(play-pattern 'beat (sound '(bd sd@3)))"
            )
            self.assertEqual(error_messages(replies), [])
            (rate,) = values(c.request(op="eval", code="*samplerate*"))
        messages = self.listener.receive(3.0)
        events = [args for address, args in messages if address == "/extempore/event"]
        times = [args[0] for address, args in messages if address == "/extempore/time"]
        with self.xtm.client() as c:
            c.request(op="eval", code="(stop-pattern 'beat)")
        # nothing but the pattern's: not the clock which plays it
        self.assertEqual({name for name, *_ in events}, {"beat"})
        lengths = {arguments: length for _name, _start, length, arguments in events}
        # a cycle a second: a quarter of one, and three quarters
        self.assertEqual(set(lengths), {"((sound . bd))", "((sound . sd))"})
        self.assertAlmostEqual(lengths["((sound . bd))"], int(rate) / 4, delta=2)
        self.assertAlmostEqual(lengths["((sound . sd))"], 3 * int(rate) / 4, delta=2)
        # by extempore's clock, and queued a little ahead of it
        for _name, start, _length, _arguments in events:
            self.assertGreater(start, times[0] - int(rate))
            self.assertLess(start, times[-1] + int(rate))


class Display(unittest.TestCase):
    """extras/telemetry/display.py, given what extempore sends."""

    @classmethod
    def setUpClass(cls) -> None:
        spec = importlib.util.spec_from_file_location("telemetry_display", DISPLAY)
        cls.display = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(cls.display)
        cls.xtm = Extempore()
        cls.listener = Listener()
        with cls.xtm.client() as c:
            c.request(op="eval", code=f"(sys:telemetry-start {cls.listener.port})")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()
        cls.listener.close()

    def screen(self, width: int, height: int, seconds: float) -> list[str]:
        """The display's last frame after SECONDS of telemetry, as lines of
        text."""
        state = self.display.State()
        for data in self.listener.datagrams(seconds):
            address, args = self.display.osc_message(data)
            self.display.apply(state, address, args)
            if address == "/extempore/time":
                self.display.move_on(state, width)
        lines = plain_lines(
            self.display.frame(state, width, height, self.listener.port)
        )
        self.assertLessEqual(len(lines), height)
        self.assertLessEqual(max(len(line) for line in lines), width)
        return lines

    def test_it_draws_a_lane_for_each_name_and_the_evals(self) -> None:
        with self.xtm.client() as c:
            replies = c.request(
                op="eval",
                code="""(begin
                          (define (telemetry-loop time)
                            (callback (+ time 12000) 'telemetry-loop (+ time 12000)))
                          (telemetry-loop (now))
                          (telemetry:event 'section (now) (* 2 *samplerate*) 'coda)
                          'drawn)""",
            )
        self.assertEqual(error_messages(replies), [])
        lines = self.screen(100, 24, 1.0)
        lanes = [
            line for line in lines if line.startswith(("telemetry-loop", "section"))
        ]
        self.assertEqual(len(lanes), 2, lines)
        loop, section = sorted(lanes, reverse=True)
        # a mark for each callback, and a line for as long as the section lasts
        self.assertGreaterEqual(len(re.findall(r"[▏▎▍▌▋▊▉█]+", loop)), 2)
        self.assertIn("coda", section)
        self.assertIn("▂▂▂▂", section)
        self.assertTrue(any(line.startswith("✓") for line in lines), lines)

    def test_a_lane_goes_when_its_events_are_past(self) -> None:
        display = self.display
        state = display.State(clock=10 * 48000, rate=48000)
        display.apply(state, "/extempore/event", ["over", 48000, 0, "()"])
        display.apply(state, "/extempore/event", ["lasting", 48000, 9 * 48000, "()"])
        display.apply(state, "/extempore/event", ["recent", 9 * 48000, 0, "()"])
        display.move_on(state, 80)
        self.assertEqual(list(state.lanes), ["lasting", "recent"])

    def evals(self, *evals: tuple[str, str, str]):
        """The display's state after evals of (code, status, detail)."""
        state = self.display.State()
        for ident, (code, status, detail) in enumerate(evals):
            self.display.apply(state, "/extempore/eval/start", [ident, code])
            self.display.apply(state, "/extempore/eval/done", [ident, status, detail])
        return state

    def test_the_newest_eval_is_drawn_as_written_under_the_few_before_it(self) -> None:
        loop = "(define loop\n  (lambda (beat)\n    (+ beat 1)))\n"
        state = self.evals(
            *[(f"(older {n})", "ok", "") for n in range(3)],
            ("(car\n  5)", "error", "5 is no pair"),
            ("(older 4)", "ok", ""),
            (loop, "ok", ""),
        )
        lines = plain_lines(self.display.frame(state, 60, 24, 7770))
        self.assertEqual(
            lines[-7:],
            [
                "",
                "✓ (older 2)",
                "✗ (car 5)  5 is no pair",
                "✓ (older 4)",
                "✓ (define loop",
                "    (lambda (beat)",
                "      (+ beat 1)))",
            ],
        )

    def test_a_long_eval_keeps_to_its_rows_and_an_error_has_a_line(self) -> None:
        code = "(begin\n" + "".join(f"  (step {n})\n" for n in range(40)) + "  (car 5))"
        state = self.evals(("(before)", "ok", ""), (code, "error", "5 is no pair"))
        lines = plain_lines(self.display.frame(state, 60, 40, 7770))
        rows = self.display.NEWEST_ROWS
        self.assertEqual(lines[-rows - 2], "✓ (before)")
        self.assertEqual(lines[-rows - 1], "✗ (begin")
        self.assertEqual(lines[-3], f"    (step {rows - 3})")
        self.assertEqual(lines[-2], f"  … {42 - rows + 1} more lines")
        self.assertEqual(lines[-1], "  5 is no pair")

    @unittest.skipUnless(
        importlib.util.find_spec("tree_sitter_extempore"),
        "needs the display's own dependencies (uv run --script installs them)",
    )
    def test_the_newest_eval_has_the_colours_of_the_grammars_highlights(self) -> None:
        display = self.display
        state = self.evals(('(define name "text") ; why', "ok", ""))
        row = display.frame(state, 60, 24, 7770).split("\r\n")[-1]
        for scope, text in [
            ("keyword", "define"),
            ("string", '"text"'),
            ("comment", "; why"),
        ]:
            self.assertIn(display.scope_colour(scope) + text, row)
        self.assertEqual(
            len(
                {
                    display.scope_colour(s)
                    for s in ("keyword", "string", "comment", None)
                }
            ),
            4,
        )


class StartAndStop(unittest.TestCase):
    def setUp(self) -> None:
        self.xtm = Extempore()
        self.addCleanup(self.xtm.stop)

    def eval(self, code: str) -> list[dict]:
        with self.xtm.client() as c:
            return c.request(op="eval", code=code)

    def listener(self) -> Listener:
        listener = Listener()
        self.addCleanup(listener.close)
        return listener

    def test_nothing_is_sent_until_it_starts_or_after_it_stops(self) -> None:
        listener = self.listener()
        self.assertEqual(values(self.eval("(sys:telemetry-running?)")), ["#f"])
        self.assertEqual(values(self.eval('(sys:telemetry-send "/test" 1)')), ["#f"])
        self.eval(f'(sys:telemetry-start "127.0.0.1" {listener.port})')
        self.assertEqual(values(self.eval("(sys:telemetry-running?)")), ["#t"])
        listener.wait_for("/extempore/audio/level")
        self.eval("(sys:telemetry-stop)")
        self.assertEqual(values(self.eval("(sys:telemetry-running?)")), ["#f"])
        listener.receive(0.2)  # what was on its way
        self.assertEqual(listener.receive(0.3), [])

    def test_starting_again_moves_to_the_new_destination(self) -> None:
        first, second = self.listener(), self.listener()
        self.eval(f'(sys:telemetry-start "127.0.0.1" {first.port})')
        first.wait_for("/extempore/audio/level")
        self.eval(f'(sys:telemetry-start "127.0.0.1" {second.port})')
        second.wait_for("/extempore/audio/level")
        first.receive(0.2)
        self.assertEqual(first.receive(0.3), [])

    def test_start_takes_just_a_port(self) -> None:
        listener = self.listener()
        self.eval(f"(sys:telemetry-start {listener.port})")
        listener.wait_for("/extempore/audio/level")

    def test_a_destination_it_cannot_use_is_an_error(self) -> None:
        self.assertIn(
            "outside 1..65535",
            error_message(self.eval('(sys:telemetry-start "127.0.0.1" 0)')),
        )
        self.assertIn(
            "could not resolve",
            error_message(self.eval('(sys:telemetry-start "no such host" 7770)')),
        )
        self.assertEqual(values(self.eval("(sys:telemetry-running?)")), ["#f"])


class CommandLine(unittest.TestCase):
    def test_telemetry_port_starts_it_with_the_session(self) -> None:
        listener = Listener()
        self.addCleanup(listener.close)
        with Extempore("--telemetry-port", str(listener.port)) as xtm:
            listener.wait_for("/extempore/audio/level")
            self.assertIn(
                f"Telemetry: sending to 127.0.0.1:{listener.port}", xtm.console_text()
            )
            with xtm.client() as c:
                c.request(op="eval", code="(+ 20 2)")
            listener.wait_for("/extempore/eval/start", lambda a: a[1] == "(+ 20 2)")

    def test_a_host_it_cannot_find_stops_the_session(self) -> None:
        with Extempore("--telemetry-host", "no such host", ready=None) as xtm:
            self.assertEqual(xtm.proc.wait(timeout=120), 1)
            xtm.wait_for("--telemetry: could not resolve host name no such host")


if __name__ == "__main__":
    unittest.main()
