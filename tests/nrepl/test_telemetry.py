"""Telemetry (include/Telemetry.h): the OSC messages a running extempore sends
a display, the evals runtime/nrepl.xtm reports through it and the events
runtime/scheme.xtm and the pattern languages do, and the display
(extras/telemetry/display.py) drawing them."""

from __future__ import annotations

import argparse
import importlib.util
import itertools
import os
import re
import socket
import struct
import subprocess
import sys
import time
import unittest
from pathlib import Path

from harness import BIN, Extempore, values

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


def typetags(data: bytes) -> str:
    """An OSC message's argument types."""
    return data[(data.index(b"\0") + 4) & ~3 :].split(b"\0")[0].decode()[1:]


def messages(data: bytes) -> list[bytes]:
    """The OSC messages of a datagram: the ones in its bundle, or itself."""
    if not data.startswith(b"#bundle\0"):
        return [data]
    found = []
    at = 16
    while at < len(data):
        (size,) = struct.unpack_from(">i", data, at)
        found.append(data[at + 4 : at + 4 + size])
        at += 4 + size
    return found


def error_messages(replies: list[dict]) -> list[str]:
    """The messages of the errors an eval's replies report."""
    return [r["extempore/error"]["message"] for r in replies if "extempore/error" in r]


def error_message(replies: list[dict]) -> str:
    return error_messages(replies)[0]


def plain_lines(frame: str) -> list[str]:
    """A frame the display drew, as lines of text without their colours."""
    return re.sub(r"\x1b\[[0-9;?]*[A-Za-z]", "", frame).split("\r\n")


def arguments_to(address: str, got: list[tuple[str, list]]) -> list[list]:
    """The arguments of each of the messages to ADDRESS."""
    return [args for to, args in got if to == address]


class Listener:
    """A UDP socket for extempore to send its telemetry to."""

    def __init__(self) -> None:
        self.sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        self.sock.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 1 << 20)
        self.sock.bind(("127.0.0.1", 0))
        self.port = self.sock.getsockname()[1]
        # the rest of the datagram the last wait stopped in
        self.waiting: list[bytes] = []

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

    def datagrams_until(self, enough, timeout: float = 30) -> list[bytes]:
        """Every datagram which arrives until ENOUGH accepts the messages in
        them all. A test which needs a number of something waits for it with
        this: a busy machine can take any time to send it."""
        datagrams: list[bytes] = []
        got: list[tuple[str, list]] = []
        deadline = time.monotonic() + timeout
        while (left := deadline - time.monotonic()) > 0:
            self.sock.settimeout(left)
            try:
                datagrams.append(self.sock.recv(65536))
            except TimeoutError:
                break
            got += [osc(message) for message in messages(datagrams[-1])]
            if enough(got):
                return datagrams
        raise TimeoutError(f"not enough in {got}")

    def until(self, enough, timeout: float = 30) -> list[tuple[str, list]]:
        """Every message which arrives until ENOUGH accepts them all."""
        self.waiting = []
        return [
            osc(message)
            for data in self.datagrams_until(enough, timeout)
            for message in messages(data)
        ]

    def datagrams(self, seconds: float) -> list[bytes]:
        """Every datagram which arrives in the next SECONDS."""
        return [data for _, data in self.arrivals(seconds)]

    def receive(self, seconds: float) -> list[tuple[str, list]]:
        """Every message which arrives in the next SECONDS."""
        waiting, self.waiting = self.waiting, []
        for data in self.datagrams(seconds):
            waiting += messages(data)
        return [osc(message) for message in waiting]

    def wait_for_message(
        self, address: str, match=lambda args: True, timeout: float = 30
    ) -> bytes:
        """The next message to ADDRESS whose arguments MATCH accepts."""
        deadline = time.monotonic() + timeout
        while (left := deadline - time.monotonic()) > 0:
            if not self.waiting:
                self.sock.settimeout(left)
                try:
                    self.waiting = messages(self.sock.recv(65536))
                except TimeoutError:
                    break
            message = self.waiting.pop(0)
            got, args = osc(message)
            if got == address and match(args):
                return message
        raise TimeoutError(f"no {address} message")

    def wait_for(
        self, address: str, match=lambda args: True, timeout: float = 30
    ) -> list:
        """The arguments of the next message to ADDRESS which MATCH accepts."""
        return osc(self.wait_for_message(address, match, timeout))[1]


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
            "/extempore/eval/start", lambda a: a[2] == (shown or code)
        )
        done = self.listener.wait_for(
            "/extempore/eval/done", lambda a: a[:2] == start[:2]
        )
        return start, done

    # --- frames ---------------------------------------------------------

    def test_a_frame_arrives_many_times_a_second(self) -> None:
        self.listener.receive(0.2)  # whatever was waiting
        frames = arguments_to(
            "/extempore/frame",
            self.listener.until(
                lambda got: len(arguments_to("/extempore/frame", got)) >= 16
            ),
        )
        (rate,) = values(self.eval("*samplerate*"))
        # thirty a second by the times they carry, but a macOS CI runner wakes
        # the thread so late that it sends well under ten
        seconds = (frames[-1][0] - frames[0][0]) / int(rate)
        self.assertGreater(seconds, (len(frames) - 1) / 45)
        self.assertLess(seconds, (len(frames) - 1) / 3)
        self.assertEqual({args[1] for args in frames}, {int(rate)})
        # the level's RMS and peak, and 64 bands, of silence
        self.assertEqual(frames[-1][2:], [-100.0] * 66)

    def test_a_datagram_is_a_bundle_which_ends_with_a_frame(self) -> None:
        self.listener.receive(0.2)
        self.eval('(sys:telemetry-send "/test/with-a-frame" 1)')
        datagrams = self.listener.datagrams_until(
            lambda got: (
                arguments_to("/test/with-a-frame", got)
                and len(arguments_to("/extempore/frame", got)) > 2
            )
        )
        seen = set()
        for data in datagrams:
            self.assertTrue(data.startswith(b"#bundle\0"))
            addresses = [osc(message)[0] for message in messages(data)]
            # what was sent since the last frame, and then this one
            self.assertEqual(addresses[-1], "/extempore/frame")
            self.assertEqual(addresses.count("/extempore/frame"), 1)
            seen.update(addresses)
        self.assertIn("/test/with-a-frame", seen)

    def test_more_than_a_datagram_holds_goes_in_several(self) -> None:
        self.listener.receive(0.2)
        # a hundred of a thousand bytes each
        self.eval(
            """(dotimes (i 100)
                 (sys:telemetry-send "/test/many" i (make-string 1000 #\\a)))"""
        )
        datagrams = self.listener.datagrams_until(
            lambda got: [99] in [args[:1] for args in arguments_to("/test/many", got)]
        )
        numbers = [
            osc(message)[1][0]
            for data in datagrams
            for message in messages(data)
            if osc(message)[0] == "/test/many"
        ]
        self.assertEqual(numbers, list(range(100)))
        self.assertLessEqual(max(len(data) for data in datagrams), 8192)

    def test_the_time_is_extempores_clock_and_moves_evenly(self) -> None:
        self.listener.receive(0.5)
        arrived, times = [], []
        for at, data in self.listener.arrivals(2.0):
            address, args = osc(messages(data)[-1])
            if address == "/extempore/frame":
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
        self.assertEqual(done[2:], ["ok", ""])

    def test_an_error_is_reported_with_its_message(self) -> None:
        _start, done = self.eval_events("(car 'telemetry-test)")
        self.assertEqual(done[2], "error")
        self.assertIn("car", done[3])

    def test_an_eval_which_logs_an_error_ends_as_one(self) -> None:
        # it returns a value, and the client is told of an error all the same
        _start, done = self.eval_events(
            """(begin (log:error "the first" 'problem) (log:error "another") 'value)"""
        )
        self.assertEqual(done[2:], ["error", "the first problem"])

    def test_an_eval_which_logs_a_warning_is_ok(self) -> None:
        _start, done = self.eval_events("""(log:emit 'warning #f "take care")""")
        self.assertEqual(done[2:], ["ok", ""])

    def test_evals_are_numbered_in_order(self) -> None:
        first, _ = self.eval_events("(+ 10 1)")
        second, _ = self.eval_events("(+ 10 2)")
        self.assertEqual(first[0], "primary")
        self.assertGreater(second[1], first[1])

    def test_an_eval_names_the_client_which_sent_it(self) -> None:
        with self.xtm.client() as c:
            c.request(op="eval", code="(+ 40 1)", **{"extempore/client": "an-editor"})
        start = self.listener.wait_for(
            "/extempore/eval/start", lambda a: a[2] == "(+ 40 1)"
        )
        self.assertEqual(start[3], "an-editor")
        # and "" for a client which gives no name
        start, _done = self.eval_events("(+ 40 2)")
        self.assertEqual(start[3], "")

    def test_send_names_itself_unless_it_is_given_a_name(self) -> None:
        environment = {k: v for k, v in os.environ.items() if k != "EXTEMPORE_CLIENT"}
        for code, options, extra, name in [
            ("(+ 41 1)", [], {}, "send"),
            ("(+ 41 2)", [], {"EXTEMPORE_CLIENT": "from-env"}, "from-env"),
            (
                "(+ 41 3)",
                ["--as", "option"],
                {"EXTEMPORE_CLIENT": "from-env"},
                "option",
            ),
        ]:
            subprocess.run(
                [str(BIN), "send", "--port", str(self.xtm.port), *options, code],
                env={**environment, **extra},
                check=True,
                capture_output=True,
                timeout=60,
            )
            start = self.listener.wait_for(
                "/extempore/eval/start", lambda a, code=code: a[2] == code
            )
            self.assertEqual(start[3], name, code)

    def test_each_process_names_and_numbers_its_own_evals(self) -> None:
        with self.xtm.client() as c:
            session = c.request(op="clone", **{"extempore/process": "utility"})[0][
                "new-session"
            ]
            c.request(op="eval", code="(+ 30 1)", session=session)
        start = self.listener.wait_for(
            "/extempore/eval/start", lambda a: a[2] == "(+ 30 1)"
        )
        self.assertEqual(start[0], "utility")
        done = self.listener.wait_for(
            "/extempore/eval/done", lambda a: a[:2] == start[:2]
        )
        self.assertEqual(done[2:], ["ok", ""])

    def test_a_load_file_is_reported_by_name(self) -> None:
        with self.xtm.client() as c:
            c.request(op="load-file", file="(+ 1 2)", **{"file-name": "piece.xtm"})
        start = self.listener.wait_for(
            "/extempore/eval/start", lambda a: a[2] == "load piece.xtm"
        )
        done = self.listener.wait_for(
            "/extempore/eval/done", lambda a: a[:2] == start[:2]
        )
        self.assertEqual(done[2:], ["ok", ""])

    def test_an_interrupted_eval_is_reported(self) -> None:
        loop = "(let loop ((i 0)) (set! telemetry-spin i) (loop (+ i 1)))"
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            c.request(op="eval", code="(define telemetry-spin 0)", session=session)
            eval_id = c.send(op="eval", code=loop, session=session)
            start = self.listener.wait_for(
                "/extempore/eval/start", lambda a: a[2] == loop
            )
            c.request(op="interrupt", session=session, **{"interrupt-id": eval_id})
            list(c.responses(eval_id))
        done = self.listener.wait_for(
            "/extempore/eval/done", lambda a: a[:2] == start[:2]
        )
        self.assertEqual(done[2:], ["interrupted", ""])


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
        now, _name, start, length, *arguments = self.event(
            """(let ((t (now)))
                 (telemetry:event 'section (+ t 1000.4) 2000.6 'coda "b" 3/4 36 #t)
                 t)""",
            "section",
        )
        # in whole frames
        self.assertEqual((start - now, length), (1000, 2001))
        self.assertEqual(arguments, ["coda", "b", 0.75, 36, True])

    def test_an_events_time_and_duration_are_always_64_bits(self) -> None:
        self.eval(
            "(begin (telemetry:event 'near 1 2 3) (telemetry:event 'far 1e11 2 3) #t)"
        )
        near = self.listener.wait_for_message(
            "/extempore/event", lambda a: a[0] == "near"
        )
        far = self.listener.wait_for_message(
            "/extempore/event", lambda a: a[0] == "far"
        )
        self.assertEqual((typetags(near), typetags(far)), ("shhi", "shhi"))
        self.assertEqual(osc(far)[1], ["far", 100000000000, 2, 3])

    def test_an_argument_which_is_no_osc_type_goes_as_text(self) -> None:
        _now, _name, _start, _length, *arguments = self.event(
            """(begin
                 (telemetry:event 'text (now) 0 '(a "b" 1.5) (make-list 500 'a))
                 0)""",
            "text",
        )
        self.assertEqual(arguments[0], '(a "b" 1.5)')
        self.assertTrue(arguments[1].startswith("(a a a"))
        self.assertLessEqual(len(arguments[1]), 100)

    def test_a_named_callback_is_an_event_when_it_runs(self) -> None:
        now, _name, start, length, *arguments = self.event(
            "(let ((t (now))) (callback (+ t 5000) 'telemetry-noop 'a 1) t)",
            "telemetry-noop",
        )
        self.assertEqual((start - now, length), (5000, 0))
        self.assertEqual(arguments, ["a", 1])

    def test_a_callback_ahead_of_its_beat_is_due_on_it(self) -> None:
        # a temporal recursion called back half a duration before its beat,
        # which it passes itself first
        beat_time, _name, start, _length, *_arguments = self.event(
            """(let ((beat (+ (*metro* 'get-beat) 4)) (dur 2))
                 (callback (*metro* (+ beat (* .5 dur))) 'telemetry-noop (+ beat dur) dur)
                 (inexact->exact (round (*metro* (+ beat dur)))))""",
            "telemetry-noop",
        )
        self.assertEqual(start, beat_time)

    def test_a_callback_with_a_number_which_is_no_beat_is_due_when_it_runs(
        self,
    ) -> None:
        for number in ("1", "(+ (*metro* 'get-beat) 500)"):
            with self.subTest(number):
                time_, _name, start, _length, *_arguments = self.event(
                    f"""(let ((t (+ (now) 20000)))
                          (callback t 'telemetry-noop {number}) t)""",
                    "telemetry-noop",
                )
                self.assertEqual(start, time_)

    def test_a_piece_can_say_when_its_callbacks_are_due(self) -> None:
        beat_time, _name, start, _length, *_arguments = self.event(
            """(let ((kept telemetry:callback-due)
                     (beat (+ (*metro* 'get-beat) 8)))
                 (set! telemetry:callback-due (lambda (time args) (*metro* (car args))))
                 (callback (+ (now) 1000) 'telemetry-noop beat 'beat)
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
        _name, _start, _length, *arguments = self.listener.wait_for(
            "/extempore/event", lambda a: a[0] == "telemetry-noop"
        )
        self.assertEqual(arguments, ["last"])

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

    def test_a_phrase_is_all_its_callbacks_and_notes_on_their_beats(self) -> None:
        # what an editor lights as it plays: the language server is tested with
        # such a phrase too, live (tests/lsp/test_lsp.py) and with a clock of
        # the test's own (tests/cpp-unit/runningcode_test.cpp). A note is for
        # editors alone, so it is sent here as an event. A callback is known to
        # be ahead of its beat unless it runs late, here by 3/4 of a second.
        (start,) = self.eval(
            """(begin
                 (sys:load "libs/core/instruments-scm.xtm")
                 (*metro* 'set-tempo 60)
                 (define kit 'a-drumkit)
                 (define play-note (lambda args #f))
                 (define telemetry-note-kept telemetry:note)
                 (set! telemetry:note
                       (lambda (form time lasts) (telemetry:event 'note time lasts form)))
                 (define (hits beat dur n)
                   (play kit 36 80 1/4)
                   (if (= (modulo beat 2) 1) (play kit 38 80 (* .5 dur)))
                   (if (> n 0)
                       (callback (*metro* (+ beat (* .75 dur))) 'hits (+ beat dur) dur (- n 1))
                       (telemetry:event 'end (*metro* beat) 0)))
                 (let ((beat (+ 2 (*metro* 'get-beat 2))))
                   (hits beat 1 5)
                   (inexact->exact (round (*metro* beat)))))"""
        )
        got = self.listener.until(
            lambda got: (
                "end" in [args[0] for args in arguments_to("/extempore/event", got)]
            )
        )
        self.eval(
            "(begin (set! telemetry:note telemetry-note-kept) (*metro* 'set-tempo 120) #t)"
        )
        heard = [
            (
                arguments[0] if name == "note" else name,
                round((at - int(start)) / self.rate, 3),
                round(lasts / self.rate, 3),
            )
            for name, at, lasts, *arguments in arguments_to("/extempore/event", got)
        ]
        kick, snare = "(play kit 36 80 1/4)", "(play kit 38 80 (* 0.5 dur))"
        expected = []
        for n in range(6):
            expected.append((kick, n, 0.25))
            if n % 2 == 1:
                expected.append((snare, n, 0.5))
            # each call is heard of from the one before it
            expected.append(("hits", n + 1, 0) if n < 5 else ("end", n, 0))
        self.assertEqual(heard, expected)

    def test_the_pattern_language_sends_each_note_under_its_patterns_name(
        self,
    ) -> None:
        self.eval('(begin (sys:load "libs/core/pattern-language.xtm") #t)')
        self.listener.receive(0.1)
        # three notes to two beats, the last held for the fourth step
        self.eval("(begin (:> telemetry-pat 2 0 (begin #t) '(60 63 67 |)) #t)")
        (beat,) = self.eval("(inexact->exact (round (*metro* 'dur 1)))")
        events = arguments_to(
            "/extempore/event",
            self.listener.until(
                lambda got: (
                    {args[-1] for args in arguments_to("/extempore/event", got)}
                    >= {60, 63, 67}
                )
            ),
        )
        self.eval("(begin (:| telemetry-pat 2 0 (begin #t) '(60 63 67 |)) #t)")
        # nothing but the pattern's notes: not the callbacks which run it
        self.assertEqual({name for name, *_ in events}, {"telemetry-pat"})
        step = int(beat) // 2
        # each note's pitch is the event's one argument
        lengths = {pitch: length for _name, _start, length, pitch in events}
        self.assertEqual(set(lengths), {60, 63, 67})
        self.assertAlmostEqual(lengths[60], step, delta=2)
        self.assertAlmostEqual(lengths[67], 2 * step, delta=2)
        starts = {pitch: start for _name, start, _length, pitch in events}
        self.assertAlmostEqual((starts[63] - starts[60]) % (4 * step), step, delta=2)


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
        got = self.listener.until(
            lambda got: (
                {args[-1] for args in arguments_to("/extempore/event", got)}
                >= {"bd", "sd"}
            )
        )
        events = arguments_to("/extempore/event", got)
        times = [args[0] for args in arguments_to("/extempore/frame", got)]
        with self.xtm.client() as c:
            c.request(op="eval", code="(stop-pattern 'beat)")
        # nothing but the pattern's: not the clock which plays it
        self.assertEqual({name for name, *_ in events}, {"beat"})
        # each control of the event's value, as its name and then its value
        lengths = {
            tuple(arguments): length for _name, _start, length, *arguments in events
        }
        # a cycle a second: a quarter of one, and three quarters
        self.assertEqual(set(lengths), {("sound", "bd"), ("sound", "sd")})
        self.assertAlmostEqual(lengths["sound", "bd"], int(rate) / 4, delta=2)
        self.assertAlmostEqual(lengths["sound", "sd"], 3 * int(rate) / 4, delta=2)
        # by extempore's clock, and queued a little ahead of it
        for _name, start, _length, *_arguments in events:
            self.assertGreater(start, times[0] - int(rate))
            self.assertLess(start, times[-1] + int(rate))


class DisplayColours(unittest.TestCase):
    """--colours, which a gig's script can pass."""

    def setUp(self) -> None:
        # a display of its own, since this changes the colours it has
        spec = importlib.util.spec_from_file_location("recoloured_display", DISPLAY)
        self.display = importlib.util.module_from_spec(spec)
        sys.modules["recoloured_display"] = self.display
        self.addCleanup(sys.modules.pop, "recoloured_display")
        spec.loader.exec_module(self.display)

    def test_everything_but_the_marks_takes_the_colours(self) -> None:
        display = self.display
        marks, clients = dict(display.EVAL_MARKS), list(display.CLIENT_COLOURS)
        code = dict(display.THEME)
        chosen = display.colours("#963714, f6821f,FBAD41")
        self.assertEqual(chosen, [(150, 55, 20), (246, 130, 31), (251, 173, 65)])
        display.recolour(chosen)
        rows = [display.colour(row, 3) for row in range(3)]
        self.assertEqual(
            rows, ["\x1b[38;2;{};{};{}m".format(*colour) for colour in chosen]
        )
        self.assertLessEqual(set(display.LANE_COLOURS), set(chosen))
        self.assertGreater(len(set(display.LANE_COLOURS)), 1)
        # the code is in the terminal's colours, which a gig sets for itself
        self.assertEqual(
            (display.EVAL_MARKS, display.CLIENT_COLOURS, display.THEME),
            (marks, clients, code),
        )

    def test_what_is_not_a_list_of_colours_is_refused(self) -> None:
        for text in ("", "f6821f", "orange,red", "f6821f,12345"):
            with self.subTest(text), self.assertRaises(argparse.ArgumentTypeError):
                self.display.colours(text)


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

    def screen(self, width: int, height: int, enough) -> list[str]:
        """The display's last frame once ENOUGH telemetry has arrived, as lines
        of text."""
        state = self.display.State()
        for data in self.listener.datagrams_until(enough):
            for address, args in self.display.osc_packet(data):
                self.display.apply(state, address, args)
                if address == "/extempore/frame":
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
        lines = self.screen(
            100,
            24,
            lambda got: (
                [args[0] for args in arguments_to("/extempore/event", got)].count(
                    "telemetry-loop"
                )
                >= 5
            ),
        )
        lanes = [
            line for line in lines if line.startswith(("telemetry-loop", "section"))
        ]
        self.assertEqual(len(lanes), 2, lines)
        loop, section = sorted(lanes, reverse=True)
        # a mark for each callback, and a line for as long as the section lasts
        self.assertGreaterEqual(len(re.findall(r"[▏▎▍▌▋▊▉█]+", loop)), 2)
        self.assertIn("coda", section)
        self.assertIn("▂▂▂▂", section)
        self.assertTrue(any(line.startswith(" ✓") for line in lines), lines)

    def test_a_lane_goes_when_its_events_are_past(self) -> None:
        display = self.display
        state = display.State(clock=10 * 48000, rate=48000)
        display.apply(state, "/extempore/event", ["over", 48000, 0])
        display.apply(state, "/extempore/event", ["lasting", 48000, 9 * 48000])
        display.apply(state, "/extempore/event", ["recent", 9 * 48000, 0])
        display.move_on(state, 80)
        self.assertEqual(list(state.lanes), ["lasting", "recent"])

    def test_the_bars_fall_by_the_time_since_they_were_drawn(self) -> None:
        display = self.display
        state = display.State(clock=48000, rate=48000)
        frame = [48000, 0.0, 0.0, *[0.0] * 64]
        display.apply(state, "/extempore/frame", [48000, *frame])
        display.move_on(state, 8)
        loud = list(state.shown)
        # two frames of silence arrive before the terminal is ready for one
        for clock in (49600, 51200):
            silence = [48000, -100.0, -100.0, *[-100.0] * 64]
            display.apply(state, "/extempore/frame", [clock, *silence])
        display.move_on(state, 8)
        fallen = display.FALL_DB_PER_SECOND * 3200 / 48000
        for before, after in zip(loud, state.shown):
            self.assertAlmostEqual(before - after, fallen)

    def test_a_lane_has_its_newest_events_arguments(self) -> None:
        display = self.display
        state = display.State(clock=48000, rate=48000)
        display.apply(state, "/extempore/event", ["bass", 48000, 0, "note", 36])
        display.apply(
            state, "/extempore/event", ["bass", 48000, 0, "note", 43, 0.5, True]
        )
        lines = plain_lines(display.frame(state, 80, 24, 7770))
        self.assertTrue(
            any(line.startswith("bass note 43 0.5 #t") for line in lines), lines
        )

    def evals(self, *evals: tuple[str, str, str]):
        """The display's state after evals of (code, status, detail)."""
        state = self.display.State()
        for ident, (code, status, detail) in enumerate(evals):
            self.display.apply(state, "/extempore/eval/start", ["primary", ident, code])
            self.display.apply(
                state, "/extempore/eval/done", ["primary", ident, status, detail]
            )
        return state

    def test_each_clients_evals_have_a_bar_of_its_colour(self) -> None:
        display = self.display
        state = display.State()
        for ident, (client, code) in enumerate(
            [
                ("mitos", "(mine 1)"),
                ("send", "(theirs 1)"),
                ("", "(nobody)"),
                ("mitos", "(mine 2\n  3)"),
            ]
        ):
            start = ["primary", ident, code, client]
            display.apply(state, "/extempore/eval/start", start)
            display.apply(state, "/extempore/eval/done", ["primary", ident, "ok", ""])
        rows = display.frame(state, 60, 24, 7770).split("\r\n")[-5:]
        mine, theirs = (
            display.shade(colour, 1.0) + "▎" for colour in display.CLIENT_COLOURS[:2]
        )
        self.assertNotEqual(mine, theirs)
        self.assertEqual(
            [row.startswith(mine) for row in rows], [True, False, False, True, True]
        )
        self.assertTrue(rows[1].startswith(theirs))
        # one which names no client has no bar
        self.assertEqual(
            plain_lines("\r\n".join(rows)),
            ["▎✓ (mine 1)", "▎✓ (theirs 1)", " ✓ (nobody)", "▎✓ (mine 2", "▎    3)"],
        )

    def test_an_eval_ends_as_its_own_process_says(self) -> None:
        display = self.display
        state = display.State()
        # each process counts its own evals, so these have the same number
        display.apply(state, "/extempore/eval/start", ["primary", 1, "(first)"])
        display.apply(state, "/extempore/eval/start", ["utility", 1, "(second)"])
        display.apply(state, "/extempore/eval/done", ["utility", 1, "error", "no"])
        self.assertEqual([entry.status for entry in state.evals], ["running", "error"])
        # and runs one at a time, so the next one's start is the end of the
        # one before, however it ended
        display.apply(state, "/extempore/eval/start", ["primary", 2, "(third)"])
        self.assertEqual(
            [entry.status for entry in state.evals], ["unknown", "error", "running"]
        )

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
                " ✓ (older 2)",
                " ✗ (car 5)  5 is no pair",
                " ✓ (older 4)",
                " ✓ (define loop",
                "     (lambda (beat)",
                "       (+ beat 1)))",
            ],
        )

    def test_a_long_eval_keeps_to_its_rows_and_an_error_has_a_line(self) -> None:
        code = "(begin\n" + "".join(f"  (step {n})\n" for n in range(40)) + "  (car 5))"
        state = self.evals(("(before)", "ok", ""), (code, "error", "5 is no pair"))
        lines = plain_lines(self.display.frame(state, 60, 40, 7770))
        rows = self.display.NEWEST_ROWS
        self.assertEqual(lines[-rows - 2], " ✓ (before)")
        self.assertEqual(lines[-rows - 1], " ✗ (begin")
        self.assertEqual(lines[-3], f"     (step {rows - 3})")
        self.assertEqual(lines[-2], f"   … {42 - rows + 1} more lines")
        self.assertEqual(lines[-1], "   5 is no pair")

    def test_a_lanes_name_in_the_code_has_the_lanes_colour(self) -> None:
        display = self.display
        loop = (
            "(define (bass-loop beat)\n"
            "  (callback (*metro* beat) 'bass-loop (+ beat 1)))"
        )
        # nothing here is the lane's name: a longer atom, a string, a comment
        other = '(define bass-loop-2 "bass-loop") ; bass-loop'
        state = self.evals((loop, "ok", ""), (other, "ok", ""), (loop, "ok", ""))
        state.clock, state.rate = 48000, 48000
        display.apply(state, "/extempore/event", ["bass-loop", 2 * 48000, 0])
        lane = state.lanes["bass-loop"]

        def named(clock: int) -> str:
            return (
                display.UNDERLINE
                + display.lane_tint(lane, clock, 48000)
                + "bass-loop"
                + display.PLAIN
            )

        frame = display.frame(state, 100, 24, 7770)
        rows = frame.split("\r\n")
        # where it is defined and where it is called back, and once in the
        # line for the same code before
        self.assertEqual([row.count(named(48000)) for row in rows[-4:]], [2, 0, 1, 1])
        self.assertEqual(
            plain_lines(frame)[-4:],
            [
                " ✓ (define (bass-loop beat) (callback (*metro* beat) 'bass-loop (+ beat 1)))",
                ' ✓ (define bass-loop-2 "bass-loop") ; bass-loop',
                " ✓ (define (bass-loop beat)",
                "     (callback (*metro* beat) 'bass-loop (+ beat 1)))",
            ],
        )
        # it is lit as the lane's event starts, with the lane's own name
        state.clock = 2 * 48000
        self.assertNotEqual(named(2 * 48000), named(48000))
        lit = display.frame(state, 100, 24, 7770)
        self.assertEqual(lit.count(named(2 * 48000)), 4)
        self.assertIn(display.lane_tint(lane, 2 * 48000, 48000) + "bass-loop", lit)

    def test_a_line_for_an_eval_has_no_more_than_its_room(self) -> None:
        code = "(begin\n" + "".join(f"  (step {n})\n" for n in range(400)) + ")"
        state = self.evals((code, "error", "went wrong " * 20), ("(after)", "ok", ""))
        display = self.display
        display.apply(state, "/extempore/event", ["step", 0, 0])
        for width in (20, 61, 110):
            row = plain_lines(display.frame(state, width, 24, 7770))[-2]
            self.assertEqual(len(row), width)
            self.assertTrue(row.startswith(" ✗ (begin "), row)
            self.assertIn("…  went w", row)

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
        listener.wait_for("/extempore/frame")
        self.eval("(sys:telemetry-stop)")
        self.assertEqual(values(self.eval("(sys:telemetry-running?)")), ["#f"])
        listener.receive(0.2)  # what was on its way
        self.assertEqual(listener.receive(0.3), [])

    def test_starting_again_moves_to_the_new_destination(self) -> None:
        first, second = self.listener(), self.listener()
        self.eval(f'(sys:telemetry-start "127.0.0.1" {first.port})')
        first.wait_for("/extempore/frame")
        self.eval(f'(sys:telemetry-start "127.0.0.1" {second.port})')
        second.wait_for("/extempore/frame")
        first.receive(0.2)
        self.assertEqual(first.receive(0.3), [])

    def test_start_takes_just_a_port(self) -> None:
        listener = self.listener()
        self.eval(f"(sys:telemetry-start {listener.port})")
        listener.wait_for("/extempore/frame")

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
            listener.wait_for("/extempore/frame")
            self.assertIn(
                f"Telemetry: sending to 127.0.0.1:{listener.port}", xtm.console_text()
            )
            with xtm.client() as c:
                c.request(op="eval", code="(+ 20 2)")
            listener.wait_for("/extempore/eval/start", lambda a: a[2] == "(+ 20 2)")

    def test_a_host_it_cannot_find_stops_the_session(self) -> None:
        with Extempore("--telemetry-host", "no such host", ready=None) as xtm:
            self.assertEqual(xtm.proc.wait(timeout=120), 1)
            xtm.wait_for("--telemetry: could not resolve host name no such host")


if __name__ == "__main__":
    unittest.main()
