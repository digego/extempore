"""Telemetry (include/Telemetry.h): the OSC messages a running extempore sends
a display, and the evals runtime/nrepl.xtm reports through it."""

from __future__ import annotations

import socket
import struct
import time
import unittest

from harness import Extempore, values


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


class Listener:
    """A UDP socket for extempore to send its telemetry to."""

    def __init__(self) -> None:
        self.sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        self.sock.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 1 << 20)
        self.sock.bind(("127.0.0.1", 0))
        self.port = self.sock.getsockname()[1]

    def close(self) -> None:
        self.sock.close()

    def receive(self, seconds: float) -> list[tuple[str, list]]:
        """Every message which arrives in the next SECONDS."""
        messages = []
        deadline = time.monotonic() + seconds
        while (left := deadline - time.monotonic()) > 0:
            self.sock.settimeout(left)
            try:
                messages.append(osc(self.sock.recv(65536)))
            except TimeoutError:
                break
        return messages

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
        # sixty a second, give or take a busy CI machine
        self.assertGreater(len(levels), 20)
        self.assertLess(len(levels), 90)
        self.assertLessEqual(abs(len(levels) - len(spectra)), 1)
        self.assertEqual(levels[-1], [-100.0, -100.0])
        self.assertEqual(spectra[-1], [-100.0] * 64)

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


class Callbacks(unittest.TestCase):
    """runtime/scheme.xtm reports each callback as it is scheduled."""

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

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()
        cls.listener.close()

    def scheduled(self, code: str, name: str) -> list:
        """Evaluate CODE, and return the arguments of the message for the
        callback to NAME which it schedules."""
        with self.xtm.client() as c:
            self.assertEqual(error_messages(c.request(op="eval", code=code)), [])
        return self.listener.wait_for("/extempore/callback", lambda a: a[0] == name)

    def test_a_callback_is_reported_with_its_name_time_and_arguments(self) -> None:
        _name, runs_in, due_in, arguments = self.scheduled(
            "(callback (+ (now) (* 2 *samplerate*)) 'telemetry-noop 'a \"b\" 3/4)",
            "telemetry-noop",
        )
        self.assertAlmostEqual(runs_in, 2.0, delta=0.2)
        # nothing in its arguments says it is for any other time
        self.assertEqual(due_in, runs_in)
        self.assertEqual(arguments, '(a "b" 3/4)')

    def test_a_temporal_recursion_is_for_the_beat_it_passes_itself(self) -> None:
        # the standard pattern: called back half a duration before its beat
        _name, runs_in, due_in, _arguments = self.scheduled(
            """(let ((beat (+ (*metro* 'get-beat) 8)) (dur 2))
                 (callback (*metro* (- beat (* .5 dur))) 'telemetry-noop beat dur 'beat))""",
            "telemetry-noop",
        )
        with self.xtm.client() as c:
            (tempo,) = values(c.request(op="eval", code="(*metro* 'get-tempo)"))
        self.assertAlmostEqual(due_in - runs_in, 60.0 / float(tempo), delta=0.01)

    def test_or_for_the_time_in_samples_it_passes_itself(self) -> None:
        _name, runs_in, due_in, _arguments = self.scheduled(
            """(let ((time (+ (now) (* 4 *samplerate*))))
                 (callback (- time *samplerate*) 'telemetry-noop time 'samples))""",
            "telemetry-noop",
        )
        self.assertAlmostEqual(due_in - runs_in, 1.0, delta=0.01)

    def test_a_first_argument_which_is_no_time_changes_nothing(self) -> None:
        # a pitch, say, or a beat too far off to be what the callback is for
        far = "(+ (*metro* 'get-beat) 9 (/ (*metro* 'get-tempo) 60))"
        for argument in ("0.5", "-1", "'c4", "(list 1 2)", far):
            _name, runs_in, due_in, _arguments = self.scheduled(
                f"(callback (+ (now) *samplerate*) 'telemetry-noop {argument})",
                "telemetry-noop",
            )
            self.assertEqual(due_in, runs_in, argument)

    def test_a_function_which_was_not_named_has_no_name(self) -> None:
        _name, _runs_in, _due_in, arguments = self.scheduled(
            "(callback (+ (now) *samplerate*) telemetry-noop 'unnamed)", ""
        )
        self.assertEqual(arguments, "(unnamed)")

    def test_long_arguments_are_cut_short(self) -> None:
        _name, _runs_in, _due_in, arguments = self.scheduled(
            "(callback (+ (now) *samplerate*) 'telemetry-noop (make-string 500 #\\a))",
            "telemetry-noop",
        )
        self.assertLessEqual(len(arguments), 100)

    def test_a_broken_callback_due_still_schedules_the_callback(self) -> None:
        with self.xtm.client() as c:
            replies = c.request(
                op="eval",
                code="""(begin
                          (define telemetry-ran #f)
                          (define (telemetry-mark) (set! telemetry-ran #t))
                          (define kept telemetry:callback-due)
                          (set! telemetry:callback-due (lambda (time args) (car 'broken)))
                          (callback (now) 'telemetry-mark)
                          (set! telemetry:callback-due kept))""",
            )
            self.assertEqual(error_messages(replies), [])
            deadline = time.monotonic() + 30
            while time.monotonic() < deadline:
                if values(c.request(op="eval", code="telemetry-ran")) == ["#t"]:
                    return
                time.sleep(0.05)
        self.fail("the callback never ran")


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
