"""The clients built into the binary: extempore send, extempore status and
extempore repl, each run as a user runs it against a running extempore."""

from __future__ import annotations

import os
import select
import socket
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

from harness import BIN, Extempore, values


class Clients(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()  # --nrepl-port 0: it writes .nrepl-port in its cwd

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()

    def run_client(self, *args: str, stdin: str | None = None, cwd: Path | None = None,
                   env: dict[str, str] | None = None, port: bool = True
                   ) -> subprocess.CompletedProcess[str]:
        cmd = [str(BIN), *args]
        if port:
            cmd += ["--port", str(self.xtm.port)]
        environment = {k: v for k, v in os.environ.items() if k != "EXTEMPORE_NREPL_PORT"}
        environment["HOME"] = str(self.xtm.cwd)  # where the REPL keeps its history
        environment.update(env or {})
        return subprocess.run(
            cmd, input=stdin, stdin=None if stdin is not None else subprocess.DEVNULL,
            capture_output=True, text=True, timeout=60, cwd=cwd, env=environment,
        )


class Send(Clients):
    def test_output_and_values_on_stdout(self) -> None:
        p = self.run_client("send", '(begin (println "hi") (+ 40 2))')
        self.assertEqual((p.returncode, p.stdout, p.stderr), (0, '"hi"\n42\n', ""))

    def test_code_from_stdin(self) -> None:
        p = self.run_client("send", stdin="(* 6 7)\n")
        self.assertEqual((p.returncode, p.stdout), (0, "42\n"))

    def test_an_error_is_status_1_on_stderr(self) -> None:
        p = self.run_client("send", "(car 1)")
        self.assertEqual(p.returncode, 1)
        self.assertEqual(p.stdout, "")
        self.assertIn("car argument, 1, is an integer but should be a pair", p.stderr)

    def test_a_warning_is_on_stderr_and_status_0(self) -> None:
        p = self.run_client("send", """(begin (log:emit 'warning #f "take care") 42)""")
        self.assertEqual((p.returncode, p.stdout, p.stderr), (0, "42\n", "warning: take care\n"))

    def test_an_eval_which_logs_an_error_is_status_1(self) -> None:
        # though it ran to its end, and has a value
        p = self.run_client("send", """(begin (log:error "no such track") 42)""")
        self.assertEqual((p.returncode, p.stdout, p.stderr), (1, "42\n", "error: no such track\n"))

    def test_nothing_to_send_is_status_2(self) -> None:
        p = self.run_client("send", stdin="  \n")
        self.assertEqual(p.returncode, 2)
        self.assertIn("nothing to send", p.stderr)

    def test_the_form_at_a_position(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            song = Path(d) / "song.xtm"
            song.write_text('(define x 1)\n\n(begin\n  (println "hi")\n  (+ 40 2))\n')
            p = self.run_client("send", "--file", str(song), "--line", "4", "--column", "5")
        self.assertEqual((p.returncode, p.stdout), (0, '"hi"\n42\n'))

    def test_errors_carry_the_files_line(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            song = Path(d) / "song.xtm"
            song.write_text("(define x 1)\n\n\n(car 1)\n")
            p = self.run_client("send", "--file", str(song), "--line", "4")
        self.assertEqual(p.returncode, 1)
        self.assertIn("car argument, 1, is an integer but should be a pair", p.stderr)
        self.assertIn("song.xtm:4", p.stderr)

    def test_a_file_alone_is_loaded_whole(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            song = Path(d) / "song.xtm"
            song.write_text("(define from-the-file 17)\n(println (* 2 from-the-file))\n")
            p = self.run_client("send", "--file", str(song))
            self.assertEqual((p.returncode, p.stdout.splitlines()[0]), (0, "34"))
            missing = self.run_client("send", "--file", str(Path(d) / "nope.xtm"))
        self.assertEqual(missing.returncode, 2)
        self.assertIn("can't read", missing.stderr)

    def test_a_named_process(self) -> None:
        p = self.run_client("send", "--process", "utility", "(ipc:get-process-name)")
        self.assertEqual((p.returncode, p.stdout), (0, '"utility"\n'))
        p = self.run_client("send", "--process", "nope", "1")
        self.assertEqual(p.returncode, 2)
        self.assertIn("no process named nope", p.stderr)

    def test_no_server_is_status_2(self) -> None:
        p = self.run_client("send", "--port", "1", "(+ 1 2)", port=False)
        self.assertEqual(p.returncode, 2)
        self.assertIn("can't reach an nREPL server at 127.0.0.1:1", p.stderr)

    def test_the_port_is_found_without_being_given(self) -> None:
        # the session wrote .nrepl-port in its working directory: found from
        # there, from a directory below it, and from beside the file sent
        below = self.xtm.cwd / "songs" / "deep"
        below.mkdir(parents=True, exist_ok=True)
        (below / "a.xtm").write_text("(+ 1 2)\n")
        for args, cwd in ((("send", "(+ 1 2)"), self.xtm.cwd), (("send", "(+ 1 2)"), below),
                          (("send", "--file", str(below / "a.xtm"), "--line", "1"), Path("/"))):
            p = self.run_client(*args, cwd=cwd, port=False)
            self.assertEqual((p.returncode, p.stdout), (0, "3\n"), p.stderr)
        # the environment names it where there is no file to find
        env = {"EXTEMPORE_NREPL_PORT": str(self.xtm.port)}
        p = self.run_client("send", "(+ 1 2)", cwd=Path("/"), env=env, port=False)
        self.assertEqual((p.returncode, p.stdout), (0, "3\n"), p.stderr)
        # and an explicit port beats both
        p = self.run_client("send", "--port", "1", "(+ 1 2)", cwd=self.xtm.cwd, env=env,
                            port=False)
        self.assertEqual(p.returncode, 2)


class Status(Clients):
    def test_says_what_is_running(self) -> None:
        p = self.run_client("status")
        self.assertEqual(p.returncode, 0)
        self.assertRegex(p.stdout, rf"^extempore \S+ at 127\.0\.0\.1:{self.xtm.port}\n")
        self.assertRegex(p.stdout, r"processes:.* primary")
        self.assertIn("\n  eval ", p.stdout)

    def test_no_server_is_status_2(self) -> None:
        self.assertEqual(self.run_client("status", "--port", "1", port=False).returncode, 2)


@unittest.skipIf(sys.platform == "win32", "the REPL needs a POSIX terminal")
class Repl(Clients):
    def test_piped_input_runs_form_by_form(self) -> None:
        p = self.run_client("repl", stdin="(+ 1 2)\n(define (sq x)\n  (* x x))\n(sq 9)\n")
        self.assertEqual((p.returncode, p.stdout), (0, "3\nsq\n81\n"))
        self.assertIn("(sq 9)\n", (self.xtm.cwd / ".extempore_history").read_text())
        p = self.run_client("repl", stdin="(car 1)\n(+ 1 2)\n")
        self.assertEqual(p.returncode, 1)
        self.assertEqual(p.stdout, "3\n")
        self.assertIn("car argument", p.stderr)

    def test_ctrl_c_interrupts_the_running_eval(self) -> None:
        import fcntl
        import pty
        import struct
        import termios

        # the REPL on a terminal of its own, 80 columns wide
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 80, 0, 0))
        repl = subprocess.Popen(
            [str(BIN), "repl", "--port", str(self.xtm.port)],
            stdin=slave, stdout=slave, stderr=slave, start_new_session=True,
            preexec_fn=lambda: fcntl.ioctl(0, termios.TIOCSCTTY, 0),
            env={**os.environ, "HOME": str(self.xtm.cwd)},
        )
        os.close(slave)
        seen = b""

        def wait_for(text: bytes, timeout: float = 30) -> None:
            """Read until text has appeared, and forget everything up to it, so
            that the next wait is for something printed after it."""
            nonlocal seen
            deadline = time.monotonic() + timeout
            while text not in seen:
                remaining = deadline - time.monotonic()
                if remaining <= 0 or not select.select([master], [], [], remaining)[0]:
                    self.fail(f"never saw {text!r} in {seen!r}")
                try:
                    seen += os.read(master, 4096)
                except OSError:
                    self.fail(f"the REPL exited; it had printed {seen!r}")
            seen = seen.split(text, 1)[1]

        try:
            wait_for(b"xtm> ")
            os.write(master, b"(let loop ((i 0)) (loop (+ i 1)))\r")
            wait_for(b"(loop (+ i 1)))")
            wait_for(b"\n")  # the line is entered: the eval is on its way
            time.sleep(1.0)
            os.write(master, b"\x03")
            wait_for(b"interrupted")
            wait_for(b"xtm> ")  # the prompt after it, which is when it reads again
            os.write(master, b"(+ 40 2)\r")
            wait_for(b"(+ 40 2)")
            wait_for(b"\n42")
            wait_for(b"xtm> ")  # (what is typed before the prompt is dropped)
            os.write(master, b"\x04")  # Ctrl-D leaves
            self.assertEqual(repl.wait(timeout=30), 0)
        finally:
            if repl.poll() is None:
                repl.kill()
                repl.wait()
            os.close(master)
        # and the session is still there
        self.assertEqual(self.run_client("send", "(+ 1 2)").stdout, "3\n")


class SessionRepl(unittest.TestCase):
    """--repl is that REPL in the session's own terminal, on its own server."""

    def test_no_legacy_server_and_a_piped_repl(self) -> None:
        xtm = Extempore("--no-legacy-server", ready=None, nrepl_port=0)
        try:
            port = int(xtm.wait_for(r"nREPL server started on port (\d+)", 120).group(1))
            xtm.wait_for(r"Ready: connect your editor to nREPL port \d+\n", 120)
            p = subprocess.run([str(BIN), "send", "--port", str(port), "(+ 1 2)"],
                               capture_output=True, text=True, timeout=60)
            self.assertEqual((p.returncode, p.stdout), (0, "3\n"))
        finally:
            xtm.stop()


class OtherMachines(unittest.TestCase):
    """The eval servers run any code they are sent, so they turn other machines
    away until (ipc:allow-remote)."""

    def own_address(self) -> str:
        """This machine's address on its network. A connection which comes from
        it looks like another machine's. Nothing is sent to find it out."""
        with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as s:
            try:
                s.connect(("192.0.2.1", 9))
            except OSError:
                self.skipTest("this machine isn't on a network")
            return s.getsockname()[0]

    def welcomed(self, host: str, port: int) -> bool:
        """Whether the eval server greets a client, or hangs up on it."""
        with socket.create_connection((host, port), timeout=30) as s:
            try:
                return s.recv(1024) != b""
            except ConnectionResetError:
                return False

    def test_other_machines_are_turned_away_until_allowed(self) -> None:
        address = self.own_address()
        xtm = Extempore()
        try:
            primary, utility = xtm.eval_port, xtm.eval_port - 1
            connect = f'(ipc:connect "{address}" "there" {primary})'
            with xtm.client() as c:
                self.assertTrue(self.welcomed("127.0.0.1", primary))
                self.assertTrue(self.welcomed("127.0.0.1", utility))
                self.assertFalse(self.welcomed(address, utility))
                self.assertEqual(values(c.request(op="eval", code=connect)), ["#f"])
                # both ends say what to do about it
                xtm.wait_for(r"turned away a connection .*\(ipc:allow-remote\)")
                xtm.wait_for(r"could not connect .*\(ipc:allow-remote\)")

                c.request(op="eval", code="(ipc:allow-remote)")
                self.assertTrue(self.welcomed(address, utility))
                self.assertEqual(values(c.request(op="eval", code=connect)), ["#t"])
        finally:
            xtm.stop()

    def test_answers_nobody_reads_dont_stop_a_process(self) -> None:
        # a process answers what a connected one sends it: here 20 MB of
        # answers, which is more than a connection holds
        xtm = Extempore()
        try:
            with xtm.client() as c:
                for code in (f'(ipc:connect "127.0.0.1" "there" {xtm.eval_port - 1})',
                             r'(dotimes (i 200) (ipc:eval-string "there" "(make-string 100000 #\\a)"))'):
                    c.request(op="eval", code=code)
                there = c.request(op="clone", **{"extempore/process": "utility"})[0]["new-session"]
                self.assertEqual(values(c.request(op="eval", code="(+ 1 1)", session=there)), ["2"])
        finally:
            xtm.stop()


if __name__ == "__main__":
    unittest.main()
