"""The nREPL server against a running extempore (backlog/docs/doc-002)."""

from __future__ import annotations

import socket
import tempfile
import threading
import time
import unittest
from pathlib import Path

from harness import BANNER, Extempore, client, is_free, out, statuses, values

bencode = client.bencode


class Protocol(unittest.TestCase):
    """One extempore for the lot; each test uses its own connections."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()

    def eval(self, code: str, **extra: object) -> list[dict]:
        with self.xtm.client() as c:
            return c.request(op="eval", code=code, **extra)

    # --- describe and friends -------------------------------------------

    def test_describe_lists_the_ops_and_processes(self) -> None:
        with self.xtm.client() as c:
            (msg,) = c.request(op="describe")
        self.assertEqual(
            set(msg["ops"]),
            {
                "clone",
                "close",
                "completions",
                "describe",
                "eval",
                "extempore/buffer",
                "extempore/buffer-reply",
                "extempore/editor",
                "interrupt",
                "load-file",
                "lookup",
                "ls-sessions",
            },
        )
        self.assertIn("version-string", msg["versions"]["extempore"])
        self.assertIn("version-string", msg["versions"]["nrepl"])
        self.assertEqual(set(msg["aux"]["extempore/processes"]), {"primary", "utility"})
        self.assertEqual(msg["status"], ["done"])

    def test_unknown_op(self) -> None:
        with self.xtm.client() as c:
            (msg,) = c.request(op="stdin", stdin="x")
        self.assertEqual(msg["status"], ["error", "unknown-op", "done"])
        self.assertEqual(msg["op"], "stdin")
        self.assertEqual(msg["id"], "c1")

    def test_eval_without_code(self) -> None:
        with self.xtm.client() as c:
            (msg,) = c.request(op="eval")
        self.assertEqual(msg["status"], ["error", "no-code", "done"])

    # --- eval -----------------------------------------------------------

    def test_one_value_per_form_then_one_done(self) -> None:
        rs = self.eval('(+ 1 2) (* 2 3)\n(string-append "a" "b")')
        self.assertEqual(values(rs), ["3", "6", '"ab"'])
        self.assertEqual(statuses(rs), ["done"])
        self.assertEqual(rs[-1]["status"], ["done"])
        for r in rs:
            self.assertEqual(r["id"], "c1")
            self.assertIn("session", r)

    def test_eval_stops_at_the_first_error(self) -> None:
        rs = self.eval("(+ 1 2) (car 5) (+ 3 4)")
        self.assertEqual(values(rs), ["3"])
        self.assertEqual(statuses(rs), ["eval-error", "done"])
        err = "".join(r["err"] for r in rs if "err" in r)
        self.assertIn("car argument, 5, is an integer but should be a pair", err)
        (error,) = [r for r in rs if "ex" in r]
        self.assertEqual(error["ex"], "wrong-type-arg")
        self.assertEqual(error["root-ex"], "wrong-type-arg")
        info = error["extempore/error"]
        self.assertEqual(info["kind"], "wrong-type-arg")
        self.assertEqual(info["form"], "(car 5)")
        self.assertEqual(info["line"], 1)

    def test_out_arrives_before_done_without_colour_codes(self) -> None:
        rs = self.eval(
            "(println 'hello) (print-with-colors 'red 'default #t (print \"in red\")) 42"
        )
        text = out(rs)
        self.assertIn("hello\n", text)
        self.assertIn("in red", text)
        self.assertNotIn("\x1b", text)
        self.assertEqual(values(rs)[-1], "42")
        last_out = max(i for i, r in enumerate(rs) if "out" in r)
        self.assertLess(last_out, len(rs) - 1)
        # the console still shows it
        self.xtm.wait_for("hello")

    def test_messages_an_eval_logs_reach_its_client(self) -> None:
        rs = self.eval(
            '(log:warn "careful" 1) (log:info "noted" (log:styled \'red #t "x")) 42'
        )
        err = "".join(r["err"] for r in rs if "err" in r)
        self.assertEqual(err, "warning: careful 1\n")
        self.assertIn("noted x\n", out(rs))
        self.assertNotIn("\x1b", out(rs))
        self.assertEqual(values(rs)[-1], "42")
        # and the console shows them, on stderr
        self.xtm.wait_for("warning: careful 1")

    # --- buffers: one client asks, an editor answers -------------------

    def test_a_buffer_request_goes_to_the_editors_and_back(self) -> None:
        with self.xtm.client() as asker, self.xtm.client() as editor:
            (refused,) = asker.request(
                op="extempore/buffer", action="read", file="/a/song.xtm"
            )
            self.assertEqual(refused["status"], ["error", "no-editor", "done"])
            self.assertEqual(
                refused["err"], "no editor is connected to this extempore\n"
            )

            offer = editor.send(op="extempore/editor", name="an-editor")
            (described,) = editor.request(op="describe")
            self.assertEqual(described["aux"]["extempore/editors"], ["an-editor"])

            # an editor without the file says so, and with no other to try
            # the request is answered
            asked = asker.send(op="extempore/buffer", action="read", file="/a/song.xtm")
            passed = editor.read()
            self.assertEqual(
                {k: passed[k] for k in ("id", "action", "file")},
                {"id": offer, "action": "read", "file": "/a/song.xtm"},
            )
            editor.send(
                op="extempore/buffer-reply",
                **{"extempore/buffer": passed["extempore/buffer"], "not-open": 1},
            )
            (answer,) = asker.responses(asked)
            self.assertEqual(answer["status"], ["error", "not-open", "done"])
            self.assertEqual(answer["err"], "no editor has /a/song.xtm open\n")

            # one with it answers, and its answer is the asker's
            asked = asker.send(
                op="extempore/buffer",
                action="edit",
                file="/a/song.xtm",
                old="a",
                new="b",
            )
            passed = editor.read()
            self.assertEqual((passed["old"], passed["new"]), ("a", "b"))
            editor.send(
                op="extempore/buffer-reply",
                text="(b)",
                begin=1,
                end=2,
                **{"extempore/buffer": passed["extempore/buffer"]},
            )
            (answer,) = asker.responses(asked)
            self.assertEqual(
                answer,
                {"id": asked, "text": "(b)", "begin": 1, "end": 2, "status": ["done"]},
            )

            # what the editor couldn't do is an error
            asked = asker.send(op="extempore/buffer", action="edit", file="/a/song.xtm")
            passed = editor.read()
            editor.send(
                op="extempore/buffer-reply",
                err="no\n",
                **{"extempore/buffer": passed["extempore/buffer"]},
            )
            (answer,) = asker.responses(asked)
            self.assertEqual(
                (answer["err"], answer["status"]), ("no\n", ["error", "done"])
            )

            # and an editor which goes away has nothing open
            asked = asker.send(op="extempore/buffer", action="read", file="/a/song.xtm")
            editor.read()
            editor.close()
            (answer,) = asker.responses(asked)
            self.assertEqual(answer["status"], ["error", "not-open", "done"])
            (described,) = asker.request(op="describe")
            self.assertEqual(described["aux"]["extempore/editors"], [])

    def test_editors_hear_of_each_eval(self) -> None:
        with self.xtm.client() as sender, self.xtm.client() as editor:
            offer = editor.send(op="extempore/editor", name="an-editor")
            editor.request(op="describe")  # which is answered after the offer

            sender.request(
                op="eval",
                code="(+ 1 2)",
                file="/a/song.xtm",
                line=7,
                **{"extempore/client": "claude"},
            )
            self.assertEqual(
                editor.read(),
                {
                    "id": offer,
                    "extempore/evaluated": "(+ 1 2)",
                    "file": "/a/song.xtm",
                    "line": 7,
                    "extempore/client": "claude",
                },
            )

            # one which failed says so, with its error
            sender.request(op="load-file", file="1\n(car 1)", **{"file-path": "/b.xtm"})
            heard = editor.read()
            self.assertEqual(
                (heard["extempore/evaluated"], heard["file"], heard["failed"]),
                ("1\n(car 1)", "/b.xtm", 1),
            )
            self.assertEqual(heard["extempore/error"]["line"], 2)

            # and what isn't an eval is nothing to hear of
            sender.request(op="completions", prefix="ca")
            sender.request(op="eval", code="'last")
            self.assertEqual(editor.read()["extempore/evaluated"], "'last")

    def test_an_editor_can_hear_of_events_ahead_of_their_time(self) -> None:
        wanted = "(sys:telemetry-wanted?)"
        with self.xtm.client() as plain, self.xtm.client() as editor:
            plain.send(op="extempore/editor", name="plain")
            plain.request(op="describe")
            self.assertEqual(values(self.eval(wanted)), ["#f"])
            plain.read()  # of that eval
            offer = editor.send(op="extempore/editor", name="an-editor", events=1)
            editor.request(op="describe")
            self.eval(
                f"""(begin (define heard-loop (lambda (n) n))
                           (callback (+ (now) *samplerate*) 'heard-loop 1)
                           (telemetry:event-from '(("a b" . 1) ("c" . 0)) 'd1 (now) 100 'bd)
                           {wanted})"""
            )
            event = editor.read()
            self.assertEqual(
                (event["id"], event["extempore/event"], event["lasts"]),
                (offer, "heard-loop", 0),
            )
            self.assertAlmostEqual(event["in"], 1_000_000, delta=200_000)
            self.assertNotIn("steps", event)
            stepped = editor.read()
            self.assertEqual(stepped["extempore/event"], "d1")
            self.assertEqual(stepped["steps"], [["a b", 1], ["c", 0]])
            # the eval they came from has ended since, which is all one which
            # didn't ask for events hears of
            self.assertIn("extempore/evaluated", editor.read())
            self.assertIn("extempore/evaluated", plain.read())
        # nobody is left to tell
        deadline = time.monotonic() + 10
        while values(self.eval(wanted)) != ["#f"]:
            self.assertLess(time.monotonic(), deadline)

    def test_an_eval_which_logs_an_error_is_an_eval_error(self) -> None:
        rs = self.eval(
            """(begin (log:error "the first" 'problem) (log:error "another") 42)"""
        )
        self.assertEqual(values(rs), ["42"])
        (failed,) = [r for r in rs if "eval-error" in r.get("status", [])]
        self.assertEqual(failed["ex"], "logged-error")
        self.assertEqual(
            failed["extempore/error"],
            {"kind": "logged-error", "message": "the first problem"},
        )
        # a warning is no error, and nor is one raised reported twice
        rs = self.eval("""(log:emit 'warning #f "take care")""")
        self.assertEqual([r for r in rs if "eval-error" in r.get("status", [])], [])
        rs = self.eval("(car 5)")
        self.assertEqual(len([r for r in rs if "eval-error" in r.get("status", [])]), 1)

    def test_xtlang_compile_error(self) -> None:
        rs = self.eval("(bind-func nrepl_bad_fn (lambda (x:i64) (+ x 1.0)))")
        (error,) = [r for r in rs if "ex" in r]
        self.assertEqual(error["ex"], "xtlang-type-error")
        self.assertEqual(error["status"], ["eval-error"])
        err = "".join(r["err"] for r in rs if "err" in r)
        self.assertIn("no overload matches the argument types [i64,double]", err)
        self.assertTrue(
            err.startswith("error: couldn't resolve the type of nrepl_bad_fn\n"), err
        )
        self.assertEqual(err.count("couldn't resolve"), 1)
        self.assertNotIn("\x1b", err)
        # the report reaches the client once, as err, not as out too
        self.assertNotIn("couldn't resolve", out(rs))
        self.xtm.wait_for("couldn't resolve the type of nrepl_bad_fn")

    def test_xtlang_compiles_and_runs(self) -> None:
        rs = self.eval(
            "(bind-func nrepl_twice (lambda (x:i64) (* x 2))) (nrepl_twice 21)"
        )
        self.assertEqual(values(rs)[-1], "42")
        self.assertIn("Compiled:", out(rs))

    def test_an_eval_after_errors_succeeds(self) -> None:
        for _ in range(3):
            self.eval("(car 5)")
        rs = self.eval("(+ 1 1)")
        self.assertEqual(values(rs), ["2"])
        self.assertEqual(statuses(rs), ["done"])

    def test_file_and_line_place_errors(self) -> None:
        rs = self.eval("\n; a comment\n\n  (car 5)", file="/music/song.xtm", line=10)
        (error,) = [r for r in rs if "ex" in r]
        self.assertEqual(error["extempore/error"]["line"], 13)
        self.assertEqual(error["extempore/error"]["file"], "/music/song.xtm")
        err = "".join(r["err"] for r in rs if "err" in r)
        self.assertIn("/music/song.xtm:13", err)

    def test_read_error(self) -> None:
        rs = self.eval("(+ 1 2)\n\n(car (list 1)", file="song.xtm", line=1)
        self.assertEqual(values(rs), ["3"])
        (error,) = [r for r in rs if "ex" in r]
        self.assertEqual(error["extempore/error"]["line"], 3)
        self.assertEqual(statuses(rs), ["eval-error", "done"])

    def test_non_utf8_code(self) -> None:
        rs = self.eval(b'(string-length "\xff\xfe")')  # type: ignore[arg-type]
        self.assertEqual(values(rs), ["2"])

    def test_load_file_sends_the_last_value(self) -> None:
        with self.xtm.client() as c:
            rs = c.request(
                op="load-file",
                file="(define nrepl-lf 1)\n(+ nrepl-lf 41)\n",
                **{"file-path": "lib/thing.xtm"},
            )
        self.assertEqual(values(rs), ["42"])
        with self.xtm.client() as c:
            rs = c.request(
                op="load-file",
                file="(+ 1 2)\n\n(car 5)\n",
                **{"file-path": "lib/thing.xtm"},
            )
        err = "".join(r["err"] for r in rs if "err" in r)
        self.assertIn("lib/thing.xtm:3", err)
        self.assertEqual(values(rs), [])

    # --- sessions -------------------------------------------------------

    def test_sessions(self) -> None:
        with self.xtm.client() as c:
            (cloned,) = c.request(op="clone")
            session = cloned["new-session"]
            (listed,) = c.request(op="ls-sessions")
            self.assertIn(session, listed["sessions"])
            rs = c.request(op="eval", code="(+ 2 2)", session=session)
            self.assertEqual(values(rs), ["4"])
            self.assertTrue(all(r["session"] == session for r in rs))
            (closed,) = c.request(op="close", session=session)
            self.assertEqual(closed["status"], ["session-closed", "done"])
            (gone,) = c.request(op="eval", code="1", session=session)
            self.assertEqual(gone["status"], ["error", "unknown-session", "done"])

    def test_sessions_close_with_their_connection_but_definitions_stay(self) -> None:
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            c.request(op="eval", code="(define nrepl-kept 99)", session=session)
        time.sleep(0.5)  # the server notices the disconnect on its next poll
        with self.xtm.client() as c:
            (listed,) = c.request(op="ls-sessions")
            self.assertNotIn(session, listed["sessions"])
            (gone,) = c.request(op="eval", code="1", session=session)
            self.assertIn("unknown-session", gone["status"])
            self.assertEqual(values(c.request(op="eval", code="nrepl-kept")), ["99"])

    def test_utility_session_runs_while_primary_is_busy(self) -> None:
        busy_loop = (
            "(let loop ((i 0)) (if (< i 10000000) (begin (set! i (+ i 1)) (loop i)) i))"
        )
        with self.xtm.client() as busy, self.xtm.client() as c:
            busy_id = busy.send(op="eval", code=busy_loop)
            session = c.request(op="clone", **{"extempore/process": "utility"})[0][
                "new-session"
            ]
            rs = c.request(op="eval", code="(ipc:get-process-name)", session=session)
            utility_done = time.monotonic()
            self.assertEqual(values(rs), ['"utility"'])
            self.assertEqual(values(list(busy.responses(busy_id))), ["10000000"])
            self.assertLess(utility_done + 0.1, time.monotonic())

    def test_clone_unknown_process(self) -> None:
        with self.xtm.client() as c:
            (msg,) = c.request(op="clone", **{"extempore/process": "nonesuch"})
        self.assertEqual(msg["status"], ["error", "unknown-process", "done"])

    def test_replies_go_only_to_the_requester(self) -> None:
        results: dict[str, list[dict]] = {}

        def run(name: str) -> None:
            with self.xtm.client() as c:
                results[name] = c.request(
                    op="eval", code=f'(dotimes (i 50) (println "{name}" i)) "{name}"'
                )

        threads = [
            threading.Thread(target=run, args=(n,)) for n in ("alpha", "beta", "gamma")
        ]
        for t in threads:
            t.start()
        for t in threads:
            t.join()
        for name, rs in results.items():
            text = out(rs)
            self.assertEqual(text.count(name), 50, name)
            for other in results:
                if other != name:
                    self.assertNotIn(other, text)
            self.assertEqual(values(rs)[-1], f'"{name}"')

    # --- completions and lookup -------------------------------------------

    def candidates(self, c, prefix: str) -> dict[str, str]:
        (reply,) = c.request(op="completions", prefix=prefix)
        self.assertEqual(reply["status"], ["done"])
        return {item["candidate"]: item["type"] for item in reply["completions"]}

    def test_completions_of_scheme_and_xtlang_names(self) -> None:
        with self.xtm.client() as c:
            c.request(
                op="eval",
                code="""
                (define nrepl-complete-var 1)
                (define (nrepl-complete-fn x) x)
                (define-macro (nrepl-complete-macro x) x)
                (bind-func nrepl_complete_xt (lambda (x:i64) (* x 2)))
                (bind-type NreplCompleteType <i64,double>)""",
            )
            found = self.candidates(c, "nrepl-complete-")
            self.assertEqual(
                found,
                {
                    "nrepl-complete-fn": "function",
                    "nrepl-complete-macro": "macro",
                    "nrepl-complete-var": "var",
                },
            )
            self.assertEqual(list(found), sorted(found))
            self.assertEqual(
                self.candidates(c, "nrepl_complete_"), {"nrepl_complete_xt": "function"}
            )
            # a type has no Scheme binding: the compiler's caches know it
            self.assertEqual(
                self.candidates(c, "NreplComplete")["NreplCompleteType"], "class"
            )
            self.assertEqual(self.candidates(c, "bind-fu")["bind-func"], "special-form")
            self.assertEqual(self.candidates(c, "no-such-prefix-anywhere"), {})
            self.assertEqual(self.candidates(c, ""), {})

    def test_completions_are_capped(self) -> None:
        with self.xtm.client() as c:
            (reply,) = c.request(op="completions", prefix="x")
            self.assertEqual(len(reply["completions"]), 200)
            self.assertEqual(reply["extempore/more"], 1)
            (reply,) = c.request(op="completions", prefix="nrepl:eval-")
            self.assertNotIn("extempore/more", reply)

    # A library says which values an argument takes (runtime/index.xtm), and a
    # request says which call its cursor is in.
    VALUES = """
        (index:publish "nrepl:tracks" '((bass "acid" "a bassline synth") drums))
        (index:publish "nrepl:buses" '(master))
        (index:publish "nrepl:params/bass" '((cutoff "default 400.0" "filter cutoff in Hz") (res "" "")))
        (index:arguments 'nrepl-ctl '(("nrepl:tracks" "nrepl:buses")) '("nrepl:params/{0}" #f))
        (index:arguments 'nrepl-note '(#f "nrepl:tracks"))
        (define nrepl-res 1)"""

    def argument_values(
        self, c, prefix: str, head: str, arg: int, before: list[str], quoted=True
    ):
        (reply,) = c.request(
            op="completions",
            prefix=prefix,
            **{
                "extempore/head": head,
                "extempore/arg": arg,
                "extempore/before": before,
            },
            **({"extempore/quoted": 1} if quoted else {}),
        )
        self.assertEqual(reply["status"], ["done"])
        return reply["completions"]

    def test_completions_of_an_arguments_values(self) -> None:
        with self.xtm.client() as c:
            c.request(op="eval", code=self.VALUES)
            # each set the argument draws from, in order, and with no prefix
            self.assertEqual(
                self.argument_values(c, "", "nrepl-ctl", 0, []),
                [
                    {
                        "candidate": "bass",
                        "type": "value",
                        "extempore/detail": "acid",
                        "doc": "a bassline synth",
                    },
                    {"candidate": "drums", "type": "value"},
                    {"candidate": "master", "type": "value"},
                ],
            )
            self.assertEqual(
                [
                    v["candidate"]
                    for v in self.argument_values(c, "dr", "nrepl-ctl", 0, [])
                ],
                ["drums"],
            )
            # {0} is the first argument as written: a quoted symbol or a string
            for track in ("'bass", '"bass"'):
                self.assertEqual(
                    self.argument_values(c, "", "nrepl-ctl", 1, [track]),
                    [
                        {
                            "candidate": "cutoff",
                            "type": "value",
                            "extempore/detail": "default 400.0",
                            "doc": "filter cutoff in Hz",
                        },
                        {"candidate": "res", "type": "value"},
                    ],
                )
            # the arguments after the fixed ones repeat: name, value, name, ...
            names = lambda found: [v["candidate"] for v in found]  # noqa: E731
            before = ["'bass", "'cutoff", "800"]
            self.assertEqual(
                names(self.argument_values(c, "", "nrepl-ctl", 3, before)),
                ["cutoff", "res"],
            )
            self.assertEqual(
                names(self.argument_values(c, "", "nrepl-ctl", 2, before[:2])), []
            )
            # an argument which isn't written out names no set, nor does a
            # track with no set, an argument with none or an unknown function
            self.assertEqual(self.argument_values(c, "", "nrepl-ctl", 1, ["track"]), [])
            self.assertEqual(
                self.argument_values(c, "", "nrepl-ctl", 1, ["'drums"]), []
            )
            self.assertEqual(self.argument_values(c, "", "nrepl-note", 0, []), [])
            self.assertEqual(self.argument_values(c, "", "nrepl-unknown", 0, []), [])
            self.assertEqual(
                names(self.argument_values(c, "", "nrepl-note", 1, ["60"])),
                ["bass", "drums"],
            )
            # in quoted data the values are all there is; elsewhere what is
            # defined follows them, and where there are no values it is alone
            self.assertEqual(
                names(self.argument_values(c, "nrepl-re", "nrepl-ctl", 1, ["'bass"])),
                [],
            )
            found = self.argument_values(
                c, "re", "nrepl-ctl", 1, ["'bass"], quoted=False
            )
            self.assertEqual(
                (found[0]["candidate"], found[0]["type"]), ("res", "value")
            )
            self.assertIn({"candidate": "reverse", "type": "function"}, found[1:])
            self.assertEqual(
                names(self.argument_values(c, "nrepl-re", "nrepl-ctl", 1, ["'drums"])),
                ["nrepl-res"],
            )
            # a set which is published again with nothing in it is gone
            c.request(op="eval", code='(index:publish "nrepl:params/bass" (list))')
            self.assertEqual(self.argument_values(c, "", "nrepl-ctl", 1, ["'bass"]), [])

    def test_completions_of_an_arguments_names(self) -> None:
        with self.xtm.client() as c:
            # a set of variables' names: an instrument, say
            c.request(
                op="eval",
                code="""
                (index:publish "nrepl:synths" '((nrepl-synth-a "fm" "an FM synth") nrepl-synth-b) 'names)
                (index:arguments 'nrepl-play '("nrepl:synths"))
                (define nrepl-synth-a 1)
                (define nrepl-synth-c 1)""",
            )
            # they are of the type var, which is written without a quote
            synths = [
                {
                    "candidate": "nrepl-synth-a",
                    "type": "var",
                    "extempore/detail": "fm",
                    "doc": "an FM synth",
                },
                {"candidate": "nrepl-synth-b", "type": "var"},
            ]
            self.assertEqual(
                self.argument_values(c, "", "nrepl-play", 0, [], quoted=False), synths
            )
            # and each is there once, before whatever else is defined
            self.assertEqual(
                self.argument_values(
                    c, "nrepl-synth", "nrepl-play", 0, [], quoted=False
                ),
                [*synths, {"candidate": "nrepl-synth-c", "type": "var"}],
            )

    def test_lookup_of_an_arguments_value(self) -> None:
        with self.xtm.client() as c:
            c.request(op="eval", code=self.VALUES)
            call = {
                "extempore/head": "nrepl-ctl",
                "extempore/arg": 1,
                "extempore/before": ["'bass"],
            }
            (reply,) = c.request(
                op="lookup", sym="cutoff", **call, **{"extempore/quoted": 1}
            )
            self.assertEqual(
                reply["info"],
                {
                    "name": "cutoff",
                    "doc": "filter cutoff in Hz",
                    "extempore/detail": "default 400.0",
                    "extempore/kind": "value",
                },
            )
            # outside quoted data it is a name like any other
            (reply,) = c.request(op="lookup", sym="cutoff", **call)
            self.assertEqual(reply["status"], ["no-info", "done"])
            (reply,) = c.request(
                op="lookup", sym="nrepl-res", **call, **{"extempore/quoted": 1}
            )
            self.assertEqual(reply["info"]["extempore/kind"], "scheme variable")

    def test_lookup(self) -> None:
        with self.xtm.client() as c:
            c.request(
                op="eval",
                code="""
                (bind-func nrepl_lookup_xt "doubles its argument" (lambda (x:i64) (* x 2)))
                (define (nrepl-lookup-fn a b) a)""",
            )
            (reply,) = c.request(op="lookup", sym="nrepl_lookup_xt")
            self.assertEqual(reply["status"], ["done"])
            info = reply["info"]
            self.assertEqual(info["name"], "nrepl_lookup_xt")
            self.assertEqual(info["extempore/type"], "[i64,i64]*")
            self.assertEqual(info["extempore/kind"], "closure")
            self.assertEqual(info["arglists-str"], "(x)")
            self.assertEqual(info["doc"], "doubles its argument")
            (reply,) = c.request(op="lookup", sym="nrepl-lookup-fn")
            self.assertEqual(reply["info"]["arglists-str"], "(a b)")
            self.assertEqual(reply["info"]["extempore/kind"], "scheme closure")
            self.assertNotIn("doc", reply["info"])
            self.assertNotIn("file", reply["info"])  # the eval named no file
            (reply,) = c.request(op="lookup", sym="nothing-by-this-name")
            self.assertEqual(reply["status"], ["no-info", "done"])
            self.assertNotIn("info", reply)

    def test_lookup_of_scheme_names(self) -> None:
        with self.xtm.client() as c:
            c.request(
                op="eval",
                code="""
                (define (nrepl-doc-fn a . rest)
                  "Adds things up.
                   And so on."
                  a)
                (define nrepl-doc-any (lambda args "takes anything" args))
                (define-macro (nrepl-doc-macro x) "a macro" x)
                (define nrepl-doc-made ((lambda () (lambda (x) x))))
                (index:describe 'nrepl-doc-made '(pattern) "made by another function")
                (define nrepl-doc-var 42)""",
            )

            def info(sym: str) -> dict:
                (reply,) = c.request(op="lookup", sym=sym)
                return reply["info"]

            # a docstring is shown without the indentation of its place
            self.assertEqual(
                info("nrepl-doc-fn"),
                {
                    "name": "nrepl-doc-fn",
                    "arglists-str": "(a . rest)",
                    "doc": "Adds things up.\nAnd so on.",
                    "extempore/kind": "scheme closure",
                },
            )
            self.assertEqual(info("nrepl-doc-any")["arglists-str"], "(. args)")
            self.assertEqual(info("nrepl-doc-any")["doc"], "takes anything")
            self.assertEqual(info("nrepl-doc-macro")["arglists-str"], "(x)")
            self.assertEqual(info("nrepl-doc-macro")["doc"], "a macro")
            self.assertEqual(info("nrepl-doc-macro")["extempore/kind"], "scheme macro")
            # what is declared for a name stands in for its own
            self.assertEqual(info("nrepl-doc-made")["arglists-str"], "(pattern)")
            self.assertEqual(info("nrepl-doc-made")["doc"], "made by another function")
            self.assertEqual(
                info("nrepl-doc-var"),
                {"name": "nrepl-doc-var", "extempore/kind": "scheme variable"},
            )
            # a function made in C has its documentation, and no arguments
            self.assertEqual(info("car")["extempore/kind"], "scheme function")
            self.assertIn("first element", info("car")["doc"])
            self.assertNotIn("arglists-str", info("car"))

    def test_lookup_says_where_a_name_was_defined(self) -> None:
        with tempfile.TemporaryDirectory() as tmp, self.xtm.client() as c:
            lib = Path(tmp).resolve() / "where lib.xtm"
            lib.write_text(
                ";; a library\n\n(define nrepl-where-var 1)\n"
                "(bind-func nrepl_where_xt:[i64,i64]*\n  (lambda (x) x))\n"
            )

            def where(sym: str) -> tuple:
                (reply,) = c.request(op="lookup", sym=sym)
                info = reply["info"]
                return (Path(info["file"]), info["line"]) if "file" in info else None

            # a file which is loaded
            c.request(op="eval", code=f'(sys:load "{lib.as_posix()}")')
            self.assertEqual(where("nrepl-where-var"), (lib, 3))
            self.assertEqual(where("nrepl_where_xt"), (lib, 4))
            # code which comes with its file's path, and the line it starts on
            song = Path(tmp).resolve() / "song.xtm"
            c.request(
                op="eval",
                code="(define nrepl-where-a 1)\n\n(define (nrepl-where-b) 2)",
                file=str(song),
                line=10,
            )
            self.assertEqual(where("nrepl-where-a"), (song, 10))
            self.assertEqual(where("nrepl-where-b"), (song, 12))
            c.request(
                op="load-file",
                file="\n(define nrepl-where-b 3)\n",
                **{"file-path": str(song), "file-name": "song.xtm"},
            )
            self.assertEqual(where("nrepl-where-b"), (song, 2))
            # the newest definition is the one: here, the library's again
            c.request(
                op="eval", code="(define nrepl-where-var 2)", file=str(song), line=1
            )
            self.assertEqual(where("nrepl-where-var"), (song, 1))
            c.request(op="eval", code=f'(sys:load "{lib.as_posix()}")')
            self.assertEqual(where("nrepl-where-var"), (lib, 3))
            # the runtime's own files, and a library's (whose xtlang came
            # from the AOT cache)
            file, line = where("sys:load")
            self.assertEqual(file.name, "scheme.xtm")
            self.assertGreater(line, 1)
            self.assertEqual(where("cosr")[0].name, "scheme.xtm")
            self.assertEqual(where("print_return")[0].name, "base.xtm")
            # a function made in C was defined in no file
            self.assertIsNone(where("car"))

    def test_completions_and_lookup_need_their_argument(self) -> None:
        with self.xtm.client() as c:
            (reply,) = c.request(op="completions")
            self.assertEqual(reply["status"], ["error", "no-symbol", "done"])
            (reply,) = c.request(op="lookup")
            self.assertEqual(reply["status"], ["error", "no-symbol", "done"])

    # --- interrupt ------------------------------------------------------

    LONG_LOOP = "(let loop ((i 0)) (set! nrepl-spin i) (loop (+ i 1)))"

    def test_interrupt_a_running_eval(self) -> None:
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            c.request(op="eval", code="(define nrepl-spin 0)", session=session)
            eval_id = c.send(op="eval", code=self.LONG_LOOP, session=session)
            time.sleep(0.5)
            (ack,) = c.request(
                op="interrupt", session=session, **{"interrupt-id": eval_id}
            )
            self.assertEqual(ack["status"], ["done"])
            rs = list(c.responses(eval_id))
            self.assertEqual(statuses(rs), ["interrupted", "done"])
            self.assertEqual(
                values(c.request(op="eval", code="(+ 1 1)", session=session)), ["2"]
            )

    def test_an_interrupt_leaves_the_input_port_alone(self) -> None:
        # s7 puts stdin in its place, and a callback which sleeps goes on to
        # read from it: with a terminal there, that hung the session
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            c.request(op="eval", code="(define nrepl-spin 0)", session=session)
            eval_id = c.send(op="eval", code=self.LONG_LOOP, session=session)
            time.sleep(0.5)
            c.request(op="interrupt", session=session, **{"interrupt-id": eval_id})
            self.assertIn("interrupted", statuses(list(c.responses(eval_id))))
            code = "(eq? (current-input-port) *stdin*)"
            self.assertEqual(values(c.request(op="eval", code=code)), ["#f"])

    def test_interrupt_without_an_id_stops_the_sessions_eval(self) -> None:
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            c.request(op="eval", code="(define nrepl-spin 0)", session=session)
            eval_id = c.send(op="eval", code=self.LONG_LOOP, session=session)
            time.sleep(0.5)
            c.request(op="interrupt", session=session)
            self.assertIn("interrupted", statuses(list(c.responses(eval_id))))

    def test_interrupt_an_eval_which_is_still_waiting_its_turn(self) -> None:
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            c.request(
                op="eval",
                code="(define nrepl-spin 0) (define nrepl-ran #f)",
                session=session,
            )
            running = c.send(op="eval", code=self.LONG_LOOP, session=session)
            waiting = c.send(op="eval", code="(set! nrepl-ran #t)", session=session)
            time.sleep(0.5)
            (ack,) = c.request(
                op="interrupt", session=session, **{"interrupt-id": waiting}
            )
            self.assertEqual(ack["status"], ["done"])
            c.request(op="interrupt", session=session, **{"interrupt-id": running})
            self.assertIn("interrupted", statuses(list(c.responses(running))))
            # its turn comes, and it says it was interrupted without running
            self.assertEqual(
                statuses(list(c.responses(waiting))), ["interrupted", "done"]
            )
            self.assertEqual(
                values(c.request(op="eval", code="nrepl-ran", session=session)), ["#f"]
            )

    def test_interrupt_replies(self) -> None:
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            (idle,) = c.request(op="interrupt", session=session)
            self.assertEqual(idle["status"], ["session-idle", "done"])
            (unknown,) = c.request(op="interrupt", session="no-such-session")
            self.assertEqual(unknown["status"], ["error", "unknown-session", "done"])
            c.request(op="eval", code="(define nrepl-spin 0)", session=session)
            eval_id = c.send(op="eval", code=self.LONG_LOOP, session=session)
            time.sleep(0.5)
            (mismatch,) = c.request(
                op="interrupt", session=session, **{"interrupt-id": "other"}
            )
            self.assertEqual(
                mismatch["status"], ["error", "interrupt-id-mismatch", "done"]
            )
            c.request(op="interrupt", session=session, **{"interrupt-id": eval_id})
            self.assertIn("interrupted", statuses(list(c.responses(eval_id))))

    # Loops with no begin in them, which s7 runs in C when it's let to (its tc,
    # recur and optimised do ops): see Begin_Hook_Interval in src/s7.c.
    TIGHT_LOOPS = {
        "named let": "(let loop ((i 0)) (loop (+ i 1)))",
        "tail call": "(begin (define (nrepl-tc n) (nrepl-tc (+ n 1))) (nrepl-tc 0))",
        "mutual recursion": "(begin (define (nrepl-ping n) (nrepl-pong n))"
        " (define (nrepl-pong n) (nrepl-ping (+ n 1))) (nrepl-ping 0))",
        "do, no body": "(do ((i 0 (+ i 1))) (#f))",
        "do in a function": "(begin (define (nrepl-sum n) (let ((x 0))"
        " (do ((i 0 (+ i 1))) ((= i n) x) (set! x (+ x i))))) (nrepl-sum (expt 10 12)))",
        "recursion": "(begin (define (nrepl-fib n)"
        " (if (< n 2) n (+ (nrepl-fib (- n 1)) (nrepl-fib (- n 2))))) (nrepl-fib 60))",
    }

    def test_interrupt_a_tight_loop(self) -> None:
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            for name, code in self.TIGHT_LOOPS.items():
                with self.subTest(name):
                    eval_id = c.send(op="eval", code=code, session=session)
                    time.sleep(0.3)
                    c.request(
                        op="interrupt", session=session, **{"interrupt-id": eval_id}
                    )
                    self.assertEqual(
                        statuses(list(c.responses(eval_id))), ["interrupted", "done"]
                    )
                    self.assertEqual(
                        values(c.request(op="eval", code="(+ 1 1)", session=session)),
                        ["2"],
                    )

    def test_a_library_whose_load_was_interrupted_loads_again(self) -> None:
        (self.xtm.cwd / "stopped.xtm").write_text("""
            (sys:load-preload-check 'stopped)
            (xtc:aot:load-ir "xtmbase") ; which is there already
            (let wait () (if (not (defined? 'stopped:go)) (wait)))
            (define stopped:end 'reached)""")
        load = '(sys:load "stopped.xtm")'
        loaded = "(sys:lib-loaded? 'stopped)"
        with self.xtm.client() as c:
            session = c.request(op="clone")[0]["new-session"]
            eval_id = c.send(op="eval", code=load, session=session)
            time.sleep(0.5)
            c.request(op="interrupt", session=session, **{"interrupt-id": eval_id})
            self.assertIn("interrupted", statuses(list(c.responses(eval_id))))
            self.assertEqual(values(c.request(op="eval", code=loaded)), ["#f"])
            rs = c.request(op="eval", code=f"(define stopped:go #t) {load} stopped:end {loaded}")
            self.assertEqual(values(rs)[1:], ["#t", "reached", "#t"], rs)
            # and not a third time
            rs = c.request(op="eval", code=f"(set! stopped:end 'left) {load} stopped:end")
            self.assertEqual(values(rs)[1:], ["#t", "left"], rs)

    def test_time_limit_stops_a_tight_loop(self) -> None:
        with self.xtm.client() as c:
            c.request(op="eval", code="(sys:set-default-timeout 44100)")
            try:
                rs = c.request(op="eval", code=self.TIGHT_LOOPS["named let"])
            finally:
                c.request(op="eval", code="(sys:set-default-timeout (* 44100 60))")
        self.assertEqual(statuses(rs), ["eval-error", "done"])
        self.assertIn("time limit", "".join(r.get("err", "") for r in rs))

    def test_time_limit(self) -> None:
        with self.xtm.client() as c:
            c.request(
                op="eval", code="(define nrepl-spin 0) (sys:set-default-timeout 44100)"
            )
            try:
                rs = c.request(op="eval", code=self.LONG_LOOP)
            finally:
                c.request(op="eval", code="(sys:set-default-timeout (* 44100 60))")
        self.assertEqual(statuses(rs), ["eval-error", "done"])
        self.assertIn("time limit", "".join(r.get("err", "") for r in rs))

    # --- the wire -------------------------------------------------------

    def raw(self, rcvbuf: int | None = None) -> socket.socket:
        s = socket.socket()
        if rcvbuf is not None:
            # before connecting, or the window it advertises is already set
            s.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, rcvbuf)
        s.settimeout(30)
        s.connect(("127.0.0.1", self.xtm.port))
        return s

    def test_frames_split_across_reads_and_joined_in_one(self) -> None:
        with self.xtm.client() as c:
            msg = bencode({"op": "eval", "code": "(+ 40 2)", "id": "slow"})
            for i in range(len(msg)):
                c.sock.sendall(msg[i : i + 1])
                time.sleep(0.002)
            self.assertEqual(values(list(c.responses("slow"))), ["42"])
            c.sock.sendall(
                bencode({"op": "eval", "code": "1", "id": "a"})
                + bencode({"op": "eval", "code": "2", "id": "b"})
            )
            self.assertEqual(values(list(c.responses("a"))), ["1"])
            self.assertEqual(values(list(c.responses("b"))), ["2"])

    def test_malformed_input_closes_only_that_connection(self) -> None:
        with self.raw() as s:
            s.sendall(b"this is not bencode")
            data = s.recv(65536)
            self.assertIn(b"decode-error", data)
            s.settimeout(10)
            self.assertEqual(s.recv(65536), b"")
        with self.raw() as s:
            s.sendall(b"d4:code1:12:op4:eval99999999999:")
            self.assertIn(b"too large", s.recv(65536))
        self.assertEqual(values(self.eval("(+ 1 1)")), ["2"])

    def test_disconnect_mid_eval(self) -> None:
        with self.xtm.client() as c:
            c.send(
                op="eval",
                code="(let loop ((i 0)) (if (< i 2000000) (begin (println i) (loop (+ i 1)))))",
            )
        self.assertEqual(values(self.eval("(+ 2 3)")), ["5"])

    def test_a_client_that_never_reads_is_dropped(self) -> None:
        s = self.raw(rcvbuf=4096)
        s.sendall(
            bencode(
                {
                    "op": "eval",
                    "id": "flood",
                    "code": "(dotimes (i 120000) (println (make-string 500 #\\x)))",
                }
            )
        )
        # the eval runs to its end although the client reads nothing
        deadline = time.monotonic() + 120
        while time.monotonic() < deadline:
            if values(self.eval("(+ 1 1)")) == ["2"]:
                break
        s.settimeout(30)
        received = 0
        try:
            while chunk := s.recv(1 << 20):
                received += len(chunk)
        except OSError:
            pass
        s.close()
        # Cut off, not delivered in full. The server holds 16 MiB for a client, and
        # Windows can take as much again in one send.
        self.assertLess(received, 120000 * 501)

    def test_the_old_eval_server_still_works(self) -> None:
        with socket.create_connection(
            ("127.0.0.1", self.xtm.eval_port), timeout=30
        ) as s:
            banner = s.recv(4096)
            self.assertTrue(banner.endswith(b"\0"))
            s.sendall(b"(+ 1 2)\r\n")
            self.assertEqual(s.recv(4096), b"3\0")


class Startup(unittest.TestCase):
    def test_port_zero_writes_and_removes_nrepl_port(self) -> None:
        with Extempore() as xtm:
            port_file = xtm.cwd / ".nrepl-port"
            self.assertEqual(int(port_file.read_text()), xtm.port)
            with xtm.client() as other, xtm.client() as c:
                c.send(op="eval", code="(quit 0)")
                self.assertEqual(xtm.proc.wait(timeout=30), 0)
                with self.assertRaises((ConnectionError, OSError)):
                    other.request(op="describe")
            self.assertFalse(port_file.exists())

    def test_an_explicit_port_in_use_is_fatal(self) -> None:
        with socket.socket() as blocker:
            blocker.bind(("127.0.0.1", 0))
            blocker.listen()
            port = blocker.getsockname()[1]
            with Extempore(nrepl_port=port, ready=None) as xtm:
                self.assertNotEqual(xtm.proc.wait(timeout=60), 0)
                self.assertIn("could not listen", xtm.console_text())

    def test_the_default_port_in_use_is_a_warning(self) -> None:
        with socket.socket() as blocker:
            try:
                blocker.bind(("127.0.0.1", client.DEFAULT_PORT))
            except OSError:
                self.skipTest("the default nREPL port is already in use")
            blocker.listen()
            with Extempore(
                nrepl_port=None, ready="Ready: connect your editor to port"
            ) as xtm:
                self.assertIn("could not listen", xtm.console_text())
                with socket.create_connection(
                    ("127.0.0.1", xtm.eval_port), timeout=60
                ) as s:
                    s.recv(4096)
                    s.sendall(b"(+ 1 2)\r\n")
                    self.assertEqual(s.recv(4096), b"3\0")

    def test_a_second_extempore_on_the_next_port_up(self) -> None:
        with Extempore() as first:
            port = first.eval_port + 1
            if not is_free(port):
                self.skipTest(f"port {port} is in use")
            # its utility process would have the first one's port
            with Extempore(eval_port=port, ready=None) as second:
                second.port = int(second.wait_for(BANNER, 60).group(1))
                second.wait_for(rf"Ready: .* legacy server on {port}\b", 60)
                with second.client() as c:
                    made = c.request(op="clone", **{"extempore/process": "utility"})
                    rs = c.request(op="eval", code="(ipc:get-process-name)",
                                   session=made[0]["new-session"])
                    self.assertEqual(values(rs), ['"utility"'])

    def test_an_explicit_legacy_port_in_use_is_fatal(self) -> None:
        with Extempore() as first:
            with Extempore(eval_port=first.eval_port, ready=None) as second:
                self.assertEqual(second.proc.wait(timeout=60), 1)
                self.assertIn("could not listen", second.console_text())
            # and so is one which only the first one's utility process has
            with Extempore(eval_port=first.eval_port - 1, ready=None) as second:
                self.assertEqual(second.proc.wait(timeout=60), 1)

    def test_a_restart_with_an_editor_still_connected(self) -> None:
        with Extempore() as first:
            port = first.eval_port
            editor = socket.create_connection(("127.0.0.1", port), timeout=60)
            editor.sendall(b"(quit)\r\n")
            first.proc.wait(timeout=60)
        with editor, Extempore(eval_port=port, ready=None) as second:
            second.wait_for(rf"Ready: .* legacy server on {port}\b", 60)

    def test_no_nrepl(self) -> None:
        with Extempore(
            "--no-nrepl", nrepl_port=None, ready="Ready: connect your editor to port"
        ) as xtm:
            self.assertNotIn("nREPL", xtm.console_text())

    def test_a_request_before_startup_finishes_is_answered_after_it(self) -> None:
        with Extempore() as xtm:
            with xtm.client() as c:
                # base is still loading, or just has: either way the eval sees it
                rs = c.request(op="eval", code="(sys:lib-loaded? 'base)")
        self.assertEqual(values(rs), ["#t"])


if __name__ == "__main__":
    unittest.main()
