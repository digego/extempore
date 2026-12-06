"""extempore lsp, spoken to as an editor speaks to it: JSON-RPC on its stdin
and stdout, with and without an extempore for it to evaluate in."""

from __future__ import annotations

import json
import os
import queue
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "nrepl"))
from harness import BIN, Extempore, _free  # noqa: E402
from test_telemetry import Listener

URI = "file:///tmp/extempore-lsp-test/song.xtm"


class Editor:
    """A language client: starts `extempore lsp` and exchanges messages."""

    def __init__(
        self,
        *args: str,
        options: dict | None = None,
        utf8: bool = False,
        name: str | None = None,
        edits: bool = False,
    ):
        self.proc = subprocess.Popen(
            [str(BIN), "lsp", *args],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        self.inbox: queue.Queue[dict] = queue.Queue()
        self.kept: list[dict] = []
        self.ids = 0
        self.reader = threading.Thread(target=self._read, daemon=True)
        self.reader.start()
        capabilities: dict = (
            {"general": {"positionEncodings": ["utf-8", "utf-16"]}} if utf8 else {}
        )
        if edits:
            capabilities["workspace"] = {
                "applyEdit": True,
                "workspaceEdit": {"documentChanges": True},
            }
        self.capabilities = self.request(
            "initialize",
            {
                "processId": None,
                "rootUri": None,
                "capabilities": capabilities,
                "initializationOptions": options or {},
                **({"clientInfo": {"name": name}} if name else {}),
            },
        )["capabilities"]
        self.notify("initialized", {})

    def _read(self) -> None:
        out = self.proc.stdout
        assert out
        while True:
            length = 0
            while True:
                line = out.readline()
                if not line:
                    return
                if line in (b"\r\n", b"\n"):
                    break
                if line.lower().startswith(b"content-length:"):
                    length = int(line.split(b":")[1])
            self.inbox.put(json.loads(out.read(length)))

    def _send(self, message: dict) -> None:
        body = json.dumps({"jsonrpc": "2.0", **message}).encode()
        assert self.proc.stdin
        self.proc.stdin.write(b"Content-Length: %d\r\n\r\n%s" % (len(body), body))
        self.proc.stdin.flush()

    def notify(self, method: str, params: dict) -> None:
        self._send({"method": method, "params": params})

    def _next(self, wanted, timeout: float) -> dict:
        """The first message wanted() accepts, among those kept and to come."""
        for i, message in enumerate(self.kept):
            if wanted(message):
                return self.kept.pop(i)
        deadline = time.monotonic() + timeout
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise TimeoutError(f"nothing wanted arrived; kept: {self.kept}")
            try:
                message = self.inbox.get(timeout=remaining)
            except queue.Empty:
                continue
            if wanted(message):
                return message
            self.kept.append(message)

    def request(self, method: str, params: dict, timeout: float = 30):
        self.ids += 1
        ident = self.ids
        self._send({"id": ident, "method": method, "params": params})
        reply = self._next(
            lambda m: m.get("id") == ident and "method" not in m, timeout
        )
        if "error" in reply:
            raise RuntimeError(reply["error"])
        return reply["result"]

    def notification(self, method: str, timeout: float = 30) -> dict:
        return self._next(lambda m: m.get("method") == method, timeout)["params"]

    def no_notification(self, method: str, wait: float = 0.4) -> None:
        try:
            got = self.notification(method, wait)
        except TimeoutError:
            return
        raise AssertionError(f"unexpected {method}: {got}")

    # --- what an editor does

    def open(self, text: str, uri: str = URI) -> None:
        self.version = 1
        self.text = text
        self.notify(
            "textDocument/didOpen",
            {
                "textDocument": {
                    "uri": uri,
                    "languageId": "extempore",
                    "version": 1,
                    "text": text,
                }
            },
        )

    def change(self, text: str, uri: str = URI) -> None:
        self.version += 1
        self.text = text
        self.notify(
            "textDocument/didChange",
            {
                "textDocument": {"uri": uri, "version": self.version},
                "contentChanges": [{"text": text}],
            },
        )

    def apply_edit(self, uri: str = URI, timeout: float = 30) -> None:
        """Answers the server's next workspace/applyEdit as an editor does: the
        edit is made if it is against the buffer as it is now."""
        asked = self._next(lambda m: m.get("method") == "workspace/applyEdit", timeout)
        (change,) = asked["params"]["edit"]["documentChanges"]
        if change["textDocument"] != {"uri": uri, "version": self.version}:
            result = {"applied": False, "failureReason": "the document has changed"}
        else:
            self.change(apply_edits(self.text, change["edits"]), uri)
            result = {"applied": True}
        self._send({"id": asked["id"], "result": result})

    def save(self, uri: str = URI) -> None:
        self.notify("textDocument/didSave", {"textDocument": {"uri": uri}})

    def diagnostics(self, timeout: float = 30) -> list[dict]:
        return self.notification("textDocument/publishDiagnostics", timeout)[
            "diagnostics"
        ]

    def eval_at(
        self,
        line: int,
        character: int = 0,
        end: tuple[int, int] | None = None,
        uri: str = URI,
    ):
        stop = end or (line, character)
        return self.request(
            "workspace/executeCommand",
            {
                "command": "extempore.eval",
                "arguments": [
                    {
                        "uri": uri,
                        "range": {
                            "start": {"line": line, "character": character},
                            "end": {"line": stop[0], "character": stop[1]},
                        },
                    }
                ],
            },
        )

    def message(self, timeout: float = 60) -> tuple[int, str]:
        shown = self.notification("window/showMessage", timeout)
        return shown["type"], shown["message"]

    def stop(self) -> None:
        try:
            self.request("shutdown", {}, timeout=10)
            self.notify("exit", {})
            self.proc.wait(timeout=10)
        finally:
            if self.proc.poll() is None:
                self.proc.kill()
                self.proc.wait()
            for stream in (self.proc.stdin, self.proc.stdout, self.proc.stderr):
                if stream:
                    stream.close()


ERROR, WARNING, INFO = 1, 2, 3
EMPTY_RANGE = {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}}

SONG = """\
;; a song
(define tempo 120)

(define (play beat)
  (println "beat" beat)
  (* beat 2))

(bind-func osc:[double,double]*
  (lambda (freq)
    (* 0.1 (sin freq))))
"""


def apply_edits(text: str, edits: list[dict]) -> str:
    """Text with LSP edits applied (ASCII text: a character is a byte)."""
    starts = [0] + [i + 1 for i, c in enumerate(text) if c == "\n"]

    def offset(at: dict) -> int:
        return starts[at["line"]] + at["character"]

    for edit in sorted(edits, key=lambda e: offset(e["range"]["start"]), reverse=True):
        begin, end = offset(edit["range"]["start"]), offset(edit["range"]["end"])
        text = text[:begin] + edit["newText"] + text[end:]
    return text


class WithoutExtempore(unittest.TestCase):
    """What a parser can say, and what it says when nothing is running."""

    def setUp(self) -> None:
        self.editor = Editor("--port", "1")
        self.addCleanup(self.editor.stop)

    def test_capabilities(self) -> None:
        caps = self.editor.capabilities
        self.assertEqual(caps["positionEncoding"], "utf-16")
        self.assertEqual(
            set(caps["executeCommandProvider"]["commands"]),
            {"extempore.eval", "extempore.evalBuffer", "extempore.interrupt"},
        )
        self.assertTrue(caps["documentSymbolProvider"])
        self.assertTrue(caps["codeActionProvider"])
        self.assertTrue(caps["hoverProvider"])
        self.assertTrue(caps["documentFormattingProvider"])
        self.assertTrue(caps["documentRangeFormattingProvider"])
        self.assertIn("completionProvider", caps)
        utf8 = Editor(utf8=True)
        self.addCleanup(utf8.stop)
        self.assertEqual(utf8.capabilities["positionEncoding"], "utf-8")

    def test_reader_problems_when_a_file_is_opened(self) -> None:
        self.editor.open("(define x 1))\n(define (f y)\n  (+ y 1\n")
        found = self.editor.diagnostics()
        self.assertEqual(len(found), 2)
        self.assertEqual(found[0]["range"]["start"], {"line": 0, "character": 12})
        self.assertIn("nothing to close", found[0]["message"])
        self.assertEqual(found[1]["range"]["start"], {"line": 1, "character": 0})
        self.assertIn("never ends", found[1]["message"])
        # they follow the edits which fix them
        self.editor.change("(define x 1)\n(define (f y)\n  (+ y 1\n")
        self.assertEqual(len(self.editor.diagnostics()), 1)
        self.editor.change("(define x 1)\n(define (f y)\n  (+ y 1))\n")
        self.assertEqual(self.editor.diagnostics(), [])

    def test_a_form_being_typed_is_not_a_problem_until_saved(self) -> None:
        self.editor.open("(define x 1)\n")
        self.assertEqual(self.editor.diagnostics(), [])
        self.editor.change("(define x 1)\n(define (f y)\n  (+ y")
        self.assertEqual(self.editor.diagnostics(), [])
        self.editor.save()
        self.assertEqual(len(self.editor.diagnostics()), 1)

    def test_outline_and_folding(self) -> None:
        self.editor.open(SONG)
        symbols = self.editor.request(
            "textDocument/documentSymbol", {"textDocument": {"uri": URI}}
        )
        self.assertEqual(
            [(s["name"], s["detail"], s["kind"]) for s in symbols],
            [("tempo", "define", 13), ("play", "define", 12), ("osc", "bind-func", 12)],
        )
        self.assertEqual(
            symbols[2]["selectionRange"],
            {
                "start": {"line": 7, "character": 11},
                "end": {"line": 7, "character": 14},
            },
        )
        folds = self.editor.request(
            "textDocument/foldingRange", {"textDocument": {"uri": URI}}
        )
        self.assertEqual(
            folds, [{"startLine": 3, "endLine": 5}, {"startLine": 7, "endLine": 9}]
        )

    def test_formatting(self) -> None:
        messy = "(define (f x)\n        (+ x 1))\n(define (g y)\n(* y 2))   \n"

        def edits(method: str, **params) -> list[dict]:
            return self.editor.request(
                method,
                {
                    "textDocument": {"uri": URI},
                    "options": {"tabSize": 2, "insertSpaces": True},
                    **params,
                },
            )

        self.editor.open(messy)
        # only the lines which change
        whole = edits("textDocument/formatting")
        self.assertEqual([edit["range"]["start"]["line"] for edit in whole], [1, 3])
        formatted = apply_edits(messy, whole)
        self.assertEqual(
            formatted, "(define (f x)\n  (+ x 1))\n(define (g y)\n  (* y 2))\n"
        )
        # and what follows the last line
        self.editor.change("(f\n   x)\n\n\n")
        self.assertEqual(
            apply_edits("(f\n   x)\n\n\n", edits("textDocument/formatting")),
            "(f\n x)\n",
        )
        self.editor.change("(f)")
        self.assertEqual(apply_edits("(f)", edits("textDocument/formatting")), "(f)\n")
        self.editor.change(messy)
        # a range reformats only its own lines
        some = edits(
            "textDocument/rangeFormatting",
            range={
                "start": {"line": 3, "character": 0},
                "end": {"line": 3, "character": 2},
            },
        )
        self.assertEqual(
            some,
            [
                {
                    "range": {
                        "start": {"line": 3, "character": 0},
                        "end": {"line": 3, "character": 11},
                    },
                    "newText": "  (* y 2))",
                }
            ],
        )
        # a formatted document, or one which doesn't read, has nothing to change
        self.editor.change(formatted)
        self.assertEqual(edits("textDocument/formatting"), [])
        self.editor.change("(define (f x)\n")
        self.assertEqual(edits("textDocument/formatting"), [])

    def test_code_actions(self) -> None:
        self.editor.open(SONG)

        def actions(start: tuple[int, int], end: tuple[int, int]) -> list[dict]:
            return self.editor.request(
                "textDocument/codeAction",
                {
                    "textDocument": {"uri": URI},
                    "context": {"diagnostics": []},
                    "range": {
                        "start": {"line": start[0], "character": start[1]},
                        "end": {"line": end[0], "character": end[1]},
                    },
                },
            )

        at_cursor = actions((4, 3), (4, 3))
        self.assertEqual(
            [a["title"] for a in at_cursor],
            ["Evaluate top-level form", "Evaluate buffer"],
        )
        self.assertEqual(at_cursor[0]["command"]["command"], "extempore.eval")
        self.assertEqual(at_cursor[0]["command"]["arguments"][0]["uri"], URI)
        self.assertEqual(actions((4, 2), (4, 23))[0]["title"], "Evaluate selection")
        # one character is a cursor too, in an editor whose cursor is a selection
        self.assertEqual(actions((4, 2), (4, 3))[0]["title"], "Evaluate top-level form")

    def test_eval_says_there_is_nothing_to_talk_to(self) -> None:
        self.editor.open(SONG)
        self.editor.diagnostics()
        self.editor.eval_at(1, 3)
        kind, text = self.editor.message()
        self.assertEqual(kind, ERROR)
        self.assertIn("no nREPL server at 127.0.0.1:1", text)

    def test_completion_and_hover_have_nothing_to_say(self) -> None:
        self.editor.open("(bind-fu\n")
        where = {"textDocument": {"uri": URI}, "position": {"line": 0, "character": 8}}
        self.assertEqual(self.editor.request("textDocument/completion", where), [])
        self.assertIsNone(self.editor.request("textDocument/hover", where))
        self.editor.no_notification("window/showMessage")  # and no complaint about it

    def test_unknown_requests_get_an_error(self) -> None:
        with self.assertRaises(RuntimeError):
            self.editor.request("textDocument/rename", {"textDocument": {"uri": URI}})


class WithExtempore(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()

    def setUp(self) -> None:
        self.editor = Editor(options={"port": self.xtm.port})
        self.addCleanup(self.editor.stop)

    def open(self, text: str) -> None:
        self.editor.open(text)
        self.assertEqual(self.editor.diagnostics(), [])

    def test_eval_the_form_at_the_cursor(self) -> None:
        self.open(SONG)
        self.editor.eval_at(1, 4)
        self.assertEqual(self.editor.message(), (INFO, "=> 120"))
        self.editor.eval_at(4, 9)  # inside play
        self.assertEqual(self.editor.message(), (INFO, "=> play"))
        self.assertEqual(self.editor.diagnostics(), [])

    def test_a_warning_is_shown_with_the_value(self) -> None:
        self.open("""(begin (log:emit 'warning #f "take care") 42)\n""")
        self.editor.eval_at(0, 0)
        self.assertEqual(self.editor.message(), (WARNING, "warning: take care  => 42"))
        self.assertEqual(self.editor.diagnostics(), [])

    def test_an_eval_which_logs_an_error_failed(self) -> None:
        self.open("""(begin (log:error "no such track") 42)\n""")
        self.editor.eval_at(0, 0)
        self.assertEqual(self.editor.message(), (ERROR, "no such track"))

    def test_evals_go_under_the_editors_name(self) -> None:
        # which telemetry passes on, for a display to tell who sent what
        listener = Listener()
        self.addCleanup(listener.close)

        def telemetry(code: str) -> None:
            with self.xtm.client() as c:
                c.request(op="eval", code=code)

        telemetry(f"(sys:telemetry-start {listener.port})")
        self.addCleanup(telemetry, "(sys:telemetry-stop)")
        named = Editor(options={"port": self.xtm.port}, name="an-editor")
        self.addCleanup(named.stop)
        for editor, code, name in [
            (named, "(+ 50 1)", "an-editor"),
            (self.editor, "(+ 50 2)", "lsp"),
        ]:
            editor.open(code + "\n")
            editor.diagnostics()
            editor.eval_at(0, 0)
            start = listener.wait_for(
                "/extempore/eval/start", lambda a, code=code: a[2] == code
            )
            self.assertEqual(start[3], name)

    def test_output_goes_to_the_log_and_its_first_line_to_the_status(self) -> None:
        self.open('(begin (println "one") (println "two") (+ 40 2))\n')
        self.editor.eval_at(0, 0)
        self.assertEqual(self.editor.message(), (INFO, '"one"  => 42'))
        self.assertEqual(
            self.editor.notification("window/logMessage")["message"], '"one"\n"two"\n'
        )

    def test_the_buffer_is_evaluated_as_it_stands_unsaved(self) -> None:
        self.open("(+ 1 2)\n")
        self.editor.change("(+ 1 2)\n(* 6 7)\n")
        self.editor.diagnostics()
        self.editor.eval_at(1, 2)
        self.assertEqual(self.editor.message(), (INFO, "=> 42"))

    def test_a_selection(self) -> None:
        self.open("(list (+ 1 2) (* 6 7))\n")
        self.editor.eval_at(0, 14, end=(0, 21))
        self.assertEqual(self.editor.message(), (INFO, "=> 42"))
        # a selection of one character is a cursor: the form it is in
        self.editor.eval_at(0, 14, end=(0, 15))
        self.assertEqual(self.editor.message(), (INFO, "=> (3 42)"))

    def test_positions_are_in_utf16_units(self) -> None:
        # The astral character is one character, two UTF-16 units and four
        # bytes. In UTF-16 units the second form opens at 21; counted in
        # characters 20 would be its parenthesis, and in bytes 21 would still
        # be inside the first form.
        self.open('(string-length "😀") (+ 1 2)\n')
        self.editor.eval_at(0, 21)
        self.assertEqual(self.editor.message(), (INFO, "=> 3"))
        self.editor.eval_at(0, 20)
        self.assertEqual(self.editor.message(), (INFO, "=> 4"))

    def test_an_error_marks_its_form_until_it_is_fixed(self) -> None:
        text = "(define ok 1)\n\n(define (broken)\n  (car 5))\n(broken)\n"
        self.open(text)
        self.editor.eval_at(3, 3)
        self.assertEqual(self.editor.message(), (INFO, "=> broken"))
        self.editor.diagnostics()
        self.editor.eval_at(4, 1)
        kind, shown = self.editor.message()
        self.assertEqual(kind, ERROR)
        self.assertIn("car argument, 5, is an integer", shown)
        (found,) = self.editor.diagnostics()
        self.assertEqual(
            found["range"],
            {"start": {"line": 4, "character": 0}, "end": {"line": 4, "character": 8}},
        )
        self.assertIn("car argument, 5, is an integer", found["message"])
        self.assertEqual(found["source"], "extempore")

        # a line added above: the mark moves with the form
        self.editor.change(";; a comment\n" + text)
        (moved,) = self.editor.diagnostics()
        self.assertEqual(moved["range"]["start"], {"line": 5, "character": 0})

        # the cause is fixed and the form evaluated again: the mark goes
        fixed = (";; a comment\n" + text).replace("(car 5)", "(car '(5))")
        self.editor.change(fixed)
        self.assertEqual(
            len(self.editor.diagnostics()), 1
        )  # (broken) itself is unchanged
        self.editor.eval_at(4, 3)
        self.editor.message()
        self.editor.diagnostics()
        self.editor.eval_at(5, 1)
        self.assertEqual(self.editor.message(), (INFO, "=> 5"))
        self.assertEqual(self.editor.diagnostics(), [])

    def test_editing_a_marked_form_clears_its_mark(self) -> None:
        self.open("(car 5)\n")
        self.editor.eval_at(0, 0)
        self.editor.message()
        self.assertEqual(len(self.editor.diagnostics()), 1)
        self.editor.change("(car '(5 6))\n")
        self.assertEqual(self.editor.diagnostics(), [])

    def test_reformatting_a_marked_form_keeps_its_mark(self) -> None:
        self.open("(car\n        5)\n")
        self.editor.eval_at(0, 0)
        self.editor.message()
        self.assertEqual(len(self.editor.diagnostics()), 1)
        self.editor.change("(car\n  5)\n")
        self.assertEqual(len(self.editor.diagnostics()), 1)

    def test_an_xtlang_error_is_reported_the_same_way(self) -> None:
        self.open('(bind-func lsp_bad (lambda (x:i64) (+ x "s")))\n')
        self.editor.eval_at(0, 5)
        kind, _ = self.editor.message(timeout=120)
        self.assertEqual(kind, ERROR)
        (found,) = self.editor.diagnostics()
        self.assertEqual(found["range"]["start"], {"line": 0, "character": 0})
        self.assertIn("couldn't resolve the type of lsp_bad", found["message"])

    def test_eval_buffer(self) -> None:
        self.open('(define lsp-a 20)\n(println "loading")\n(+ lsp-a 22)\n')
        self.editor.request(
            "workspace/executeCommand",
            {"command": "extempore.evalBuffer", "arguments": [{"uri": URI}]},
        )
        self.assertEqual(self.editor.message(), (INFO, '"loading"  => 42'))
        self.assertEqual(self.editor.diagnostics(), [])
        # a form which fails is marked, wherever the cursor was
        self.editor.change("(define lsp-a 20)\n\n(car lsp-a)\n(+ 1 2)\n")
        self.editor.diagnostics()
        self.editor.request(
            "workspace/executeCommand",
            {"command": "extempore.evalBuffer", "arguments": [{"uri": URI}]},
        )
        self.assertEqual(self.editor.message()[0], ERROR)
        (found,) = self.editor.diagnostics()
        self.assertEqual(found["range"]["start"], {"line": 2, "character": 0})

    def test_interrupt(self) -> None:
        self.open("(let loop ((i 0)) (set! i (+ i 1)) (loop i))\n")
        self.editor.eval_at(0, 0)
        time.sleep(0.5)
        self.editor.request(
            "workspace/executeCommand",
            {"command": "extempore.interrupt", "arguments": []},
        )
        self.assertEqual(self.editor.message(), (WARNING, "interrupted"))
        # and with nothing running it says so
        self.editor.request(
            "workspace/executeCommand",
            {"command": "extempore.interrupt", "arguments": []},
        )
        self.assertEqual(self.editor.message(), (INFO, "nothing is being evaluated"))

    def test_completion(self) -> None:
        self.open("(define lsp-complete-one 1)\n(define (lsp-complete-two x) x)\n")
        self.editor.request(
            "workspace/executeCommand",
            {"command": "extempore.evalBuffer", "arguments": [{"uri": URI}]},
        )
        self.editor.message()
        self.editor.change("(define lsp-complete-one 1)\n(+ 1 lsp-compl\n")
        items = self.editor.request(
            "textDocument/completion",
            {"textDocument": {"uri": URI}, "position": {"line": 1, "character": 14}},
        )
        self.assertEqual(
            [(i["label"], i["kind"]) for i in items],
            [("lsp-complete-one", 6), ("lsp-complete-two", 3)],
        )
        # the edit replaces the whole of what was typed, hyphens and all
        self.assertEqual(
            items[0]["textEdit"],
            {
                "newText": "lsp-complete-one",
                "range": {
                    "start": {"line": 1, "character": 5},
                    "end": {"line": 1, "character": 14},
                },
            },
        )
        # xtlang's own names complete too
        self.editor.change("(bind-fu\n")
        items = self.editor.request(
            "textDocument/completion",
            {"textDocument": {"uri": URI}, "position": {"line": 0, "character": 8}},
        )
        self.assertIn(("bind-func", 14), [(i["label"], i["kind"]) for i in items])

    def test_hover(self) -> None:
        self.open(
            '(bind-func lsp_hover_fn "halves its argument"\n'
            "  (lambda (x:double) (/ x 2.0)))\n(lsp_hover_fn 3.0)\n"
            "(bind-func lsp_hover_typed:[i64,i64]* (lambda (n) (+ n 1)))\n"
        )
        self.editor.request(
            "workspace/executeCommand",
            {"command": "extempore.evalBuffer", "arguments": [{"uri": URI}]},
        )
        self.assertEqual(self.editor.message(timeout=120)[0], INFO)

        def hover(line: int, character: int):
            return self.editor.request(
                "textDocument/hover",
                {
                    "textDocument": {"uri": URI},
                    "position": {"line": line, "character": character},
                },
            )

        shown = hover(2, 5)
        self.assertEqual(
            shown["range"],
            {"start": {"line": 2, "character": 1}, "end": {"line": 2, "character": 13}},
        )
        self.assertEqual(shown["contents"]["kind"], "markdown")
        text = shown["contents"]["value"]
        self.assertIn("(lsp_hover_fn x)  ; [double,double]*", text)
        self.assertIn("halves its argument", text)
        # a name with its type annotation is looked up by the name
        self.assertIn(
            "(lsp_hover_typed n)  ; [i64,i64]*", hover(3, 15)["contents"]["value"]
        )
        # a name with a colon of its own is looked up whole
        self.editor.change('(sys:load "x")\n')
        self.assertIn("sys:load", hover(0, 4)["contents"]["value"])
        self.assertIsNone(hover(0, 12))  # a string is nothing

    def test_a_named_process(self) -> None:
        editor = Editor(options={"port": self.xtm.port, "process": "utility"})
        self.addCleanup(editor.stop)
        editor.open("(ipc:get-process-name)\n")
        editor.eval_at(0, 0)
        self.assertEqual(editor.message(), (INFO, '=> "utility"'))


class EvalResults(unittest.TestCase):
    """With evalResults "response", an eval's request is answered when it
    finishes, with its result, and nothing is said with showMessage."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()

    def setUp(self) -> None:
        self.editor = Editor(options={"port": self.xtm.port, "evalResults": "response"})
        self.addCleanup(self.editor.stop)

    def test_a_value_and_the_range_of_its_form(self) -> None:
        self.editor.open(SONG)
        self.editor.diagnostics()
        result = self.editor.eval_at(4, 9)  # inside play
        self.assertEqual(result["values"], ["play"])
        self.assertEqual(
            result["range"],
            {"start": {"line": 3, "character": 0}, "end": {"line": 5, "character": 13}},
        )
        self.assertNotIn("error", result)
        self.editor.no_notification("window/showMessage")

    def test_output_and_a_selection(self) -> None:
        self.editor.open('(list (begin (println "hi") 1) (* 6 7))\n')
        self.editor.diagnostics()
        result = self.editor.eval_at(0, 6, end=(0, 30))
        self.assertEqual((result["out"], result["values"]), ('"hi"\n', ["1"]))
        self.assertEqual(result["range"]["start"], {"line": 0, "character": 6})
        self.editor.no_notification("window/logMessage")

    def test_a_warning_is_answered_beside_the_value(self) -> None:
        self.editor.open("""(begin (log:emit 'warning #f "take care") 42)\n""")
        self.editor.diagnostics()
        result = self.editor.eval_at(0, 0)
        self.assertEqual(
            (result["values"], result["warnings"]), (["42"], "warning: take care")
        )
        self.assertNotIn("error", result)

    def test_an_error_is_answered_and_still_marked(self) -> None:
        self.editor.open("(define ok 1)\n(car 5)\n")
        self.editor.diagnostics()
        result = self.editor.eval_at(1, 0)
        self.assertEqual(result["values"], [])
        self.assertEqual(result["error"]["line"], 2)
        self.assertIn("car argument, 5, is an integer", result["error"]["message"])
        self.assertTrue(result["error"]["kind"])
        (found,) = self.editor.diagnostics()
        self.assertEqual(found["range"]["start"], {"line": 1, "character": 0})
        self.editor.no_notification("window/showMessage")

    def test_eval_buffer_gives_the_range_of_the_form_which_failed(self) -> None:
        self.editor.open("(define lsp-b 20)\n\n(car lsp-b)\n(+ 1 2)\n")
        self.editor.diagnostics()
        result = self.editor.request(
            "workspace/executeCommand",
            {"command": "extempore.evalBuffer", "arguments": [{"uri": URI}]},
        )
        self.assertIn("error", result)
        self.assertEqual(
            result["range"],
            {"start": {"line": 2, "character": 0}, "end": {"line": 2, "character": 11}},
        )

    def test_an_interrupted_eval(self) -> None:
        self.editor.open("(let loop ((i 0)) (set! i (+ i 1)) (loop i))\n")
        # sent without waiting for its answer, which comes once it stops
        self.editor.ids += 1
        ident = self.editor.ids
        self.editor._send(
            {
                "id": ident,
                "method": "workspace/executeCommand",
                "params": {
                    "command": "extempore.eval",
                    "arguments": [{"uri": URI, "range": EMPTY_RANGE}],
                },
            }
        )
        time.sleep(0.5)
        self.assertIsNone(
            self.editor.request(
                "workspace/executeCommand",
                {"command": "extempore.interrupt", "arguments": []},
            )
        )
        result = self.editor._next(lambda m: m.get("id") == ident, 30)["result"]
        self.assertTrue(result["interrupted"])
        self.assertNotIn("error", result)


SET = """\
;; a set
(define tempo 120)

(define (double x)
  (* x 2))
"""


class Buffers(unittest.TestCase):
    """extempore buffer: another client of the extempore reads and edits what
    an editor has open, through the editor's language server."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()

    def setUp(self) -> None:
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.path = Path(folder.name) / "set.xtm"
        self.path.write_text("(define on-disk 1)\n")
        self.uri = self.path.as_uri()
        self.editor = self.editing(self.path, "an-editor", edits=True)

    def editing(self, path: Path, name: str, edits: bool) -> Editor:
        """An editor with SET open as path, which the extempore knows of."""
        editor = Editor(options={"port": self.xtm.port}, name=name, edits=edits)
        self.addCleanup(editor.stop)
        before = self.editors().count(name)
        editor.open(SET, path.as_uri())
        deadline = time.monotonic() + 30
        while self.editors().count(name) == before:
            self.assertLess(time.monotonic(), deadline, "the editor never registered")
            time.sleep(0.02)
        return editor

    def editors(self) -> list[str]:
        with self.xtm.client() as c:
            (described,) = c.request(op="describe")
        return described["aux"]["extempore/editors"]

    def run_client(self, *args: str, edits: bool = False) -> tuple[int, str, str]:
        """An extempore command's status, stdout and stderr; with edits, the
        editor answers the edit it asks for."""
        environment = {k: v for k, v in os.environ.items() if k != "EXTEMPORE_CLIENT"}
        client = subprocess.Popen(
            [str(BIN), *args, "--port", str(self.xtm.port)],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            env=environment,
        )
        try:
            if edits:
                self.editor.apply_edit(self.uri)
            out, err = client.communicate(timeout=60)
        finally:
            client.kill()
        return client.returncode, out, err

    def buffer(self, *args: str, edits: bool = False) -> tuple[int, str, str]:
        return self.run_client("buffer", str(self.path), *args, edits=edits)

    def value(self, code: str) -> str:
        with self.xtm.client() as c:
            (value,) = [
                r["value"] for r in c.request(op="eval", code=code) if "value" in r
            ]
        return value

    def test_it_prints_the_buffer_and_not_the_file(self) -> None:
        self.assertEqual(self.buffer(), (0, SET, ""))
        self.editor.change(SET + "(unsaved)\n", self.uri)
        self.assertEqual(self.buffer(), (0, SET + "(unsaved)\n", ""))

    def test_an_edit_is_made_in_the_editor(self) -> None:
        done = self.buffer(
            "--old", "(define tempo 120)", "--new", "(define tempo 140)", edits=True
        )
        self.assertEqual(done, (0, f"edited {self.path}:2\n", ""))
        self.assertEqual(self.editor.text, SET.replace("120", "140"))
        self.assertEqual(self.buffer(), (0, SET.replace("120", "140"), ""))
        # and nothing was evaluated, or written
        self.assertEqual(self.path.read_text(), "(define on-disk 1)\n")

    def test_text_is_appended_after_a_blank_line(self) -> None:
        done = self.buffer("--append", "(define added\n  1)", edits=True)
        self.assertEqual(done, (0, f"edited {self.path}:7-8\n", ""))
        self.assertEqual(self.editor.text, SET + "\n(define added\n  1)\n")

    def test_send_evaluates_the_form_which_was_edited(self) -> None:
        done = self.buffer("--old", "(* x 2)", "--new", "(* x 3)", "--send", edits=True)
        self.assertEqual(done, (0, f"edited {self.path}:5\ndouble\n", ""))
        self.assertEqual(self.value("(double 2)"), "6")

    def test_send_evaluates_each_form_added_and_says_which_failed(self) -> None:
        done = self.buffer(
            "--append",
            "(define one 1)\n(car one)\n(define never 2)",
            "--send",
            edits=True,
        )
        self.assertEqual(done[:2], (1, f"edited {self.path}:7-9\n1\n"))
        self.assertIn("car argument, 1, is an integer", done[2])
        self.assertIn("set.xtm:8", done[2])

    def test_text_which_is_deleted_leaves_its_form_to_evaluate(self) -> None:
        done = self.buffer("--old", "\n  (* x 2)", "--new", " x", "--send", edits=True)
        self.assertEqual(done, (0, f"edited {self.path}:4\ndouble\n", ""))
        self.assertEqual(self.value("(double 2)"), "2")

    def test_a_buffer_which_has_changed_since_isnt_edited(self) -> None:
        self.editor.version += 1  # a change the language server hasn't heard of yet
        status, out, err = self.buffer("--old", "120", "--new", "140", edits=True)
        self.assertEqual((status, out), (1, ""))
        self.assertEqual(
            err,
            "extempore: the editor didn't make the edit: the document has changed\n",
        )
        self.assertEqual(self.editor.text, SET)

    def test_the_text_to_replace_is_there_once(self) -> None:
        status, out, err = self.buffer("--old", "(define tempo 121)", "--new", "")
        self.assertEqual((status, out), (1, ""))
        self.assertIn("has no such text to replace", err)
        status, out, err = self.buffer("--old", "(define", "--new", "(definitely")
        self.assertEqual((status, out), (1, ""))
        self.assertIn("more than once: give more of it", err)

    def test_a_file_no_editor_has_open(self) -> None:
        other = self.path.with_name("other.xtm")
        status, out, err = self.run_client("buffer", str(other))
        self.assertEqual((status, out), (2, ""))
        self.assertIn("no editor has", err)
        self.assertIn("other.xtm open", err)

    def test_an_editor_which_takes_no_edits_says_so(self) -> None:
        other = self.path.with_name("other.xtm")
        self.editing(other, "plain", edits=False)
        self.assertEqual(self.run_client("buffer", str(other)), (0, SET, ""))
        status, _out, err = self.run_client("buffer", str(other), "--append", "(a)")
        self.assertEqual(status, 1)
        self.assertIn("the editor (plain) takes no edits", err)

    def test_send_evaluates_a_form_of_the_buffer(self) -> None:
        sent = self.run_client(
            "send", "--file", str(self.path), "--buffer", "--line", "2"
        )
        self.assertEqual(sent, (0, "120\n", ""))

    def test_status_lists_the_editors(self) -> None:
        status, out, _err = self.run_client("status")
        self.assertEqual(status, 0)
        self.assertRegex(out, r"\neditors:.* an-editor\b")


class Reconnect(unittest.TestCase):
    def test_it_finds_extempore_again_after_a_restart(self) -> None:
        port = next(p for p in range(47000, 47999) if _free(p))
        xtm = Extempore(nrepl_port=port)
        editor = Editor(options={"port": port})
        self.addCleanup(editor.stop)
        try:
            editor.open("(+ 1 2)\n")
            editor.eval_at(0, 0)
            self.assertEqual(editor.message(), (INFO, "=> 3"))
        finally:
            xtm.stop()
        editor.eval_at(0, 0)
        self.assertEqual(editor.message()[0], ERROR)
        xtm = Extempore(nrepl_port=port)
        try:
            editor.eval_at(0, 0)
            self.assertEqual(editor.message(), (INFO, "=> 3"))
        finally:
            xtm.stop()


if __name__ == "__main__":
    unittest.main()
