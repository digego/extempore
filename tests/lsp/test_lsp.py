"""extempore lsp, spoken to as an editor speaks to it: JSON-RPC on its stdin
and stdout, with and without an extempore for it to evaluate in."""

from __future__ import annotations

import json
import os
import queue
import re
import shlex
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path
from urllib.parse import urlparse
from urllib.request import url2pathname

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "nrepl"))
from harness import BIN, REPO, Extempore, is_free  # noqa: E402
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
        shows: bool = False,
        hints: bool = False,
        running: bool = False,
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
        if shows:
            capabilities["window"] = {"showDocument": {"support": True}}
        if hints:
            capabilities.setdefault("workspace", {})["inlayHint"] = {
                "refreshSupport": True
            }
        if running:
            capabilities.setdefault("workspace", {})["semanticTokens"] = {
                "refreshSupport": True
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

    def apply_edit(self, uri: str = URI, timeout: float = 30) -> list[dict]:
        """Answers the server's next workspace/applyEdit as an editor does: the
        edit is made if it is against the buffer as it is now. Returns what was
        asked for."""
        asked = self._next(lambda m: m.get("method") == "workspace/applyEdit", timeout)
        (change,) = asked["params"]["edit"]["documentChanges"]
        if change["textDocument"] != {"uri": uri, "version": self.version}:
            result = {"applied": False, "failureReason": "the document has changed"}
        else:
            self.change(apply_edits(self.text, change["edits"]), uri)
            result = {"applied": True}
        self._send({"id": asked["id"], "result": result})
        return change["edits"]

    def at_cursor(self, method: str, text: str, uri: str = URI, timeout: float = 30):
        """Changes the buffer to text, less the | in it, and makes the request
        with the cursor where the | was."""
        before, _, after = text.partition("|")
        self.change(before + after, uri)
        line = before.count("\n")
        position = {"line": line, "character": len(before) - (before.rfind("\n") + 1)}
        return self.request(
            method, {"textDocument": {"uri": uri}, "position": position}, timeout
        )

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

    def marks(self, uri: str = URI) -> list[tuple[int, int, str]]:
        """The hints in the whole buffer: line, character and label."""
        end = {"line": self.text.count("\n") + 1, "character": 0}
        hints = self.request(
            "textDocument/inlayHint",
            {
                "textDocument": {"uri": uri},
                "range": {"start": {"line": 0, "character": 0}, "end": end},
            },
        )
        return [
            (h["position"]["line"], h["position"]["character"], h["label"])
            for h in hints
        ]

    def refreshed(self, timeout: float = 30) -> None:
        """Waits for the server to ask for its hints to be asked for again."""
        asked = self._next(
            lambda m: m.get("method") == "workspace/inlayHint/refresh", timeout
        )
        self._send({"id": asked["id"], "result": None})

    def running(self, uri: str = URI) -> list[tuple[int, int, str, str]]:
        """What is shown as running: line, character, text and how."""
        answer = self.request(
            "textDocument/semanticTokens/full", {"textDocument": {"uri": uri}}
        )
        legend = self.capabilities["semanticTokensProvider"]["legend"]
        shown = []
        line = character = 0
        data = answer["data"]
        for i in range(0, len(data), 5):
            down, along, length, kind, modifiers = data[i : i + 5]
            line, character = line + down, along if down else character + along
            how = [legend["tokenTypes"][kind]] + [
                name
                for bit, name in enumerate(legend["tokenModifiers"])
                if modifiers >> bit & 1
            ]
            text = self.text.split("\n")[line][character : character + length]
            shown.append((line, character, text, ".".join(how)))
        return shown

    def watch(self, seconds: float, late: float = 0.0) -> list[tuple[float, list]]:
        """What is shown as running each time the server says it has changed,
        for so many seconds, asking that late each time."""
        began = time.monotonic()
        seen = []
        while (left := began + seconds - time.monotonic()) > 0:
            try:
                asked = self._next(
                    lambda m: m.get("method") == "workspace/semanticTokens/refresh",
                    left,
                )
            except TimeoutError:
                break
            self._send({"id": asked["id"], "result": None})
            time.sleep(late)
            seen.append((time.monotonic() - began, self.running()))
        return seen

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
        self.assertEqual(
            caps["completionProvider"],
            {"triggerCharacters": ["'"], "resolveProvider": True},
        )
        self.assertEqual(
            caps["signatureHelpProvider"], {"triggerCharacters": ["(", " "]}
        )
        self.assertTrue(caps["definitionProvider"])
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
        self.assertEqual(
            self.editor.request("textDocument/completion", where),
            {"isIncomplete": False, "items": []},
        )
        self.assertIsNone(self.editor.request("textDocument/hover", where))
        self.assertIsNone(self.editor.request("textDocument/signatureHelp", where))
        self.assertIsNone(self.editor.request("textDocument/definition", where))
        self.editor.no_notification("window/showMessage")  # and no complaint about it

    def test_the_buffers_own_names_complete(self) -> None:
        self.editor.open("")
        found = self.editor.at_cursor(
            "textDocument/completion",
            "(define tempo-now 120)\n"
            "(bind-func tempo_scale (lambda (x:double) x))\n"
            "(define (play tempo-arg)\n"
            "  (let ((tempo-here 1) (other 2))\n"
            "    (+ tem|)))\n",
        )
        self.assertFalse(found["isIncomplete"])
        # what is bound around the cursor, innermost first, then the definitions
        self.assertEqual(
            [(i["label"], i["kind"], i["detail"]) for i in found["items"]],
            [
                ("tempo-here", 6, "local"),
                ("tempo-arg", 6, "local"),
                ("tempo-now", 6, "define"),
                ("tempo_scale", 3, "bind-func"),
            ],
        )
        # they come in that order, whatever the editor sorts by
        self.assertEqual(
            [i["sortText"] for i in found["items"]],
            sorted(i["sortText"] for i in found["items"]),
        )
        # nothing is bound inside quoted data, and a name doesn't complete itself
        for text in ("(define tempo 1)\n(play '(tem|))\n", "(define tem|)\n"):
            self.assertEqual(
                self.editor.at_cursor("textDocument/completion", text)["items"], []
            )

    def test_definition_in_the_buffer(self) -> None:
        self.editor.open("")
        found = self.editor.at_cursor(
            "textDocument/definition",
            "(define tempo 120)\n(bind-func osc:[double,double]* (lambda (x) x))\n"
            "(+ tempo (os|c 1.0))\n",
        )
        self.assertEqual(
            found,
            {
                "uri": URI,
                "range": {
                    "start": {"line": 1, "character": 11},
                    "end": {"line": 1, "character": 14},
                },
            },
        )

    def test_a_definitions_name_is_linked_to_where_it_names_itself(self) -> None:
        self.editor.open("")
        linked = self.editor.at_cursor(
            "textDocument/linkedEditingRange",
            "(define root 36)\n"
            "(define (ba|ss beat)\n"
            "  (ctl 'bass 'gain 1)\n"
            "  (callback (*metro* beat) 'bass beat))\n",
        )
        self.assertEqual(
            linked["ranges"],
            [
                {
                    "start": {"line": line, "character": start},
                    "end": {"line": line, "character": start + 4},
                }
                for line, start in ((1, 9), (3, 28))
            ],
        )
        for word, whole in (("bass-2!", True), ("pc:bass", True), ("bass 2", False)):
            matched = re.fullmatch(linked["wordPattern"], word)
            self.assertEqual(bool(matched), whole, word)
        # a name which is said once has nothing to link to
        self.assertIsNone(
            self.editor.at_cursor(
                "textDocument/linkedEditingRange", "(define ro|ot 36)\n"
            )
        )

    def test_nothing_is_marked_as_evaluated(self) -> None:
        self.editor.open(SONG)
        self.assertEqual(self.editor.marks(), [])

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

    def test_eval_by_lines_counted_from_one(self) -> None:
        self.open("(+ 1 2)\n\n(* 6\n   7)\n")

        def eval_lines(first: int, last: int) -> tuple[int, str]:
            self.editor.request(
                "workspace/executeCommand",
                {
                    "command": "extempore.eval",
                    "arguments": [{"uri": URI, "lines": [first, last]}],
                },
            )
            return self.editor.message()

        # one line is a cursor, in its form; several are evaluated whole
        self.assertEqual(eval_lines(4, 4), (INFO, "=> 42"))
        self.assertEqual(eval_lines(1, 4), (INFO, "=> 3  => 42"))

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
        found = self.editor.request(
            "textDocument/completion",
            {"textDocument": {"uri": URI}, "position": {"line": 1, "character": 14}},
        )
        self.assertFalse(found["isIncomplete"])
        items = found["items"]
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
        items = self.editor.at_cursor("textDocument/completion", "(bind-fu|\n")["items"]
        self.assertIn(("bind-func", 14), [(i["label"], i["kind"]) for i in items])
        # more than are sent: the editor asks again as more is typed
        self.assertTrue(
            self.editor.at_cursor("textDocument/completion", "(x|\n")["isIncomplete"]
        )

    def test_a_chosen_completion_is_described(self) -> None:
        self.open(
            '(define (lsp-resolve-fn beat dur) "plays a beat" beat)\n'
            '(bind-func lsp_resolve_xt "halves it" (lambda (x:double) (/ x 2.0)))\n'
        )
        self.editor.request(
            "workspace/executeCommand",
            {"command": "extempore.evalBuffer", "arguments": [{"uri": URI}]},
        )
        self.assertEqual(self.editor.message(timeout=120)[0], INFO)

        def chosen(text: str) -> dict:
            (item,) = self.editor.at_cursor("textDocument/completion", text)["items"]
            self.assertNotIn("documentation", item)
            return self.editor.request("completionItem/resolve", item)

        item = chosen("(lsp-resolve-|\n")
        self.assertEqual(item["label"], "lsp-resolve-fn")
        self.assertEqual(item["detail"], "(lsp-resolve-fn beat dur)")
        self.assertEqual(
            item["documentation"],
            {"kind": "markdown", "value": "scheme closure\n\nplays a beat"},
        )
        item = chosen("(lsp_resolve_|\n")
        self.assertEqual(item["detail"], "(lsp_resolve_xt x)  ; [double,double]*")
        self.assertIn("halves it", item["documentation"]["value"])

    # A library says which values an argument takes (runtime/index.xtm).
    VALUES = """
        (index:publish "lsp:tracks" '((bass "acid" "a bassline synth") (drums "kit909")))
        (index:publish "lsp:params/bass" '((cutoff "default 400.0" "filter cutoff in Hz") res))
        (index:arguments 'lsp-ctl '("lsp:tracks") '("lsp:params/{0}" #f))
        (define (lsp-ctl track . params-and-values) "sets parameters of a track" track)
        (define lsp-quiet 1)"""

    def declare_values(self) -> None:
        with self.xtm.client() as c:
            c.request(op="eval", code=self.VALUES)
        self.open("")

    def test_completion_of_an_arguments_values(self) -> None:
        self.declare_values()

        def completions(text: str) -> list[tuple]:
            found = self.editor.at_cursor("textDocument/completion", text)
            return [
                (
                    i["label"],
                    i["kind"],
                    i["textEdit"]["newText"],
                    i.get("detail"),
                    i.get("documentation"),
                )
                for i in found["items"]
            ]

        # after a quote (which an editor asks at), every value, in their order
        self.assertEqual(
            completions("(lsp-ctl '|"),
            [
                ("bass", 20, "bass", "acid", "a bassline synth"),
                ("drums", 20, "drums", "kit909", None),
            ],
        )
        # the second argument's values depend on the first
        self.assertEqual(
            completions("(lsp-ctl 'bass 'c|"),
            [("cutoff", 20, "cutoff", "default 400.0", "filter cutoff in Hz")],
        )
        self.assertEqual(completions("(lsp-ctl 'drums '|"), [])
        # and every other argument after it is a parameter's name
        self.assertEqual(
            [c[0] for c in completions("(lsp-ctl 'bass 'cutoff 800 '|")],
            ["cutoff", "res"],
        )
        # a value which isn't quoted yet is given its quote, and since an
        # argument can be an expression, what is defined follows the values
        found = completions("(lsp-ctl 'bass re|")
        self.assertEqual(found[0][:3], ("res", 20, "'res"))
        self.assertIn(("reverse", 3, "reverse", None, None), found[1:])
        # in quoted data the values are all there is
        self.assertEqual([c[0] for c in completions("(lsp-ctl 'bass 're|")], ["res"])
        # an argument which takes any value completes names as anywhere else
        self.assertEqual(
            [c[0] for c in completions("(lsp-ctl 'bass 'cutoff lsp-qu|")], ["lsp-quiet"]
        )
        # a list of values is still that argument
        self.assertEqual([c[0] for c in completions("(lsp-ctl '(ba|")], ["bass"])
        # a variable's name is written as it is
        with self.xtm.client() as c:
            c.request(
                op="eval",
                code="""
                (index:publish "lsp:synths" '((lsp-synth "fm" "an FM synth")) 'names)
                (index:arguments 'lsp-play '("lsp:synths"))
                (define lsp-synth 1)""",
            )
        self.assertEqual(
            completions("(lsp-play |"),
            [("lsp-synth", 6, "lsp-synth", "fm", "an FM synth")],
        )
        self.assertEqual(
            completions("(lsp-play lsp-s|"),
            [("lsp-synth", 6, "lsp-synth", "fm", "an FM synth")],
        )

    def test_hover_on_an_arguments_value(self) -> None:
        self.declare_values()
        shown = self.editor.at_cursor(
            "textDocument/hover", "(lsp-ctl 'bass 'cut|off 800)"
        )
        self.assertEqual(
            shown["contents"]["value"],
            "```extempore\ncutoff  ; default 400.0\n```\n\nfilter cutoff in Hz",
        )
        # a symbol which isn't quoted is a name like any other
        self.assertIsNone(
            self.editor.at_cursor("textDocument/hover", "(lsp-ctl 'bass cut|off)")
        )

    def test_signature_help(self) -> None:
        self.declare_values()

        def signature(text: str):
            return self.editor.at_cursor("textDocument/signatureHelp", text)

        shown = signature("(lsp-ctl |")
        self.assertEqual(shown["activeSignature"], 0)
        (only,) = shown["signatures"]
        self.assertEqual(only["label"], "(lsp-ctl track . params-and-values)")
        self.assertEqual(only["parameters"], [{"label": [9, 14]}, {"label": [17, 34]}])
        self.assertEqual(only["documentation"]["value"], "sets parameters of a track")
        self.assertEqual(shown["activeParameter"], 0)
        # the argument after the dot takes all the rest
        self.assertEqual(signature("(lsp-ctl 'bass 'cu|")["activeParameter"], 1)
        self.assertEqual(
            signature("(lsp-ctl 'bass 'cutoff 800 '|")["activeParameter"], 1
        )
        # inside an argument which is data, it is still that call
        self.assertEqual(signature("(lsp-ctl '(a b |")["activeParameter"], 0)
        # the innermost call is the one shown, with an xtlang function's type
        self.editor.change("(bind-func lsp_sig (lambda (a:i64 b:i64) (+ a b)))")
        self.editor.eval_at(0, 0)
        self.assertEqual(self.editor.message(timeout=120)[0], INFO)
        shown = signature("(lsp-ctl 'bass 'cutoff (lsp_sig 1 |")
        self.assertEqual(shown["signatures"][0]["label"], "(lsp_sig a b)")
        self.assertEqual(
            shown["signatures"][0]["documentation"]["value"], "[i64,i64,i64]*"
        )
        self.assertEqual(shown["activeParameter"], 1)
        # nothing to show: a name in the head, a variable, an unknown function
        for text in (
            "(lsp-ct|",
            "(lsp-quiet |",
            "(lsp-no-such-function |",
            "lsp-ctl |",
        ):
            self.assertIsNone(signature(text))

    def test_definition_in_a_loaded_file(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp).resolve() / "lsp lib.xtm"
            path.write_text(
                ";; a library\n(define lsp-lib-tempo 120)\n\n"
                "(define (lsp-lib-play beat)\n  beat)\n"
            )
            with self.xtm.client() as c:
                c.request(op="eval", code=f'(sys:load "{path.as_posix()}")')
            self.open("")

            def definition(text: str):
                return self.editor.at_cursor("textDocument/definition", text)

            found = definition("(lsp-lib-pl|ay 1)")
            self.assertTrue(found["uri"].startswith("file:///"))
            self.assertTrue(found["uri"].endswith("/lsp%20lib.xtm"))
            self.assertTrue(
                os.path.samefile(url2pathname(urlparse(found["uri"]).path), path)
            )
            self.assertEqual(
                found["range"],
                {
                    "start": {"line": 3, "character": 9},
                    "end": {"line": 3, "character": 21},
                },
            )
            # the file is read for the place, which an edit since has moved
            path.write_text(";; a library\n\n\n\n(define lsp-lib-tempo 120)\n")
            self.assertEqual(definition("lsp-lib-tem|po")["range"]["start"]["line"], 4)
            # a definition which has gone from it is where it was
            self.assertEqual(
                definition("(lsp-lib-pl|ay 1)")["range"]["start"],
                {"line": 3, "character": 0},
            )
        # one of the runtime's own
        found = definition("(sys:lo|ad 1)")
        self.assertTrue(found["uri"].endswith("/runtime/scheme.xtm"))
        self.assertIsNone(definition("(lsp-no-such-|function 1)"))
        self.assertIsNone(definition("(ca|r 1)"))  # made in C: there is no file

    def test_definition_of_what_a_buffer_evaluated(self) -> None:
        self.open("(define lsp-here 1)\n\n(define (lsp-there x) x)\n")
        self.editor.eval_at(2, 3)
        self.editor.message()
        # another buffer goes to this one, though it is no file on disk
        other = "file:///tmp/extempore-lsp-test/other.xtm"
        self.editor.open("", other)
        found = self.editor.at_cursor(
            "textDocument/definition", "(lsp-the|re 1)", other
        )
        self.assertEqual(found["uri"], URI)
        self.assertEqual(found["range"]["start"], {"line": 2, "character": 9})

    HOVER = (
        '(bind-func lsp_hover_fn "halves its argument"\n'
        "  (lambda (x:double) (/ x 2.0)))\n(lsp_hover_fn 3.0)\n"
        "(bind-func lsp_hover_typed:[i64,i64]* (lambda (n) (+ n 1)))\n"
    )

    def test_hover(self) -> None:
        self.open(self.HOVER)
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
        # a Scheme function's docstring, less the indentation of its place
        self.editor.change(
            '(define (lsp-hover-scm a . rest)\n  "Adds things up.\n   And so on."\n  a)'
        )
        self.editor.eval_at(0, 0)
        self.editor.message()
        self.assertEqual(
            self.editor.at_cursor("textDocument/hover", "(lsp-hover-s|cm 1)")[
                "contents"
            ]["value"],
            "```extempore\n(lsp-hover-scm a . rest)\n```\n\nscheme closure"
            "\n\nAdds things up.\nAnd so on.",
        )
        self.editor.change(self.HOVER)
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


class Marks(unittest.TestCase):
    """A tick after each form which is in the extempore as it is written,
    whoever sent it."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()

    def setUp(self) -> None:
        self.editor = Editor(options={"port": self.xtm.port}, name="ed", hints=True)
        self.addCleanup(self.editor.stop)

    def open(self, text: str) -> None:
        self.editor.open(text)
        # an eval connects the editor, if opening the file hasn't yet
        self.editor.request(
            "workspace/executeCommand",
            {
                "command": "extempore.eval",
                "arguments": [{"uri": URI, "lines": [1, 1]}],
            },
        )
        self.editor.refreshed()

    def send(self, code: str, client: str = "claude", **more: object) -> None:
        with self.xtm.client() as c:
            c.request(op="eval", code=code, **{"extempore/client": client}, **more)
        self.editor.refreshed()

    def test_a_form_is_marked_until_it_is_edited(self) -> None:
        self.open("(define root 36)\n\n(ctl\n  root)\n")
        self.assertEqual(self.editor.marks(), [(0, 16, "\u2713")])
        self.editor.change("(define root 43)\n\n(ctl\n  root)\n")
        self.assertEqual(self.editor.marks(), [])
        # changed back, it is what was evaluated; and it may move and reindent
        self.editor.change("\n  (define root 36)\n")
        self.assertEqual(self.editor.marks(), [(1, 18, "\u2713")])

    def test_another_clients_forms_are_marked_with_its_name(self) -> None:
        self.open("(define a 1)\n(define b\n  2)\n")
        self.send("(define b\n  2)")
        self.assertEqual(
            self.editor.marks(), [(0, 12, "\u2713"), (2, 4, "\u2713 claude")]
        )

    def test_a_later_definition_takes_the_mark(self) -> None:
        self.open("(define riff 1)\n(define riff 2)\n")
        self.assertEqual(self.editor.marks(), [(0, 15, "\u2713")])
        self.send("(define riff 2)")
        self.assertEqual(self.editor.marks(), [(1, 15, "\u2713 claude")])
        # one from outside the buffer too
        self.send("(define riff 3)")
        self.assertEqual(self.editor.marks(), [])

    def test_another_clients_error_is_marked_in_the_buffer(self) -> None:
        self.open("(define a 1)\n(car a)\n(+ a 1)\n")
        while self.editor.kept or not self.editor.inbox.empty():
            self.editor.kept.clear()
            try:
                self.editor.inbox.get_nowait()
            except queue.Empty:
                pass
        self.send("(+ a 1)\n(car a)\n(define a 2)")
        (failed,) = self.editor.diagnostics()
        self.assertEqual(failed["range"]["start"], {"line": 1, "character": 0})
        # the form before it was evaluated, and the one after it wasn't
        self.assertEqual(
            self.editor.marks(), [(0, 12, "\u2713"), (2, 7, "\u2713 claude")]
        )


NAME, STRUCK, STEP = "function.async", "event.async", "event.modification"
EVALUATED = "function.modification"


class Running(unittest.TestCase):
    """What is running is shown as it runs (include/RunningCode.h has the rules,
    and its own tests), in an editor which can be told to ask again."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()
        with cls.xtm.client() as c:
            c.request(
                op="eval",
                code="""(begin (sys:load "libs/studio/studio.xtm") (studio:start)
                               (track 'drums 'kit808) (cps 1))""",
            )

    @classmethod
    def tearDownClass(cls) -> None:
        cls.xtm.stop()

    def setUp(self) -> None:
        self.editor = Editor(options={"port": self.xtm.port}, name="ed", running=True)
        self.addCleanup(self.editor.stop)

    def evaluate(self, *lines: int) -> None:
        for line in lines:
            self.editor.request(
                "workspace/executeCommand",
                {
                    "command": "extempore.eval",
                    "arguments": [{"uri": URI, "lines": [line, line]}],
                },
            )

    def watch(self, seconds: float) -> list[tuple[float, list]]:
        """What is shown as running, without the forms lit as they are
        evaluated. Something lit for an instant is seen only if this asks
        while it is, so a busy machine misses some: these tests say where
        and when things are lit, and RunningCode's own count them."""
        return [
            (at, [mark for mark in shown if mark[-1] != EVALUATED])
            for at, shown in self.editor.watch(seconds)
        ]

    def play(self, line: int, seconds: float, *wanted: set) -> list[list]:
        """What is shown each time the line is evaluated, which is again until
        all of each of wanted has been shown at once. It goes dark each time."""
        plays = []
        for _ in range(10):
            self.evaluate(line)
            plays.append(self.watch(seconds))
            self.assertEqual(plays[-1][-1][1], [], plays[-1])
            shown = [set(running) for seen in plays for _at, running in seen]
            if all(any(marks <= at_once for at_once in shown) for marks in wanted):
                return plays
        self.fail(f"not all of {wanted} in {plays}")

    def test_only_an_editor_which_can_be_told_to_ask_again_is_offered_it(self) -> None:
        plain = Editor(options={"port": self.xtm.port})
        self.addCleanup(plain.stop)
        self.assertNotIn("semanticTokensProvider", plain.capabilities)
        self.assertIn("semanticTokensProvider", self.editor.capabilities)

    def test_a_temporal_recursion(self) -> None:
        self.editor.open(
            "; \u266a\n(define (blip n)\n"
            "  (if (> n 0)\n"
            "      (callback (+ (now) (* .25 *samplerate*)) 'blip (- n 1))))\n"
            "(blip 6)\n"
        )
        self.evaluate(2)
        name, struck = (1, 9, "blip", NAME), (1, 9, "blip", STRUCK)
        # its name and nothing else, struck as it runs, and dark once it stops
        for seen in self.play(5, 4, {name}, {struck}):
            self.assertLessEqual({m for _at, r in seen for m in r}, {name, struck})
            self.assertLessEqual(sum(struck in r for _at, r in seen), 6, seen)

    def test_the_notes_of_a_temporal_recursion(self) -> None:
        # on the beat, though it calls itself back half a beat ahead of it, and
        # in the copy of it which was evaluated
        self.editor.open(
            "(define kit 'a-drumkit)\n"
            "(define (hits beat dur n)\n"
            "  (play-on 'drums 36 80 1/4)\n"
            "  (if (= (modulo beat 2) 1) (play kit 38 80 (* .5 dur)))\n"
            "  (if (> n 0)\n"
            "      (callback (*metro* (+ beat (* .5 dur))) 'hits (+ beat dur) dur (- n 1))))\n"
            "(hits (*metro* 'get-beat 4) 1 5)\n"
            "(define (hits beat dur n)\n  (play kit 36 80 1/4))\n"
        )
        # what is played isn't what is tested, and the beats are half a second
        # apart (the patterns' tempo, which setUpClass sets, is twice that)
        with self.xtm.client() as c:
            c.request(
                op="eval",
                code="""(begin (sys:load "libs/core/instruments-scm.xtm")
                               (*metro* 'set-tempo 120)
                               (define play-note (lambda args #f)))""",
            )
        self.evaluate(1, 2)
        name, struck = (1, 9, "hits", NAME), (1, 9, "hits", STRUCK)
        kick, snare = (2, 3, "play-on", STEP), (3, 29, "play", STEP)

        def starts(seen: list, mark: tuple) -> int:
            at = [at for at, r in seen if mark in r]
            return sum(b - a > 0.3 for a, b in zip([-9.0, *at], at))

        # the name is struck on the beat its note is on
        for seen in self.play(7, 6, {struck, kick}, {snare}):
            self.assertLessEqual(
                {m for _at, r in seen for m in r}, {name, struck, kick, snare}
            )
            # six beats, the snare on every other one; the first is played by
            # the call which starts it, not by a callback
            self.assertLessEqual(starts(seen, kick), 6, seen)
            self.assertLessEqual(starts(seen, snare), 3, seen)
            self.assertLessEqual(starts(seen, struck), 5, seen)

    def test_an_editor_can_ask_for_names_alone(self) -> None:
        # one which waits before it asks again would light a note after it
        # had gone
        self.editor = Editor(
            options={"port": self.xtm.port, "running": "names"},
            name="ed",
            running=True,
        )
        self.addCleanup(self.editor.stop)
        self.editor.open(
            "(define (slow n)\n"
            "  (callback (+ (now) (* .2 *samplerate*)) 'slow n))\n(slow 1)\n"
        )
        self.evaluate(1, 3)
        seen = self.editor.watch(2)
        with self.xtm.client() as c:
            c.request(op="eval", code="(define slow (lambda (n) #f))")
        self.assertEqual(
            {how for _at, running in seen for *_where, how in running}, {NAME}
        )
        # and is told to ask again only when a name starts or stops
        self.assertLess(len(seen), 4)

    def test_a_form_is_lit_as_it_is_evaluated(self) -> None:
        self.editor.open("(define x\n  1)\n\n(define y 2)\n")

        def lit(evaluate) -> list[list]:
            # it is lit for an instant: try again if a busy machine missed it
            for _ in range(5):
                evaluate()
                seen = [shown for _at, shown in self.editor.watch(1)]
                if any(seen[:-1]):
                    break
            self.assertEqual(seen[-1], [])
            return seen

        self.assertIn(
            [(0, 0, "(define x", EVALUATED), (1, 2, "1)", EVALUATED)],
            lit(lambda: self.evaluate(1)),
        )

        # and so is what someone else evaluates, once it has been
        def claude() -> None:
            with self.xtm.client() as c:
                c.request(
                    op="eval", code="(define y 2)", **{"extempore/client": "claude"}
                )

        self.assertIn([(3, 0, "(define y 2)", EVALUATED)], lit(claude))

    def test_a_patterns_steps(self) -> None:
        self.editor.open(
            "(d1 (sound '(bd sd)))\n"
            "(d1 (sound '(bd <sd cp>*2)) (vel '(.5 1)))\n"
            "(d1 silence)\n"
        )
        self.evaluate(2)
        seen = self.watch(4)
        self.evaluate(3)
        lit = {
            frozenset(text for *_, text, how in running if how == STEP)
            for _at, running in seen
        }
        # each step with the velocity it took, and never anything else
        steps = {frozenset({"bd", ".5"}), frozenset({"sd", "1"})} | {
            frozenset({"cp", "1"})
        }
        self.assertLessEqual(lit, steps | {frozenset()}, seen)
        self.assertGreaterEqual(len(lit & steps), 2, seen)
        # in the one which is playing
        self.assertEqual({line for _at, running in seen for line, *_ in running}, {1})
        self.assertIn(
            (1, 1, "d1", NAME), [mark for _at, running in seen for mark in running]
        )
        # and it goes dark once it is silent
        self.assertEqual(self.watch(4)[-1][1], [])

    def test_it_goes_with_the_extempore(self) -> None:
        xtm = Extempore()
        self.addCleanup(xtm.stop)
        editor = Editor(options={"port": xtm.port}, name="ed", running=True)
        self.addCleanup(editor.stop)
        self.editor = editor
        editor.open(
            "(define (gone n)\n"
            "  (callback (+ (now) (* .2 *samplerate*)) 'gone n))\n(gone 1)\n"
        )
        self.evaluate(1, 3)

        def wait_until(running: bool) -> None:
            # a new extempore can take seconds over its first evals
            deadline = time.monotonic() + 30
            while not any(
                bool(shown) == running for _at, shown in editor.watch(1)[-1:]
            ):
                self.assertLess(time.monotonic(), deadline, f"never {running=}")

        wait_until(running=True)
        xtm.stop()
        wait_until(running=False)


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
        editor = Editor(
            options={"port": self.xtm.port}, name=name, edits=edits, shows=edits
        )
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

    def shown(self) -> list[tuple[int, int]]:
        """Where the editor has been asked to put its cursor since the last
        call: line and character."""
        # its answer comes after everything the server has sent so far
        self.editor.marks(self.uri)
        asked = [
            m for m in self.editor.kept if m.get("method") == "window/showDocument"
        ]
        self.editor.kept = [m for m in self.editor.kept if m not in asked]
        for message in asked:
            self.assertEqual(message["params"]["uri"], self.uri)
            selection = message["params"]["selection"]
            self.assertEqual(selection["start"], selection["end"])
        return [
            (
                m["params"]["selection"]["start"]["line"],
                m["params"]["selection"]["start"]["character"],
            )
            for m in asked
        ]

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

    def test_only_what_differs_is_replaced(self) -> None:
        # a cursor in the rest of the text given stays where it is
        asked = []
        apply = self.editor.apply_edit
        self.editor.apply_edit = lambda uri: asked.extend(apply(uri))
        for old, new, at, text in (
            ("(define tempo 120)", "(define tempo 140)", (15, 16), "4"),
            ("(define tempo 140)", "(define tempo 1440)", (16, 16), "4"),
            # é and è are two bytes each, the first the same
            ("(define tempo 1440)", '(define tempo "é")', (14, 18), '"é"'),
            ('(define tempo "é")', '(define tempo "è")', (15, 16), "è"),
        ):
            self.buffer("--old", old, "--new", new, edits=True)
            (edit,) = asked
            asked.clear()
            ends = [edit["range"][end] for end in ("start", "end")]
            self.assertEqual(ends, [{"line": 1, "character": c} for c in at], new)
            self.assertEqual(edit["newText"], text)
            self.assertIn(new, self.editor.text)

    def test_show_moves_the_cursor_to_the_end_of_what_differs(self) -> None:
        self.buffer("--old", "tempo 120", "--new", "tempo 120", edits=True)
        self.assertEqual(self.shown(), [])
        self.buffer("--old", "tempo 120", "--new", "tempo 140", "--show", edits=True)
        self.assertEqual(self.shown(), [(1, 16)])
        self.buffer("--old", "\n  (* x 2)", "--new", " x", "--show", edits=True)
        self.assertEqual(self.shown(), [(3, 20)])
        # the end of the text itself, and not of the blank line after it
        self.buffer("--append", "(define added\n  1)", "--show", edits=True)
        self.assertEqual(self.shown(), [(6, 4)])

    def test_show_leaves_the_cursor_of_someone_who_is_typing(self) -> None:
        self.editor.change(SET + "(define mine", self.uri)
        self.buffer("--old", "tempo 120", "--new", "tempo 140", "--show", edits=True)
        self.assertIn("(define tempo 140)", self.editor.text)
        self.assertEqual(self.shown(), [])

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

    def type(
        self, *args: str, meanwhile=lambda text: None, unless: str = ""
    ) -> tuple[int, str, list]:
        """Runs the jam skill's type.py: its status, what it said, and the buffer
        after each edit, with meanwhile called on it."""
        script = REPO / ".claude/skills/extempore-jam/type.py"
        environment = {
            **os.environ,
            "PATH": f"{BIN.parent}{os.pathsep}{os.environ['PATH']}",
            "EXTEMPORE_SHOW_UNLESS": unless,
        }
        typist = subprocess.Popen(
            [
                sys.executable,
                str(script),
                str(self.path),
                *args,
                "--port",
                str(self.xtm.port),
            ],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            env=environment,
        )
        self.addCleanup(typist.kill)
        seen = []
        while typist.poll() is None:
            try:
                self.editor.apply_edit(self.uri, timeout=0.5)
            except TimeoutError:
                continue
            seen.append(self.editor.text)
            meanwhile(self.editor.text)
        return typist.returncode, typist.communicate()[0], seen

    def test_code_is_typed_a_word_at_a_time(self) -> None:
        code = '(define (typed x)\n  ;; a (comment\n  (list x "a )" \'(1 2)))'
        status, out, seen = self.type("--send", "--speed", "200", "--append", code)
        self.assertEqual((status, out), (0, f"edited {self.path}:7-9\ntyped\n"))
        self.assertEqual(seen[-1], SET + "\n" + code + "\n")
        self.assertGreater(len(seen), 8)
        # each of them can be read
        for text in seen:
            self.assertEqual(self.value(f"(begin '({text}\n) 'read)"), "read")
        self.assertEqual(self.value("(typed 3)"), '(3 "a )" (1 2))')

    def test_the_cursor_follows_the_typing(self) -> None:
        code = "(define (typed x)\n  (list x 1 2))"
        status, out, seen = self.type("--speed", "200", "--append", code)
        self.assertEqual(status, 0, out)
        shown = self.shown()
        self.assertEqual(len(shown), len(seen))
        self.assertEqual(shown, sorted(shown))
        # after the bracket which opens it, and then the last word typed
        self.assertEqual((shown[0], shown[-1]), ((6, 2), (7, 13)))
        status, out, seen = self.type("--no-show", "--append", "(list 1 2)")
        self.assertEqual(status, 0, out)
        self.assertEqual(self.shown(), [])

    def test_the_cursor_follows_unless_a_command_says_not_to(self) -> None:
        def exits(status: int) -> str:
            return shlex.join([sys.executable, "-c", f"raise SystemExit({status})"])

        status, out, seen = self.type("--append", "(list 1 2)", unless=exits(0))
        self.assertEqual(status, 0, out)
        self.assertEqual(self.shown(), [])
        status, out, seen = self.type("--append", "(list 3 4)", unless=exits(1))
        self.assertEqual(status, 0, out)
        self.assertEqual(len(self.shown()), len(seen))

    def test_typing_replaces_only_what_differs(self) -> None:
        status, out, seen = self.type(
            "--send", "--old", "(* x 2)", "--new", "(* x (+ 1 2))"
        )
        self.assertEqual((status, out), (0, f"edited {self.path}:5\ndouble\n"))
        self.assertEqual(seen[0], SET.replace("(* x 2)", "(* x ())"))
        self.assertEqual(self.value("(double 2)"), "6")

    def test_typing_deletes_a_form(self) -> None:
        status, out, _ = self.type(
            "--send", "--old", "(define tempo 120)\n\n", "--new", ""
        )
        self.assertEqual((status, out), (0, f"edited {self.path}:2\n"))
        self.assertEqual(self.editor.text, SET.replace("(define tempo 120)\n\n", ""))

    def test_typing_goes_on_around_the_persons_own(self) -> None:
        def person(text: str) -> None:
            self.editor.change("; mine\n" + text, self.uri)

        status, out, seen = self.type(
            "--speed", "20", "--append", "(list 1 2 3)", meanwhile=person
        )
        self.assertEqual(status, 0, out)
        self.assertEqual(
            self.editor.text, "; mine\n" * len(seen) + SET + "\n(list 1 2 3)\n"
        )

    def test_typing_below_an_unfinished_form_says_why_it_wasnt_evaluated(self) -> None:
        self.editor.change(f"(define mine (list\n\n{SET}", self.uri)
        status, out, _ = self.type("--send", "--append", "(define below 1)")
        self.assertEqual(status, 1)
        self.assertIn("missing close paren", out)
        self.assertIn("set.xtm:1", out)
        self.assertTrue(self.editor.text.endswith("\n(define below 1)\n"))

    def test_typing_stops_if_the_person_edits_it(self) -> None:
        def person(text: str) -> None:
            self.editor.change(text.replace("(list 1)", "(vector 1)"), self.uri)

        status, out, _ = self.type(
            "--send", "--speed", "10", "--append", "(list 1 2 3)", meanwhile=person
        )
        self.assertEqual(status, 1)
        self.assertIn("has been edited", out)
        self.assertEqual(self.editor.text, SET + "\n(vector 1)\n")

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
    def test_an_extempore_which_starts_later_has_the_editors_buffers(self) -> None:
        port = next(p for p in range(46000, 46999) if is_free(p))
        editor = Editor(options={"port": port}, name="early", hints=True)
        self.addCleanup(editor.stop)
        editor.open("(define a 1)\n")

        def registered(xtm: Extempore) -> None:
            deadline = time.monotonic() + 30
            while True:
                with xtm.client() as c:
                    (described,) = c.request(op="describe")
                if described["aux"]["extempore/editors"] == ["early"]:
                    return
                self.assertLess(time.monotonic(), deadline, "it never registered")
                time.sleep(0.05)

        # and again, having forgotten what was evaluated, when it is restarted
        for _ in range(2):
            xtm = Extempore(nrepl_port=port)
            try:
                registered(xtm)
                self.assertEqual(editor.marks(), [])
                editor.eval_at(0)
                editor.refreshed()
                self.assertEqual(editor.marks(), [(0, 12, "\u2713")])
            finally:
                xtm.stop()
            editor.refreshed()
            self.assertEqual(editor.marks(), [])

    def test_it_finds_extempore_again_after_a_restart(self) -> None:
        port = next(p for p in range(47000, 47999) if is_free(p))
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
