"""Callbacks in the middle of an eval (SchemeProcess::yield): where they run,
that what the eval has under way is as it was once they have finished, and that
the xtlang compiler lets them in.

Nothing here checks how long something took. The code which waits does so for
something to happen, and gives up long after it should have.
"""

from __future__ import annotations

import random
import socket
import time
import unittest

from harness import Extempore, out, statuses, values

# `seen` is what happened, latest first. An eval waits for callbacks with
# yield-until, which lets them run; `spin` keeps the thread to itself.
HELPERS = """
(define seen '())
(define (note x) (set! seen (cons x seen)))
(define (yield-until done?)
  (let loop ((end (+ (clock:clock) 20)))
    (cond ((done?) #t)
          ((> (clock:clock) end) #f)
          (else (sys:yield) (loop end)))))
(define (yield-until-seen n) (yield-until (lambda () (= (length seen) n))))
(define (yield-for seconds)
  (let ((end (+ (clock:clock) seconds)))
    (yield-until (lambda () (> (clock:clock) end)))))
(define (spin seconds)
  (let ((end (+ (clock:clock) seconds)))
    (let loop () (if (< (clock:clock) end) (loop)))))
"""


def free_udp_port() -> int:
    """Below 32768, where no OS hands out ports of its own accord."""
    for _ in range(100):
        port = random.randrange(20000, 32768)
        with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as s:
            try:
                s.bind(("", port))
                return port
            except OSError:
                continue
    raise RuntimeError("no free UDP port")


class Session(unittest.TestCase):
    """One extempore for each class, and a fresh `seen` for each test."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.xtm = Extempore()
        cls.addClassCleanup(cls.xtm.stop)
        with cls.xtm.client() as c:
            c.request(op="eval", code=HELPERS)

    def setUp(self) -> None:
        self.client = self.xtm.client()
        self.addCleanup(self.client.close)
        self.eval("(set! seen '())")

    def eval(self, code: str) -> list[dict]:
        return self.client.request(op="eval", code=code)

    def value(self, code: str) -> str:
        """The value of the last form, of an eval which should have no errors."""
        responses = self.eval(code)
        self.assertEqual(statuses(responses), ["done"], responses)
        return values(responses)[-1]

    def queued(self) -> None:
        """Wait until the server has queued every request sent before now: it
        answers this one itself, once it has got to it."""
        self.client.request(op="describe")


class Interleaving(Session):
    # --- where they run --------------------------------------------------

    def test_a_callback_runs_where_an_eval_yields(self) -> None:
        self.assertEqual(
            self.value("""(begin (callback (now) 'note 'callback)
                                 (list (yield-until-seen 1) seen))"""),
            "(#t (callback))",
        )

    def test_an_eval_which_does_not_yield_has_the_thread_to_itself(self) -> None:
        self.assertEqual(
            self.value("""(begin (callback (now) 'note 'callback)
                                 (spin 0.3)
                                 (note 'eval)
                                 seen)"""),
            "(eval)",
        )
        self.assertEqual(self.value("(yield-until-seen 2) seen"), "(callback eval)")

    def test_an_xtlang_callback_runs_too(self) -> None:
        self.value("""
            (bind-val il_ticks i64 0)
            (bind-func il_ticks_so_far (lambda () il_ticks))
            (bind-func il_tick
              (lambda (time:i64)
                (set! il_ticks (+ il_ticks 1))
                (if (< il_ticks 5)
                    (callback (+ time 441) il_tick (+ time 441)))
                void))""")
        self.assertEqual(
            self.value("""(begin (il_tick (now))
                                 (yield-until (lambda () (= (il_ticks_so_far) 5))))"""),
            "#t",
        )

    def test_an_osc_message_is_handled_too(self) -> None:
        port = free_udp_port()
        self.value(f"""
            (define (il:osc-receive time address . args) (note (cons address args)))
            (io:osc:start-server {port} "il:osc-receive")""")
        self.assertEqual(
            self.value(f"""(begin (io:osc:send (now) (cons "127.0.0.1" {port}) "/il" 42)
                                  (list (yield-until-seen 1) seen))"""),
            '(#t (("/il" 42)))',
        )

    def test_evals_wait_for_the_one_before(self) -> None:
        first = self.client.send(op="eval", code="(begin (yield-for 0.5) (note 'first))")
        second = self.client.send(op="eval", code="(note 'second)")
        self.assertEqual(statuses(list(self.client.responses(first))), ["done"])
        self.assertEqual(statuses(list(self.client.responses(second))), ["done"])
        self.assertEqual(self.value("(reverse seen)"), "(first second)")

    def test_callbacks_wait_for_the_one_before(self) -> None:
        self.assertEqual(
            self.value("""
                (define (il:slow)
                  (note 'slow-starts)
                  (callback (now) 'note 'next)
                  (yield-for 0.3)
                  (note 'slow-ends))
                (begin (callback (now) 'il:slow)
                       (yield-until-seen 3)
                       (reverse seen))"""),
            "(slow-starts slow-ends next)",
        )

    # --- that neither notices the other ------------------------------------

    def test_a_callback_can_sleep_there(self) -> None:
        self.value("""(define (il:sleeper)
                        (note 'sleeps)
                        (sys:sleep 4410)
                        (note 'wakes))""")
        code = "(callback (now) 'il:sleeper) (yield-until-seen 2) (note 'eval)"
        (self.xtm.cwd / "il-sleeps.xtm").write_text(code)
        for where in (
            f"(begin {code})",
            f"(eval '(begin {code}))",
            f'(eval-string "(begin {code})")',
            '(load "il-sleeps.xtm")',
            '(sys:load "il-sleeps.xtm")',
        ):
            with self.subTest(where):
                self.value("(set! seen '())")
                self.value(where)
                # only once, and the eval carried on after it
                self.assertEqual(self.value("(yield-for 0.2) (reverse seen)"),
                                 "(sleeps wakes eval)")

    def test_an_error_in_a_callback_is_its_own(self) -> None:
        responses = self.eval("""
            (define (il:broken) (note 'broken) (error 'il:oops "from the callback"))
            (begin (callback (now) 'il:broken)
                   (yield-until-seen 1)
                   'unharmed)""")
        self.assertEqual(statuses(responses), ["done"])
        self.assertEqual(values(responses)[-1], "unharmed")
        self.assertEqual([r["err"] for r in responses if "err" in r], [])
        self.xtm.wait_for("error: .*from the callback")

    def test_an_error_in_the_eval_is_still_its_own_afterwards(self) -> None:
        responses = self.eval("""
            (begin (callback (now) 'note 'callback)
                   (*s7-catch* #t
                     (lambda () (yield-until-seen 1) (error 'il:oops "caught"))
                     (lambda args (note 'handler)))
                   (car seen))
            (begin (set! seen '())
                   (callback (now) 'note 'callback)
                   (yield-until-seen 1)
                   (error 'il:oops "from the eval"))""")
        self.assertEqual(values(responses)[-1], "handler")
        self.assertEqual(statuses(responses), ["eval-error", "done"])
        self.assertIn("from the eval", "".join(r.get("err", "") for r in responses))

    def test_output_goes_to_its_own_side(self) -> None:
        responses = self.eval("""
            (define (il:printer) (println 'from-the-callback) (note 'printed))
            (begin (callback (now) 'il:printer)
                   (println 'before)
                   (yield-until-seen 1)
                   (println 'after))""")
        self.assertEqual(out(responses), "before\nafter\n")
        self.xtm.wait_for("from-the-callback\n")

    def test_output_into_a_string_too(self) -> None:
        self.assertEqual(
            self.value("""
                (define (il:printer) (println 'from-the-callback) (note 'printed))
                (with-output-to-string
                  (lambda ()
                    (callback (now) 'il:printer)
                    (display "before,")
                    (yield-until-seen 1)
                    (display "after")))"""),
            '"before,after"',
        )

    def test_a_let_temporarily_is_the_evals_alone(self) -> None:
        self.assertEqual(
            self.value("""
                (define il:binding 'outside)
                (define (il:looks) (note il:binding) (set! il:binding 'changed))
                (begin (callback (now) 'il:looks)
                       (let-temporarily ((il:binding 'inside))
                         (yield-until-seen 1)
                         (note il:binding))
                       (note il:binding)
                       (reverse seen))"""),
            "(outside inside changed)",
        )

    def test_an_xtlang_zone_is_the_evals_alone(self) -> None:
        self.assertEqual(
            self.value("""
                (define (il:zone) (sexpr->string (sys:peek-memzone)))
                (define (il:looks) (note (il:zone)))
                (let ((outside (il:zone)))
                  (sys:push-memzone (sys:create-mzone 1024))
                  (callback (now) 'il:looks)
                  (yield-until-seen 1)
                  (let ((inside (il:zone)))
                    (sys:destroy-mzone (sys:pop-memzone))
                    (map (lambda (zone) (equal? zone outside))
                         (list inside (car seen) (il:zone)))))"""),
            "(#f #t #t)",
        )

    def test_an_interrupt_puts_back_bindings_and_zones(self) -> None:
        now = "(list il:binding *xtc:globals:message:level* (sexpr->string (sys:peek-memzone)))"
        before = self.value(f"(define il:binding 'outside) {now}")
        session = self.client.request(op="clone")[0]["new-session"]
        running = self.client.send(op="eval", session=session, code="""
            (let-temporarily ((il:binding 'inside))
              (sys:push-memzone (sys:create-mzone 1024))
              (println 'il:inside)
              (sys:with-quiet-compiler (let loop () (loop))))""")
        self.xtm.wait_for("il:inside\n")
        self.client.request(op="interrupt", session=session, **{"interrupt-id": running})
        self.assertIn("interrupted", statuses(list(self.client.responses(running))))
        self.assertEqual(self.value(now), before)

    def test_a_callback_runs_where_xtlang_yields(self) -> None:
        self.value("""
            (bind-val il_raised i64 0)
            (bind-func il_raise
              (lambda ()
                (let ((own:i64* (zalloc 100)) (i:i64 0))
                  (dotimes (i 100) (pset! own i 7))
                  (set! il_raised (pref own 50))
                  void)))
            (bind-func il_waits
              (lambda (x:i64)
                (let ((own:i64* (zalloc 100)) (end:double (+ (clock_clock) 20.0)))
                  (pset! own 50 x)
                  (while (and (= il_raised 0) (< (clock_clock) end))
                    (sys_yield))
                  (+ (* 100 il_raised) (pref own 50)))))""")
        self.assertEqual(self.value("(begin (callback (now) (lambda () (il_raise))) (il_waits 5))"),
                         "705")

    def test_callbacks_run_between_forms_which_compile_nothing(self) -> None:
        # a precompiled library is hundreds of forms like the first, and loads
        # others like the second
        self.value("(bind-func il_mono #f (lambda (x:i64) (* x 2)))")
        (self.xtm.cwd / "il-empty.xtm").write_text("")
        for form in ("(bind-poly il_poly il_mono)", '(sys:load "il-empty.xtm")'):
            with self.subTest(form):
                self.value(f"""
                    (set! seen '())
                    (begin (callback (now) 'note 'callback)
                           (let loop ((end (+ (clock:clock) 20)))
                             (spin 0.002)
                             (eval '{form})
                             (if (and (null? seen) (< (clock:clock) end)) (loop end)))
                           (note 'eval))""")
                self.assertEqual(self.value("(reverse seen)"), "(callback eval)")

    def test_an_interrupt_is_for_the_eval(self) -> None:
        session = self.client.request(op="clone")[0]["new-session"]
        self.value("""
            (define (il:busy)
              (println 'il:callback-is-busy)
              (let loop () (if (not (sys:slurp-file "il-interrupted")) (loop)))
              (note 'callback-ended))""")
        running = self.client.send(op="eval", session=session, code="""
            (begin (callback (now) 'il:busy)
                   (let loop () (sys:yield) (loop)))""")
        self.xtm.wait_for("il:callback-is-busy")
        self.client.request(op="interrupt", session=session, **{"interrupt-id": running})
        time.sleep(0.1)  # for longer than an interrupt takes
        (self.xtm.cwd / "il-interrupted").write_text("")
        self.assertEqual(statuses(list(self.client.responses(running))),
                         ["interrupted", "done"])
        self.assertEqual(self.value("seen"), "(callback-ended)")

    def eval_for_a_second(self, code: str) -> list[dict]:
        self.eval("(sys:set-default-timeout 44100)")
        try:
            return self.eval(code)
        finally:
            self.eval("(sys:set-default-timeout (* 44100 60))")

    def test_a_time_limit_does_not_count_callbacks(self) -> None:
        self.value("(define (il:busy) (spin 0.5) (note 'busy))")
        responses = self.eval_for_a_second("""
            (begin (do ((i 0 (+ i 1))) ((= i 4)) (callback (now) 'il:busy))
                   (yield-until-seen 4))""")
        self.assertEqual(statuses(responses), ["done"], responses)
        self.assertEqual(values(responses), ["#t"])

    def test_a_time_limit_still_stops_the_eval(self) -> None:
        self.value("""
            (define il:ticking #t)
            (define (il:tick) (if il:ticking (callback (+ (now) 441) 'il:tick)))
            (il:tick)""")
        responses = self.eval_for_a_second("(let loop () (sys:yield) (loop))")
        self.value("(set! il:ticking #f)")
        self.assertEqual(statuses(responses), ["eval-error", "done"])
        self.assertIn("time limit", "".join(r.get("err", "") for r in responses))

    # --- taking turns ------------------------------------------------------

    def test_a_callback_can_wait_its_turn(self) -> None:
        # which is when it would have run had the eval not yielded: after the
        # eval, and before or after the next one, whichever was queued first
        self.value("""
            (define (il:waiter)
              (note 'callback)
              (sys:wait-turn)
              (note 'its-turn))
            (define (il:wait-for-file name)
              (yield-until (lambda () (sys:slurp-file name))))""")

        first = self.client.send(op="eval", code="""
            (begin (il:wait-for-file "il-go-1")
                   (callback (now) 'il:waiter)
                   (yield-until-seen 1)
                   (yield-for 0.1)
                   (note 'eval))""")
        second = self.client.send(op="eval", code="(note 'next-eval)")
        self.queued()
        (self.xtm.cwd / "il-go-1").write_text("go")
        for request in (first, second):
            self.assertEqual(statuses(list(self.client.responses(request))), ["done"])
        self.assertEqual(self.value("(reverse seen)"), "(callback eval next-eval its-turn)")

        first = self.client.send(op="eval", code="""
            (begin (set! seen '())
                   (callback (now) 'il:waiter)
                   (println 'il:callback-asked-for)
                   (let loop () (if (not (sys:slurp-file "il-go-2")) (loop)))
                   (yield-until-seen 1)
                   (note 'eval))""")
        self.xtm.wait_for("il:callback-asked-for")
        time.sleep(0.5)  # for longer than it takes to be queued
        second = self.client.send(op="eval", code="(note 'next-eval)")
        self.queued()
        (self.xtm.cwd / "il-go-2").write_text("go")
        for request in (first, second):
            self.assertEqual(statuses(list(self.client.responses(request))), ["done"])
        self.assertEqual(self.value("(reverse seen)"), "(callback eval its-turn next-eval)")

    def test_a_callback_which_is_not_in_the_middle_has_its_turn(self) -> None:
        self.value("""(callback (now) (lambda () (note 'before) (sys:wait-turn) (note 'after)))
                      (sys:wait-turn)""")
        deadline = time.monotonic() + 20
        while self.value("(length seen)") != "2" and time.monotonic() < deadline:
            time.sleep(0.02)
        self.assertEqual(self.value("(reverse seen)"), "(before after)")

    def test_callbacks_which_are_always_due_leave_time_for_the_eval(self) -> None:
        ran = self.value("""
            (define il:hogs 0)
            (define il:hogging #t)
            (define (il:hog)
              (spin 0.02)
              (set! il:hogs (+ il:hogs 1))
              (if il:hogging (callback (now) 'il:hog) (note 'stopped)))
            (begin (do ((i 0 (+ i 1))) ((= i 3)) (callback (now) 'il:hog))
                   (yield-until (lambda () (> il:hogs 3)))
                   (set! il:hogs 0)
                   (do ((i 0 (+ i 1))) ((= i 100)) (spin 0.001) (sys:yield))
                   (set! il:hogging #f)
                   (let ((ran il:hogs))
                     (yield-until-seen 3)
                     ran))""")
        self.assertLess(int(ran), 50)  # and without a limit, over a hundred


class TakingTurns(Session):
    """A callback which compiles, in the middle of an eval: it carries on after
    the eval, from where it was."""

    def compiles_in_turn(self, code: str, expected: str = "") -> None:
        self.value(f"""(set! seen '())
                       (define (il:compiler) (note 'starts) {code} (note 'ends))""")
        self.value("""(begin (callback (now) 'il:compiler)
                             (yield-until-seen 1)
                             (yield-for 0.02)
                             (note 'eval))""")
        self.assertEqual(self.value("(reverse seen)"), f"(starts eval {expected}ends)")

    def test_a_function(self) -> None:
        define = "(bind-func il_late (lambda (x:i64) (* x 2)))"
        (self.xtm.cwd / "il-late.xtm").write_text(f"{define}\n(note (il_late 21))\n")
        for code in (
            f"{define} (note (il_late 21))",
            f"(eval '{define}) (note (il_late 21))",
            f"(eval-string \"{define}\") (note (il_late 21))",
            f"(sys:with-quiet-compiler {define}) (note (il_late 21))",
            f"(let ((x 21)) {define} (note (il_late x)))",
            '(load "il-late.xtm")',
            '(sys:load "il-late.xtm")',
            "(note ($ (* 21 2)))",
        ):
            with self.subTest(code):
                self.compiles_in_turn(code, "42 ")

    def test_in_a_loop(self) -> None:
        for code in (
            """(for-each (lambda (n)
                           (eval `(bind-func il_late (lambda (x:i64) (* x ,n))))
                           (note (il_late 21)))
                         '(1 2 3))""",
            """(for-each note (map (lambda (n)
                                     (eval `(bind-func il_late (lambda (x:i64) (* x ,n))))
                                     (il_late 21))
                                   '(1 2 3)))""",
        ):
            with self.subTest(code):
                self.compiles_in_turn(code, "21 42 63 ")

    def test_the_other_forms(self) -> None:
        self.value("(bind-func il_mono #f (lambda (x:i64) (* x 2)))")
        for code in (
            "(bind-alias il_alias i64)",
            "(bind-type il_pair <i64,i64>)",
            "(bind-val il_val i64 42)",
            "(bind-static il_static (lambda (x:i64) (* x 3)))",
            "(bind-poly il_poly il_mono)",
            "(bind-macro (il_macro x) `(* ,x 2))",
            "(bind-func il_generic:[!a,!a]* (lambda (x) x))",
            "(define-static il_static2 (lambda (x:i64) (* x 2)))",
            "(unbind-func il_mono)",
        ):
            with self.subTest(code):
                self.compiles_in_turn(code)

    def test_an_error_in_one(self) -> None:
        self.value("""(define (il:compiler) (note 'starts) (bind-func il_bad (lambda (x:i64) (+ x "s"))) (note 'no))
                      (begin (callback (now) 'il:compiler) (yield-until-seen 1) (note 'eval))""")
        self.assertEqual(self.value("(reverse seen)"), "(starts eval)")
        self.xtm.wait_for("il_bad")

    def test_a_load_in_the_middle_of_a_load(self) -> None:
        # a file which is loaded already goes back to whatever is loading it
        (self.xtm.cwd / "il-outer.xtm").write_text("""
            (yield-until-seen 1)
            (sys:load-preload-check 'base)
            (note 'no)""")
        (self.xtm.cwd / "il-inner.xtm").write_text("(bind-val il_inner i64 1)")
        self.value("""
            (define (il:compiler) (note 'starts) (sys:load "il-inner.xtm") (note 'ends))
            (begin (callback (now) 'il:compiler) (sys:load "il-outer.xtm") (note 'eval))""")
        self.assertEqual(self.value("(reverse seen)"), "(starts eval ends)")

    def test_what_the_eval_compiles_meanwhile_is_reported(self) -> None:
        responses = self.eval("""
            (define (il:compiler) (note 'starts) (sys:with-quiet-compiler (bind-val il_quiet i64 1)))
            (begin (callback (now) 'il:compiler)
                   (yield-until-seen 1)
                   (eval '(bind-val il_loud i64 2) (interaction-environment)))""")
        self.assertIn("il_loud", "".join(r.get("out", "") + r.get("err", "") for r in responses))

    def test_two_of_them(self) -> None:
        self.value("""
            (define (il:compiler n)
              (note 'starts)
              (eval `(bind-func il_late (lambda (x:i64) (* x ,n))))
              (note (il_late 21)))
            (begin (callback (now) 'il:compiler 1)
                   (callback (now) 'il:compiler 2)
                   (yield-until-seen 2)
                   (note 'eval))""")
        self.assertEqual(self.value("(reverse seen)"), "(starts starts eval 21 42)")


class Compiling(Session):
    """The eval compiles, and nothing here asks it to yield."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        with cls.xtm.client() as c:
            c.request(op="eval", code="""
                ;; one closure after another, until done? or there have been plenty
                (define (compile-until done?)
                  (let loop ((i 0))
                    (cond ((done?) #t)
                          ((> i 500) #f)
                          (else
                           (eval `(bind-func ,(string->symbol (string-append "il_f" (number->string i)))
                                    (lambda (x:i64) (+ x ,i)))
                                 (interaction-environment))
                           (loop (+ i 1))))))
                (define (compile-until-seen n)
                  (compile-until (lambda () (= (length seen) n))))
                (define (repeat-until-seen n work)
                  (let loop ((end (+ (clock:clock) 20)))
                    (cond ((= (length seen) n) #t)
                          ((> (clock:clock) end) #f)
                          (else (work) (loop end)))))""")

    def test_callbacks_run_while_the_compiler_works(self) -> None:
        self.assertEqual(
            self.value("""(begin (callback (now) 'note 'callback)
                                 (list (compile-until-seen 1) seen))"""),
            "(#t (callback))",
        )

    def test_each_part_of_the_compiler_lets_them_in(self) -> None:
        # by itself, and with nothing to do, so the yield has to be its own
        for work in ("(xtc:desugar:first-transform '() #t)",
                     "(xtc:typecheck:closure:convert '() '())",
                     "(xtc:typecheck:coercion-run '() '())",
                     "(xtc:infer:collect '() '())",
                     "(xtc:solve:unify-equalities '() (make-hashtable))",
                     "(xtc:solve:apply-defaults '() (make-hashtable) xtc:type:empty-subst)",
                     "(xtc:solve:overload-viable '(overload 1 () ()) (make-hashtable) xtc:type:empty-subst '())",
                     "(xtc:solve:type-of 'x 'conflict #f)",
                     "(xtc:solve:type-of-open 'x 'conflict #f)",
                     "(xtc:typecheck:add-types-to-source 'il '() '() '())",
                     "(xtc:codegen:compiler '() '())"):
            with self.subTest(work):
                self.assertEqual(
                    self.value(f"""(begin (set! seen '())
                                          (callback (now) 'note 'callback)
                                          (list (repeat-until-seen 1 (lambda () {work})) seen))"""),
                    "(#t (callback))",
                )

    def test_callbacks_and_evals_which_compile_together(self) -> None:
        self.value("""
            (define il:compiled 0)
            (define il:stop #f)
            (define il:wrong '())
            (define (il:compile name n)   ; and check it
              (eval `(bind-func ,name (lambda (x:i64) (+ x ,n))) (interaction-environment))
              (if (not (= (eval `(,name 1)) (+ n 1)))
                  (set! il:wrong (cons (list name n) il:wrong))))
            (define (il:recompiler)
              (il:compile 'il_shared il:compiled)
              (set! il:compiled (+ il:compiled 1))
              (if (not il:stop) (callback (+ (now) 441) 'il:recompiler)))
            (il:recompiler)""")
        for i in range(20):
            self.value(f"""(begin (il:compile 'il_shared {1000 + i})
                                  (il:compile 'il_mine_{i} {i})
                                  (il:compile 'il_shared {2000 + i}))""")
        self.value("(set! il:stop #t)")
        self.assertEqual(self.value("il:wrong"), "()")
        self.assertGreater(int(self.value("il:compiled")), 3)

    def test_an_error_from_llvm_reaches_the_eval(self) -> None:
        # it is logged on the thread LLVM works on
        responses = self.eval('(llvm:jit-compile-ir-string "define i32 @il() { nonsense }")')
        self.assertIn("invalid LLVM IR", "".join(r.get("err", "") for r in responses))
        self.assertEqual(statuses(responses), ["eval-error", "done"])

    def test_code_which_cannot_be_linked_can_be_replaced(self) -> None:
        self.value("""
            (llvm:jit-compile-ir-string
             "declare i64 @il_absent()
              define i64 @il_a() { %x = call i64 @il_absent() ret i64 %x }
              define i64 @il_b() { ret i64 2 }")""")
        responses = self.eval("""
            (llvm:erase-function "il_a")
            (llvm:jit-compile-ir-string "define i64 @il_a() { ret i64 1 }")""")
        self.assertIn("il_absent", "".join(r.get("err", "") for r in responses))
        self.assertEqual(self.value('(cptr? (llvm:get-function-pointer "il_a"))'), "#t")

    def test_the_compiled_code_can_be_read_meanwhile(self) -> None:
        # by callbacks, on the thread LLVM isn't using
        self.value("""
            (bind-func il_read (lambda (x:i64 y:double) (+ (convert x) y)))
            (define il:name (symbol->string (il_read 'xtlang)))
            (define (il:reader)
              (note (list (llvm:get-function-args il:name)
                          (cptr? (llvm:get-function-pointer (string-append il:name "_scheme")))
                          (llvm:get-named-type "%mzone")))
              (if (< (length seen) 20) (callback (now) 'il:reader)))""")
        self.assertEqual(
            self.value("""(begin (callback (now) 'il:reader)
                                 (compile-until-seen 20))"""), "#t")
        self.assertEqual(self.value("(length (cl:remove-duplicates seen))"), "1")
        self.assertIn("double", self.value("(car seen)"))

    def test_an_interrupt_stops_it(self) -> None:
        session = self.client.request(op="clone")[0]["new-session"]
        running = self.client.send(op="eval", session=session, code="""
            (begin (println 'il:compiling)
                   (let loop ((i 0))
                     (eval `(bind-func il_loop (lambda (x:i64) (+ x ,i))))
                     (loop (+ i 1))))""")
        self.xtm.wait_for("il:compiling\n")
        time.sleep(0.2)
        self.client.request(op="interrupt", session=session, **{"interrupt-id": running})
        self.assertEqual(statuses(list(self.client.responses(running)))[-2:],
                         ["interrupted", "done"])
        self.assertEqual(
            self.value("(bind-func il_afterwards (lambda (x:i64) (+ x 1))) (il_afterwards 41)"),
            "42")

    def test_what_was_interrupted_can_be_defined_again(self) -> None:
        # each time a little further on: a string, a function which takes LLVM
        # a while, and an instance of a generic one
        body = " ".join(f"(set! y (+ y (sin (* x {n}.5)) (cos (+ x {n}.25))))" for n in range(25))
        took = 0.0
        for i in range(41):
            self.value(f"(bind-func il_generic{i}:[!a,!a]* (lambda (x) (* x x)))")
            define = f"""(begin (bind-func il_text{i} (lambda () "text {i}"))
                                (bind-func il_long{i}
                                  (let ((calls 0))
                                    (lambda (x:double)
                                      (let ((y 0.0)) {body} (set! calls (+ calls 1)) (if (> y 1000.0) y (i64tod calls))))))
                                (bind-func il_uses{i} (lambda (x:i64) (il_generic{i} x))))"""
            session = self.client.request(op="clone")[0]["new-session"]
            start = time.monotonic()
            running = self.client.send(op="eval", session=session, code=define)
            if i > 0:
                time.sleep(took * i / 40)
                self.client.request(op="interrupt", session=session, **{"interrupt-id": running})
            list(self.client.responses(running))
            took = took or time.monotonic() - start
            with self.subTest(i):
                self.value(define)
                self.assertEqual(
                    self.value(f"(list (cptr->string (il_text{i})) (il_long{i} 0.5) (il_uses{i} 3))"),
                    f'("text {i}" 1.0 9)')


class Studio(Session):
    """What the studio (libs/studio) keeps track of, while an eval loads an
    instrument or is inside an at-cycle."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        instruments = cls.xtm.cwd / "pack" / "instruments"
        instruments.mkdir(parents=True)
        # an instrument's description comes before the rest of its code
        (instruments / "il-inst.xtm").write_text("""
            (il:note 'starts)
            (studio:register-instrument 'il-inst "" '() '() '())
            (il:compiling)
            (il:note 'ends)""")
        with cls.xtm.client() as c:
            c.request(op="eval", code=f"""
                (define il:note note)  ; the studio has a note of its own
                (sys:load "libs/studio/studio.xtm")
                (studio-pack "{(cls.xtm.cwd / "pack").as_posix()}")
                (define (il:unload)
                  (set! *studio:instruments*
                        (cl:remove-if (lambda (entry) (eq? (car entry) 'il-inst))
                                      *studio:instruments*)))""")

    def test_the_patterns_clock_ticks_while_an_instrument_loads(self) -> None:
        self.value("""
            (define il:ticks 0)
            (define studio:tick
              (let ((tick studio:tick))
                (lambda () (set! il:ticks (+ il:ticks 1)) (tick))))
            (studio:start-clock)""")
        self.assertEqual(
            self.value("""(let ((before il:ticks))
                            (studio:load-instrument 'organ)
                            (> il:ticks before))"""), "#t")

    def test_a_callback_uses_an_instrument_which_is_loading(self) -> None:
        self.value("""
            (define (il:uses) (il:note 'asks) (il:note (studio:load-instrument 'il-inst)))
            (define (il:compiling) (callback (now) 'il:uses) (yield-until-seen 2))
            (il:unload)
            (begin (studio:load-instrument 'il-inst) (il:note 'eval))""")
        self.assertEqual(self.value("(reverse seen)"), "(starts asks ends eval il-inst)")

    def test_a_callback_uses_another_instrument_meanwhile(self) -> None:
        self.value("""
            (define (il:uses) (il:note (studio:load-instrument 'il-ready)))
            (define (il:compiling) (callback (now) 'il:uses) (yield-until-seen 2))
            (il:unload)
            (studio:register-instrument 'il-ready "" '() '() '())
            (begin (studio:load-instrument 'il-inst) (il:note 'eval))""")
        self.assertEqual(self.value("(reverse seen)"), "(starts il-ready ends eval)")

    def test_an_instrument_whose_load_was_interrupted_loads_again(self) -> None:
        session = self.client.request(op="clone")[0]["new-session"]
        self.value("""
            (define (il:compiling)
              (set! il:compiling (lambda () #t))
              (println 'il:loading)
              (let loop () (loop)))
            (il:unload)""")
        running = self.client.send(op="eval", session=session,
                                   code="(studio:load-instrument 'il-inst)")
        self.xtm.wait_for("il:loading\n")
        self.client.request(op="interrupt", session=session, **{"interrupt-id": running})
        self.assertIn("interrupted", statuses(list(self.client.responses(running))))
        self.assertEqual(self.value("(list (studio:load-instrument 'il-inst) (reverse seen))"),
                         "(il-inst (starts starts ends))")

    def test_callbacks_run_while_an_instance_is_made(self) -> None:
        self.value("""
            (define il:going #t)
            (define (il:again) (il:note 1) (if il:going (callback (now) 'il:again)))
            (studio:load-instrument 'padsynth)""")  # which computes its tables once
        self.assertEqual(
            self.value("""
                (begin (il:again)
                       (yield-until (lambda () (> (length seen) 2)))
                       (let ((before (length seen)))
                         (studio:make-instance 'padsynth)
                         (set! il:going #f)
                         (> (length seen) before)))"""), "#t")

    def test_a_callback_adds_a_track_while_an_eval_does(self) -> None:
        self.value("""
            (studio:load-instrument 'acid)
            (studio:load-instrument 'chip)
            (define (il:adds) (il:note 'asks) (track 'il-b 'chip) (il:note 'il-b))
            (define (acid-setup inst)  ; the studio calls it in the middle of track
              (callback (now) 'il:adds)
              (yield-until-seen 1)
              (il:note 'setup-ends))
            (begin (track 'il-a 'acid) (il:note 'il-a))""")
        self.assertEqual(self.value("(reverse seen)"), "(asks setup-ends il-a il-b)")
        self.assertEqual(
            self.value("""
                (let ((both (map studio:track-instrument '(il-a il-b))))
                  (untrack 'il-a) (untrack 'il-b)
                  both)"""), "(acid chip)")

    def test_a_callback_adds_the_track_which_an_eval_is_adding(self) -> None:
        self.value("""
            (studio:load-instrument 'acid)
            (define (il:adds) (il:note 'asks) (track 'il-a 'acid) (il:note 'callback))
            (define (acid-setup inst)
              (il:note 'setup)
              (callback (now) 'il:adds)
              (yield-until-seen 2))
            (begin (track 'il-a 'acid) (il:note 'eval))""")
        # which made one instance of it, still playing
        self.assertEqual(self.value("(begin (untrack 'il-a) (reverse seen))"),
                         "(setup asks eval callback)")

    def test_a_callback_changes_the_music_while_an_at_cycle_keeps_changes(self) -> None:
        self.assertEqual(
            self.value("""
                (define (il:changes) (studio:change (lambda () (il:note 'callback))))
                (begin (callback (now) 'il:changes)
                       (at-cycle 1000 (yield-until-seen 1) (studio:change (lambda () (il:note 'kept))))
                       (list seen (forget-changes)))"""),
            "((callback) (1000))",
        )

    def test_a_callback_waits_its_turn_in_an_at_cycle(self) -> None:
        self.value("""
            (define (il:changes)
              (il:note (at-cycle 1000 (il:note 'starts)
                                   (sys:wait-turn)
                                   (studio:change (lambda () (il:note 'too-soon))))))
            (begin (callback (now) 'il:changes) (yield-until-seen 1) (il:note 'eval))""")
        self.assertEqual(self.value("(list (reverse seen) (forget-changes))"),
                         "((starts eval 1000) (1000))")


class Quitting(unittest.TestCase):
    def quits(self, busy: str) -> None:
        with Extempore() as xtm, xtm.client() as c:
            c.send(op="eval", code=f"""
                (begin (callback (+ (now) 4410) (lambda () (quit 3)))
                       (let loop ((i 0)) {busy} (loop (+ i 1))))""")
            self.assertEqual(xtm.proc.wait(timeout=30), 3)

    def test_a_callback_can_quit_in_the_middle(self) -> None:
        self.quits("(sys:yield)")

    def test_a_callback_can_quit_while_the_compiler_works(self) -> None:
        self.quits("(eval `(bind-func il_loop (lambda (x:i64) (+ x ,i))))")


if __name__ == "__main__":
    unittest.main()
