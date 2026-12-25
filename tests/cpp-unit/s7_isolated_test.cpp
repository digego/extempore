#include <gtest/gtest.h>

#include <cstring>
#include <string>
#include <utility>

#include "s7.h"

// s7_run_isolated (src/s7.c), which runs one evaluation in the middle of
// another. It is how a callback runs while the xtlang compiler is busy. And
// continuations resumed after the call they come from has returned, which is
// how sys:sleep works.

namespace {

s7_pointer sEmptyPort = nullptr;
bool sStop = false;

// (isolated thunk): call thunk through s7_run_isolated. The input port is an
// empty one, as it is for Extempore's callbacks.
s7_pointer isolated(s7_scheme* sc, s7_pointer args) {
    struct Call {
        s7_scheme* sc;
        s7_pointer thunk;
    } call{sc, s7_car(args)};
    s7_run_isolated(
        sc,
        [](void* Context) {
            const auto* c = static_cast<const Call*>(Context);
            s7_set_current_input_port(c->sc, sEmptyPort);
            s7_call(c->sc, c->thunk, s7_nil(c->sc));
        },
        &call);
    return s7_unspecified(sc);
}

int sReturns = 0;

// (call-deeper n thunk): call thunk with s7_call, n more C frames down. sReturns
// counts the calls which return, instead of being left by an error.
s7_pointer callFrom(s7_scheme* sc, s7_int Frames, s7_pointer Thunk) {
    volatile char frame[1024];
    frame[0] = 0;
    s7_pointer value =
        Frames > 0 ? callFrom(sc, Frames - 1, Thunk) : s7_call(sc, Thunk, s7_nil(sc));
    frame[1] = frame[0];
    return value;
}
s7_pointer callDeeper(s7_scheme* sc, s7_pointer args) {
    s7_pointer value = callFrom(sc, s7_integer(s7_car(args)), s7_cadr(args));
    ++sReturns;
    return value;
}

s7_pointer swapBindings(s7_scheme* sc, s7_pointer args) {
    s7_swap_let_temporarily(sc, s7_boolean(sc, s7_car(args)));
    return s7_unspecified(sc);
}

// (stop): end the current evaluation, as the time limit and an interrupt do.
s7_pointer stop(s7_scheme* sc, s7_pointer) {
    sStop = true;
    return s7_unspecified(sc);
}

void stopHook(s7_scheme*, bool* Quit) {
    *Quit = sStop;
    sStop = false;
}

class Isolated : public ::testing::Test {
  protected:
    s7_scheme* sc = s7_init();
    s7_pointer errors = s7_open_output_string(sc);

    void SetUp() override {
        sEmptyPort = s7_open_input_string(sc, "");
        s7_gc_protect(sc, sEmptyPort);
        s7_gc_protect(sc, errors);
        s7_set_current_input_port(sc, sEmptyPort);
        s7_set_current_error_port(sc, errors);
        s7_define_variable(sc, "isolated",
                           s7_make_function(sc, "isolated", isolated, 1, 0, false, ""));
        s7_define_variable(sc, "call-deeper",
                           s7_make_function(sc, "call-deeper", callDeeper, 2, 0, false, ""));
        s7_define_variable(sc, "swap-bindings",
                           s7_make_function(sc, "swap-bindings", swapBindings, 1, 0, false, ""));
        s7_define_variable(sc, "stop", s7_make_function(sc, "stop", stop, 0, 0, false, ""));
        load("(define notes ())"
             "(define (note x) (set! notes (cons x notes)))"
             "(define k #f)"
             "(define seen #f)"
             "(define x 1)"
             "(define y 'y)");
    }
    void TearDown() override {
        s7_set_begin_hook(sc, nullptr);
        s7_free(sc);
    }

    // What Code's value is written as.
    std::string eval(const char* Code) {
        s7_pointer value = s7_eval_c_string(sc, Code);
        return s7_string(s7_object_to_string(sc, value, true));
    }
    // Evaluate Code's forms one at a time, each read when the one before it has
    // finished, as for a file.
    void load(const char* Code) {
        s7_load_c_string(sc, Code, s7_int(std::strlen(Code)));
    }
    std::string errorText() {
        return s7_get_output_string(sc, errors);
    }
};

}  // namespace

TEST_F(Isolated, TheEvaluationAroundItCarriesOn) {
    EXPECT_EQ(eval("(let ((a 1) (b (list 1 2 3)))"
                   "  (isolated (lambda ()"
                   "    (do ((i 0 (+ i 1))) ((= i 100)) (set! x (+ x 1)))))"
                   "  (list a b x))"),
              "(1 (1 2 3) 101)");
}

TEST_F(Isolated, OneInsideAnother) {
    EXPECT_EQ(eval("(begin (isolated (lambda ()"
                   "         (note 1) (isolated (lambda () (note 2))) (note 3)))"
                   "       (note 4)"
                   "       (reverse notes))"),
              "(1 2 3 4)");
}

TEST_F(Isolated, AnUncaughtErrorEndsOnlyIt) {
    EXPECT_EQ(eval("(begin (catch #t"
                   "         (lambda ()"
                   "           (isolated (lambda () (error 'oops \"in the middle\") (note 'no)))"
                   "           (note 'after))"
                   "         (lambda args (note 'caught)))"
                   "       notes)"),
              "(after)");
    EXPECT_NE(errorText().find("in the middle"), std::string::npos) << errorText();
}

TEST_F(Isolated, AnErrorAfterItIsCaughtAsUsual) {
    EXPECT_EQ(
        eval(
            "(catch 'oops"
            "  (lambda ()"
            "    (isolated (lambda () (catch #t (lambda () (error 'inner)) (lambda a (note 'in)))))"
            "    (error 'oops 1 2))"
            "  (lambda (type info) (list type info notes)))"),
        "(oops (1 2) (in))");
}

TEST_F(Isolated, AContinuationFromBeforeItEndsOnlyIt) {
    load("(call/cc (lambda (c) (set! k c)))");
    EXPECT_EQ(eval("(begin (isolated (lambda () (note 'in) (k 1) (note 'no)))"
                   "       (note 'after)"
                   "       notes)"),
              "(after in)");
}

TEST_F(Isolated, AContinuationFromInsideItCanBeResumedInAnother) {
    EXPECT_EQ(eval("(begin (isolated (lambda ()"
                   "         (note (call/cc (lambda (c) (set! k c) 'first)))))"
                   "       (isolated (lambda () (k 'second) (note 'no)))"
                   "       (note 'after)"
                   "       (reverse notes))"),
              "(first second after)");
}

// The dynamic-wind around it isn't left, so its last function doesn't run.
TEST_F(Isolated, LeavingItDoesNotUnwindTheEvaluationAroundIt) {
    load("(call/cc (lambda (c) (set! k c)))");
    EXPECT_EQ(eval("(begin (dynamic-wind"
                   "         (lambda () (note 'before))"
                   "         (lambda () (isolated (lambda () (k 1))) (note 'during))"
                   "         (lambda () (note 'last)))"
                   "       (reverse notes))"),
              "(before during last)");
}

TEST_F(Isolated, EitherStackCanGrow) {
    load("(define (deep n thunk)"
         "  (if (= n 0) (begin (thunk) 0) (+ 1 (deep (- n 1) thunk))))");
    EXPECT_EQ(eval("(let ((outer (deep 50000 (lambda ()"
                   "               (isolated (lambda ()"
                   "                 (set! seen (deep 60000 (lambda () #f)))))))))"
                   "  (list outer seen))"),
              "(50000 60000)");
}

// It has to make room for the continuation's stack, which is deeper than its own.
TEST_F(Isolated, AContinuationFromADeeperStack) {
    load("(define result #f)"
         "(define (deep n)"
         "  (if (= n 0) (call/cc (lambda (c) (set! k c) 0)) (+ 1 (deep (- n 1)))))"
         "(set! result (deep 50000))");
    EXPECT_EQ(eval("(let ((first result))"
                   "  (isolated (lambda () (k 7)))"
                   "  (list first result))"),
              "(50000 50007)");
}

// The operators of calls whose arguments are being evaluated are on a stack of
// their own, which calling a continuation overwrites.
TEST_F(Isolated, OperatorsWaitingForTheirArgumentsAreKept) {
    load("(define (pick f) f)"
         "((pick +) 1 (call/cc (lambda (c) (set! k c) 1)) 1)");
    EXPECT_EQ(eval("((pick *) 2 (begin (isolated (lambda () (k 1))) 3)"
                   "  ((pick -) 10 (begin (isolated (lambda () (k 1))) 4)))"),
              "36");
}

// A continuation from the top level of a load goes on to read the next form,
// which must not come from the file around the isolated evaluation.
TEST_F(Isolated, TheFileBeingLoadedIsNotRead) {
    load("(call/cc (lambda (c) (set! k c)))");
    load("(define returned #f)"
         "(begin (isolated (lambda () (note 'in) (k 1) (note 'no))) (set! returned #t))"
         "(note returned)"
         "(note 'end)");
    EXPECT_EQ(eval("(reverse notes)"), "(in #t end)");
    EXPECT_EQ(s7_current_input_port(sc), sEmptyPort);
}

TEST_F(Isolated, ThePortsArePutBack) {
    EXPECT_EQ(eval("(call-with-output-string (lambda (port)"
                   "  (let-temporarily (((current-output-port) port))"
                   "    (display 'a)"
                   "    (isolated (lambda ()"
                   "      (set-current-output-port #f) (set-current-error-port #f) (display 'b)))"
                   "    (display 'c))))"),
              "\"ac\"");
    EXPECT_EQ(s7_current_error_port(sc), errors);
}

// It sees the values from outside a let-temporarily, and its own changes to
// them are there afterwards.
TEST_F(Isolated, LetTemporarilyIsUndone) {
    // one binding inside another: s7 has different operations for constant
    // values and for ones it has to evaluate
    EXPECT_EQ(eval("(let-temporarily ((x 2) (y (begin (note 'evaluated) 'z)))"
                   "  (let-temporarily ((x 3))"
                   "    (isolated (lambda () (set! seen (list x y)) (set! x 10)))"
                   "    (list x y)))"),
              "(3 z)");
    EXPECT_EQ(eval("(list seen x y)"), "((1 y) 10 y)");
}

TEST_F(Isolated, LetTemporarilyOfALocalVariable) {
    EXPECT_EQ(eval("(let ((v 1))"
                   "  (let-temporarily ((v (begin (note 'evaluated) 2)))"
                   "    (isolated (lambda () (set! seen v) (set! v 7)))"
                   "    (note v))"
                   "  (list seen v notes))"),
              "(1 7 (2 evaluated))");
}

// Partway through setting a let-temporarily's variables, whichever of them s7
// sets first.
TEST_F(Isolated, WhileLetTemporarilyIsSettingItsVariables) {
    const char* const both[] = {
        "(let-temporarily ((x (begin (isolated look) 2)) (y (begin 'z))) (list x y))",
        "(let-temporarily ((y (begin 'z)) (x (begin (isolated look) 2))) (list x y))",
        "(let-temporarily ((x (begin 2)) (y (begin (isolated look) 'z))) (list x y))",
        "(let-temporarily ((y (begin (isolated look) 'z)) (x (begin 2))) (list x y))"};
    load("(define (look) (set! seen (list x y)) (set! x 10))");
    for (const char* code : both) {
        load("(set! x 1)");
        EXPECT_EQ(eval(code), "(2 z)") << code;
        EXPECT_EQ(eval("(list seen x y)"), "((1 y) 10 y)") << code;
    }
}

TEST_F(Isolated, LetTemporarilyLeftByAnError) {
    EXPECT_EQ(eval("(catch #t"
                   "  (lambda ()"
                   "    (let-temporarily ((x 2) (y (begin 'z)))"
                   "      (isolated (lambda () (set! x 10)))"
                   "      (error 'oops)))"
                   "  (lambda args (list x y)))"),
              "(10 y)");
}

TEST_F(Isolated, NothingInUseIsCollected) {
    EXPECT_EQ(
        eval("(let loop ((i 0) (made ()))"
             "  (if (= i 20)"
             "      (list (length made) (apply + made))"
             "      (loop (+ i 1)"
             "            (append (list (string-length (string-append \"abc\" (number->string i))))"
             "                    (begin"
             "                      (isolated (lambda ()"
             "                        (set! seen (make-list 10000 (make-string 10 #\\b)))"
             "                        (gc)))"
             "                      ())"
             "                    made))))"),
        "(20 90)");
}

// The time limit and an interrupt end the evaluation which is running, through
// s7's begin hook.
TEST_F(Isolated, StoppingItLeavesTheRest) {
    s7_set_begin_hook(sc, stopHook);
    load("(define (forever) (forever))"
         "(note (let ((v 5)) (isolated (lambda () (stop) (forever))) v))"
         "(note 'end)");
    EXPECT_EQ(eval("(reverse notes)"), "(5 end)");
    EXPECT_EQ(s7_current_input_port(sc), sEmptyPort);
}

// A stop can come between any two of the evaluator's operations, and s7 doesn't
// always have an environment as the current one then: a call with three arguments
// keeps the second there. These functions have no body of two forms, so the hook
// is only called every 1,024 operations, and nesting makes each round's loop a
// different length, so that the stops fall all over it.
TEST_F(Isolated, TheCollectorRunsAfterAStopAnywhere) {
    static int calls;
    load(
        "(define big 123456)"
        "(define (inside a) (let ((b a)) (if (pair? b) (inside (car b)) b)))"
        "(define (three a b c) (if (pair? a) a (list a b c)))"
        "(define (forever x) (if (three (inside x) (inside (+ big 1)) (inside 3)) (forever x) x))");
    for (int depth = 0; depth < 40; ++depth) {
        const std::string code =
            "(forever '" + std::string(depth, '(') + "1" + std::string(depth, ')') + ")";
        for (int stop = 0; stop < 40; ++stop) {
            calls = stop;
            s7_set_begin_hook(sc, [](s7_scheme*, bool* Quit) { *Quit = calls-- == 0; });
            s7_eval_c_string(sc, code.c_str());
            s7_set_begin_hook(sc, nullptr);
            ASSERT_EQ(calls, -1);
            ASSERT_EQ(eval("(begin (gc) (three (inside 1) (inside 2) (inside 3)))"), "(1 2 3)");
        }
    }
}

TEST_F(Isolated, ManyInARow) {
    EXPECT_EQ(eval("(begin (do ((i 0 (+ i 1))) ((= i 20000))"
                   "         (isolated (lambda () (set! x (+ x 1)))))"
                   "       x)"),
              "20001");
}

// A continuation resumed from another C frame than the one it was made in, which
// has returned: an error has to find its way to the catches it brings back. Each
// form s7 has an operation of its own for, resumed from further down and up.
TEST_F(Isolated, AContinuationsCatchesWorkWhereItIsResumed) {
    const char* const catches[] = {
        "(catch #t body (lambda args (note 'caught) 'handled))",
        "(catch 'oops body (lambda (type info) (note 'caught) 'handled))",
        "(catch #t (lambda () (body)) (lambda args (note 'caught) 'handled))",
        "(catch #t (lambda () (body)) (lambda args 'handled))",
        "(catch 'oops (lambda () (body)) (let ((h (lambda args (note 'caught) 'handled))) h))",
        "(catch #t (lambda () (catch 'other body (lambda args 'no))) (lambda args 'handled))",
        "(catch #t body (macro args ''handled))"};
    load("(define (body)"
         "  (if (eq? (call/cc (lambda (c) (set! k c) 'first)) 'again)"
         "      (error 'oops \"later\")"
         "      'first))");
    for (const char* code : catches) {
        for (const auto& [made, resumed] :
             {std::pair{0, 50}, std::pair{50, 0}, std::pair{20, 20}}) {
            const std::string run = std::string("(lambda () (set! seen ") + code + "))";
            EXPECT_EQ(eval(("(begin (call-deeper " + std::to_string(made) + " " + run + ") seen)")
                               .c_str()),
                      "first")
                << code;
            EXPECT_EQ(eval(("(begin (call-deeper " + std::to_string(resumed) +
                            " (lambda () (k 'again))) seen)")
                               .c_str()),
                      "handled")
                << code << " made at " << made << ", resumed at " << resumed;
        }
    }
    EXPECT_EQ(errorText(), "");
}

TEST_F(Isolated, AContinuationCanBeResumedAgainAndAgain) {
    load("(define count 0)"
         "(define (start)"
         "  (catch #t"
         "    (lambda ()"
         "      (call/cc (lambda (c) (set! k c)))"
         "      (set! count (+ count 1))"
         "      (if (> count 1) (error 'oops)))"
         "    (lambda args (note count))))"
         "(call-deeper 30 start)");
    for (int frames = 0; frames < 50; frames += 10) {
        load(("(call-deeper " + std::to_string(frames) + " (lambda () (k #f)))").c_str());
    }
    EXPECT_EQ(eval("(reverse notes)"), "(2 3 4 5 6)");
}

// The evaluation around it has not finished with the catch.
TEST_F(Isolated, AContinuationOfTheEvaluationAroundItLeavesItsCatchAlone) {
    EXPECT_EQ(eval("(catch 'oops"
                   "  (lambda ()"
                   "    (let ((inside (call/cc (lambda (c) (set! k c) #f))))"
                   "      (if (not inside)"
                   "          (isolated (lambda () (k 'inside))))"
                   "      (error 'oops inside)))"
                   "  (lambda (type info) (note (car info)) (reverse notes)))"),
              "(inside #f)");
    EXPECT_EQ(errorText(), "");
}

// A catch which the evaluation is still in is reached as before, by leaving the
// C frames between.
TEST_F(Isolated, AContinuationInsideACatchLeavesItWhereItWas) {
    sReturns = 0;
    EXPECT_EQ(eval("(catch 'oops"
                   "  (lambda ()"
                   "    (call-deeper 20 (lambda ()"
                   "      (if (call/cc (lambda (c) (set! k c) #t)) (k #f))"
                   "      (error 'oops \"further down\"))))"
                   "  (lambda (type info) (car info)))"),
              "\"further down\"");
    EXPECT_EQ(sReturns, 0);
}

// What sys:suspend does (runtime/scheme.xtm): leave the evaluation, with what
// its let-temporarilies have set, and come back to it as it was.
TEST_F(Isolated, LetTemporarilyOfAContinuationWhichComesBack) {
    load("(define (suspend leave)"
         "  (swap-bindings #t)"
         "  (call/cc (lambda (c) (swap-bindings #f) (set! k c) (leave #f)))"
         "  (swap-bindings #f))"
         "(begin"
         "  (call-with-exit (lambda (leave)"
         "    (let-temporarily ((x 2) (y (begin (note 'evaluated) 'z)))"
         "      (let-temporarily ((x 3))"
         "        (suspend leave)"
         "        (note (list 'back x y))"
         "        (set! x 4)"
         "        (set! y 'w)"
         "        (suspend leave)"
         "        (note (list 'again x y)))"
         "      (note (list 'inner-one-done x y)))))"
         "  (note (list 'outside x y)))");
    EXPECT_EQ(eval("(reverse notes)"), "(evaluated (outside 1 y))");
    load("(set! notes ()) (set! x 10) (gc)");
    load("(k #f)");
    EXPECT_EQ(eval("(reverse notes)"), "((back 3 z) (outside 10 y))");
    load("(set! notes ()) (set! x 11) (set! y 'yy) (gc)");
    load("(k #f)");
    EXPECT_EQ(eval("(reverse notes)"), "((again 4 w) (inner-one-done 2 w) (outside 11 yy))");
    EXPECT_EQ(errorText(), "");
}
