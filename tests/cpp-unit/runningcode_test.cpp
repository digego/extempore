// Which code is shown as running, and when. A buffer is drawn with each mark
// in brackets: [name] runs, {name} is struck, <step> is sounding and |a line|
// has been evaluated.

#include "RunningCode.h"

#include <gtest/gtest.h>

#include <chrono>
#include <string>

using extemp::RunningCode;
using namespace std::chrono_literals;

namespace {

constexpr const char* SET = "file:///set.xtm";
const RunningCode::Time START = RunningCode::Time() + 1h;

std::string drawn(const RunningCode& Code, std::string Text, const std::string& Uri = SET) {
    using Kind = RunningCode::Mark::Kind;
    const auto marks = Code.marks(Uri);
    for (auto mark = marks.rbegin(); mark != marks.rend(); ++mark) {
        const std::string around = mark->kind == Kind::Running  ? "[]"
                                   : mark->kind == Kind::Struck ? "{}"
                                   : mark->kind == Kind::Step   ? "<>"
                                                                : "||";
        Text.insert(mark->end, 1, around[1]);
        Text.insert(mark->begin, 1, around[0]);
    }
    return Text;
}

// Evaluates the form which starts with Form.
void evaluate(RunningCode& Code, const std::string& Text, const std::string& Form) {
    const std::size_t at = Text.find(Form);
    ASSERT_NE(at, std::string::npos);
    const auto form = extemp::forms::at(Text, at);
    Code.evaluated(SET, form->begin, form->end);
}

}  // namespace

TEST(RunningCode, ATemporalRecursionIsStruckEachTimeItRuns) {
    const std::string text = "(define (bass beat)\n  (callback (now) 'bass beat))\n(bass 0)";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("bass", START + 500ms, 0s, {});
    EXPECT_EQ(code.next(), START + 500ms);
    EXPECT_TRUE(code.advance(START));  // it is going to
    EXPECT_FALSE(code.advance(START + 499ms));
    EXPECT_EQ(drawn(code, text), "(define ([bass] beat)\n  (callback (now) 'bass beat))\n(bass 0)");
    EXPECT_TRUE(code.advance(START + 500ms));
    EXPECT_EQ(drawn(code, text), "(define ({bass} beat)\n  (callback (now) 'bass beat))\n(bass 0)");
    EXPECT_EQ(code.next(), START + 590ms);
    EXPECT_TRUE(code.advance(START + 590ms));
    EXPECT_EQ(drawn(code, text), "(define ([bass] beat)\n  (callback (now) 'bass beat))\n(bass 0)");
    // an editor which is slow to draw is shown names alone
    code.hear("bass", START + 700ms, 0s, {});
    code.showInstants(false);
    EXPECT_FALSE(code.advance(START + 700ms));
    EXPECT_EQ(drawn(code, text), "(define ([bass] beat)\n  (callback (now) 'bass beat))\n(bass 0)");
    code.showInstants(true);
    // and then it stops
    code.advance(START + 1699ms);
    EXPECT_NE(drawn(code, text), text);
    EXPECT_TRUE(code.advance(START + 1700ms));
    EXPECT_EQ(drawn(code, text), text);
    EXPECT_EQ(code.next(), std::nullopt);
}

TEST(RunningCode, OfSeveralDefinitionsTheLastEvaluated) {
    std::string text = "(define (bass b) 1)\n(define (bass b) 2)\n(define (bass b) (bass 3))";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("bass", START, 0s, {});
    code.advance(START);
    // a file which is loaded ends with the last
    EXPECT_EQ(drawn(code, text),
              "(define (bass b) 1)\n(define (bass b) 2)\n(define ({bass} b) (bass 3))");
    evaluate(code, text, "(define (bass b) 2)");
    EXPECT_EQ(drawn(code, text),
              "(define (bass b) 1)\n(define ({bass} b) 2)\n(define (bass b) (bass 3))");
    text.insert(0, "; new\n");
    code.buffer(SET, text);
    EXPECT_EQ(drawn(code, text),
              "; new\n(define (bass b) 1)\n(define ({bass} b) 2)\n(define (bass b) (bass 3))");
}

TEST(RunningCode, ANoteLightsTheCallWhichPlaysIt) {
    const std::string text = "(define (kick beat)\n"
                             "  (play kit 36 80 .5) ; (play kit 38 80 .5)\n"
                             "  (if #t (play kit (if a '(38 40) 41) 80 1/2)))\n"
                             "(define (kick beat) (play kit 38 80 1/2))";
    RunningCode code;
    code.buffer(SET, text);
    evaluate(code, text, "(define (kick beat)\n");
    code.hear("", START, 1s, {{"play kit 36 80 0.5", 0}});
    code.hear("", START + 1s, 1s, {{"play kit if a 38 40 41 80 0.5", 0}});
    EXPECT_TRUE(code.advance(START));
    EXPECT_EQ(drawn(code, text), "(define (kick beat)\n"
                                 "  (<play> kit 36 80 .5) ; (play kit 38 80 .5)\n"
                                 "  (if #t (play kit (if a '(38 40) 41) 80 1/2)))\n"
                                 "(define (kick beat) (play kit 38 80 1/2))");
    EXPECT_EQ(code.next(), START + 800ms);
    EXPECT_TRUE(code.advance(START + 1s));
    EXPECT_EQ(drawn(code, text), "(define (kick beat)\n"
                                 "  (play kit 36 80 .5) ; (play kit 38 80 .5)\n"
                                 "  (if #t (<play> kit (if a '(38 40) 41) 80 1/2)))\n"
                                 "(define (kick beat) (play kit 38 80 1/2))");
    code.advance(START + 2s);
    EXPECT_EQ(drawn(code, text), text);
    // one which is commented out, or in a definition which another replaced,
    // isn't what sounded; and one which isn't in a buffer changes nothing
    code.hear("", START + 2s, 1s, {{"play kit 38 80 0.5", 0}});
    code.hear("", START + 3s, 1s, {{"play kit 99 80 0.5", 0}});
    code.advance(START + 2s);
    EXPECT_EQ(drawn(code, text), text);
    code.advance(START + 2900ms);
    EXPECT_FALSE(code.advance(START + 3s));
}

TEST(RunningCode, APhraseIsLitFromItsFirstNoteUntilItIsOver) {
    const std::string text =
        "(define (hits beat dur n)\n"
        "  (play-on 'drums 36 80 1/4)\n"
        "  (if (= (modulo beat 2) 1) (play kit 38 80 (* .5 dur)))\n"
        "  (if (> n 0)\n"
        "      (callback (*metro* (+ beat (* .5 dur))) 'hits (+ beat dur) dur (- n 1))))";
    RunningCode code;
    code.buffer(SET, text);
    // each change to what is lit: when, and all that is
    std::string changes;
    const auto advance = [&](RunningCode::Time To) {
        if (!code.advance(To)) {
            return;
        }
        changes += std::to_string((To - START) / 1ms);
        const std::string now = drawn(code, text);
        for (const char* mark : {"[hits]", "{hits}", "<play-on>", "<play>"}) {
            if (now.contains(mark)) {
                changes += std::string(" ") + mark;
            }
        }
        changes += "\n";
    };
    const auto playUntil = [&](RunningCode::Time Until) {
        for (auto next = code.next(); next && *next < Until; next = code.next()) {
            advance(*next);
        }
    };
    // six beats of half a second, the snare on every other one; each is heard of
    // half a beat ahead, with the call which is to play the next
    for (int n = 0; n < 6; ++n) {
        const auto beat = START + n * 500ms;
        playUntil(beat - 250ms);
        code.hear("", beat, 125ms, {{"play-on drums 36 80 1/4", 0}});
        if (n % 2 == 1) {
            code.hear("", beat, 250ms, {{"play kit 38 80 * 0.5 dur", 0}});
        }
        if (n < 5) {
            code.hear("hits", beat + 500ms, 0s, {});
        }
        advance(beat - 250ms);
    }
    playUntil(START + 1h);
    // the first beat is played by the call which starts it, so isn't struck
    EXPECT_EQ(changes, "-250 [hits]\n"
                       "0 [hits] <play-on>\n"
                       "100 [hits]\n"
                       "500 {hits} <play-on> <play>\n"
                       "590 [hits] <play-on> <play>\n"
                       "600 [hits] <play>\n"
                       "700 [hits]\n"
                       "1000 {hits} <play-on>\n"
                       "1090 [hits] <play-on>\n"
                       "1100 [hits]\n"
                       "1500 {hits} <play-on> <play>\n"
                       "1590 [hits] <play-on> <play>\n"
                       "1600 [hits] <play>\n"
                       "1700 [hits]\n"
                       "2000 {hits} <play-on>\n"
                       "2090 [hits] <play-on>\n"
                       "2100 [hits]\n"
                       "2500 {hits} <play-on> <play>\n"
                       "2590 [hits] <play-on> <play>\n"
                       "2600 [hits] <play>\n"
                       "2700 [hits]\n"
                       "3500\n");
    EXPECT_EQ(drawn(code, text), text);
}

TEST(RunningCode, ASlowLoopIsStillRunningBetweenTimes) {
    const std::string text = "(define (pad beat) beat)";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("pad", START, 0s, {});
    code.advance(START);
    code.hear("pad", START + 20s, 0s, {});  // a callback schedules its next as it runs
    code.advance(START + 10s);
    EXPECT_EQ(drawn(code, text), "(define ([pad] beat) beat)");
}

TEST(RunningCode, ASparsePatternIsStillRunningOnceItsGapsAreKnown) {
    const std::string text = "(d1 (sound 'bd))";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("d1", START, 100ms, {});
    code.advance(START);
    code.advance(START + 3s);
    EXPECT_EQ(drawn(code, text), text);
    code.hear("d1", START + 4s, 100ms, {});
    code.advance(START + 4s);
    code.advance(START + 7900ms);
    EXPECT_EQ(drawn(code, text), "([d1] (sound 'bd))");
    EXPECT_TRUE(code.advance(START + 8100ms));
    EXPECT_EQ(drawn(code, text), text);
}

TEST(RunningCode, APatternsStepsAreLitWhileTheySound) {
    const std::string text = "(d1 (note '(c2 ~ c2 c3)) (vel '(.5 1)) (sound 'bass))";
    RunningCode code;
    code.buffer(SET, text);
    // Scheme's way of writing a number needn't be the set's
    code.hear("d1", START, 100ms, {{"c2 ~ c2 c3", 0}, {"0.5 1", 0}});
    code.hear("d1", START + 300ms, 100ms, {{"c2 ~ c2 c3", 3}, {"0.5 1", 1}});
    code.advance(START);
    // which says it without the name's being struck too
    EXPECT_EQ(drawn(code, text), "([d1] (note '(<c2> ~ c2 c3)) (vel '(<.5> 1)) (sound 'bass))");
    code.advance(START + 79ms);
    EXPECT_EQ(drawn(code, text), "([d1] (note '(<c2> ~ c2 c3)) (vel '(<.5> 1)) (sound 'bass))");
    code.advance(START + 80ms);
    EXPECT_EQ(drawn(code, text), "([d1] (note '(c2 ~ c2 c3)) (vel '(.5 1)) (sound 'bass))");
    code.advance(START + 300ms);
    EXPECT_EQ(drawn(code, text), "([d1] (note '(c2 ~ c2 <c3>)) (vel '(.5 <1>)) (sound 'bass))");
    code.showInstants(false);
    EXPECT_EQ(drawn(code, text), "([d1] (note '(c2 ~ c2 c3)) (vel '(.5 1)) (sound 'bass))");
}

TEST(RunningCode, AStepInBracketsIsLitWithoutThem) {
    const std::string text = "(d1 '(<c3 ab2>*2 bd*4))";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("d1", START, 1s, {{"<c3 ab2>*2 bd*4", 0}, {"<c3 ab2>*2 bd*4", 1}});
    code.hear("d1", START, 1s, {{"<c3 ab2>*2 bd*4", 2}, {"<c3 ab2>*2 bd*4", 9}});
    code.advance(START);
    EXPECT_EQ(drawn(code, text), "([d1] '(<<c3> <ab2>>*2 <bd*4>))");
}

TEST(RunningCode, OfSeveralCallsTheOneWhichIsPlaying) {
    const std::string text =
        "(d1 (sound 'bd*4))\n(d1 (sound 'bd*4) (vel '(1 2)))\n; (d1 '(x y))\n(d1 silence)";
    RunningCode code;
    code.buffer(SET, text);
    // nothing says which
    code.hear("d1", START, 100ms, {});
    code.advance(START);
    EXPECT_EQ(drawn(code, text), text);
    // only one has these steps
    code.hear("d1", START + 200ms, 100ms, {{"1 2", 0}, {"bd*4", 0}});
    code.advance(START + 200ms);
    EXPECT_EQ(drawn(code, text),
              "(d1 (sound 'bd*4))\n([d1] (sound '<bd*4>) (vel '(<1> 2)))\n; (d1 '(x y))\n"
              "(d1 silence)");
    // two have this one: the last which was evaluated
    evaluate(code, text, "(d1 (sound 'bd*4))");
    code.hear("d1", START + 500ms, 100ms, {{"bd*4", 0}});
    code.advance(START + 500ms);
    EXPECT_EQ(drawn(code, text),
              "([d1] (sound '<bd*4>))\n(d1 (sound 'bd*4) (vel '(1 2)))\n; (d1 '(x y))\n"
              "(d1 silence)");
    // what was already on its way plays out where it was written
    evaluate(code, text, "(d1 silence)");
    code.hear("d1", START + 700ms, 100ms, {{"1 2", 1}, {"bd*4", 0}});
    code.advance(START + 700ms);
    EXPECT_EQ(drawn(code, text),
              "(d1 (sound 'bd*4))\n([d1] (sound '<bd*4>) (vel '(1 <2>)))\n; (d1 '(x y))\n"
              "(d1 silence)");
}

TEST(RunningCode, APatternWithNoStepsIsTheLastCallEvaluated) {
    const std::string text = "(d1 (sound 'bd))\n(d1 (sound 'sd))";
    RunningCode code;
    code.buffer(SET, text);
    evaluate(code, text, "(d1 (sound 'sd))");
    code.hear("d1", START, 1s, {});
    code.advance(START);
    EXPECT_EQ(drawn(code, text), "(d1 (sound 'bd))\n({d1} (sound 'sd))");
    evaluate(code, text, "(d1 (sound 'bd))");
    code.hear("d1", START + 1s, 1s, {});
    code.advance(START + 1s);
    EXPECT_EQ(drawn(code, text), "({d1} (sound 'bd))\n(d1 (sound 'sd))");
}

TEST(RunningCode, ItStaysWithTheCodeAsItIsEdited) {
    std::string text = "(d1 '(a b))\n(d1 '(c d))";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("d1", START, 1s, {{"c d", 1}});
    code.advance(START);
    EXPECT_EQ(drawn(code, text), "(d1 '(a b))\n([d1] '(c <d>))");
    // something is written above it
    text.insert(0, "(define x 1)\n\n");
    code.buffer(SET, text);
    EXPECT_EQ(drawn(code, text), "(define x 1)\n\n(d1 '(a b))\n([d1] '(c <d>))");
    // and then in it: it plays on as it was, with no steps there to light
    text.insert(text.size() - 2, " e");
    code.buffer(SET, text);
    code.hear("d1", START + 50ms, 1s, {{"c d", 0}});
    code.advance(START + 50ms);
    EXPECT_EQ(drawn(code, text), "(define x 1)\n\n(d1 '(a b))\n({d1} '(c d e))");
    // above it again, and what is above is taken away
    text.erase(0, text.find("(d1 '(c"));
    code.buffer(SET, text);
    EXPECT_EQ(drawn(code, text), "({d1} '(c d e))");
}

TEST(RunningCode, ASequenceWithANameIsLitWhereItIsDefined) {
    const std::string text =
        "(define chords '#(<c3 f3> <e3 a3>))\n(d3 (note chords))\n(d4 (note '#(<c3 f3> <e3 a3>)))";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("d3", START, 1s, {{"<c3 f3> <e3 a3>", 1}});
    code.advance(START);
    evaluate(code, text, "(d3");
    EXPECT_EQ(drawn(code, text), "(define chords '#(<c3 <f3>> <e3 a3>))\n([d3] (note chords))\n"
                                 "(d4 (note '#(<c3 f3> <e3 a3>)))");
}

TEST(RunningCode, APatternOfThePatternLanguage) {
    const std::string text = "(:> kick 4 0 (play @1) '(60 |))\n(kick 1)";
    RunningCode code;
    code.buffer(SET, text);
    evaluate(code, text, "(:> kick");
    code.hear("kick", START, 1s, {});
    code.advance(START);
    EXPECT_EQ(drawn(code, text), "(:> {kick} 4 0 (play @1) '(60 |))\n(kick 1)");
}

TEST(RunningCode, EachBufferHasItsOwn) {
    RunningCode code;
    code.buffer(SET, "(define (a) 1)");
    code.buffer("file:///lib.xtm", "(define (b) 1)");
    code.hear("a", START, 0s, {});
    code.hear("b", START, 0s, {});
    code.advance(START);
    EXPECT_EQ(drawn(code, "(define (a) 1)"), "(define ({a}) 1)");
    EXPECT_EQ(drawn(code, "(define (b) 1)", "file:///lib.xtm"), "(define ({b}) 1)");
    code.closed("file:///lib.xtm");
    EXPECT_TRUE(code.marks("file:///lib.xtm").empty());
    code.forget();
    EXPECT_TRUE(code.marks(SET).empty());
    EXPECT_EQ(code.next(), std::nullopt);
}

TEST(RunningCode, WhatIsLongPastIsNotLit) {
    const std::string text = "(define (a) 1)";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("a", START, 0s, {});
    code.advance(START + 400ms);  // it was slow to be told
    EXPECT_EQ(drawn(code, text), "(define ([a]) 1)");
}

TEST(RunningCode, WhatNoBufferShowsChangesNothing) {
    RunningCode code;
    code.buffer(SET, "(define (a) 1)");
    code.hear("elsewhere", START, 0s, {});
    EXPECT_FALSE(code.advance(START));
    // though there is still a time to come back at: a buffer may yet have it
    EXPECT_EQ(code.next(), START + 90ms);
}

TEST(RunningCode, AnEditIsNotAChange) {
    std::string text = "(define (a) 1)";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("a", START, 0s, {});
    EXPECT_TRUE(code.advance(START));
    // the editor asks again after an edit of its own accord
    text.insert(0, "\n");
    code.buffer(SET, text);
    EXPECT_FALSE(code.advance(START + 1ms));
    EXPECT_EQ(drawn(code, text), "\n(define ({a}) 1)");
}

TEST(RunningCode, AFormIsLitAsItIsEvaluated) {
    std::string text = "(define (a)\n  (d1 '(x y))\n\n  1)\n(a)";
    RunningCode code;
    code.buffer(SET, text);
    code.hear("d1", START, 1s, {{"x y", 0}});
    code.advance(START);
    EXPECT_EQ(drawn(code, text), "(define (a)\n  ([d1] '(<x> y))\n\n  1)\n(a)");
    // each line of it, over whatever else is lit there
    code.flash(SET, 0, text.find("\n(a)"), START + 150ms);
    EXPECT_TRUE(code.advance(START + 1ms));
    EXPECT_EQ(drawn(code, text), "|(define (a)|\n  |(d1 '(x y))|\n\n  |1)|\n(a)");
    EXPECT_EQ(code.next(), START + 150ms);
    // it goes with the code as that moves
    text.insert(0, "; top\n");
    code.buffer(SET, text);
    EXPECT_EQ(drawn(code, text), "; top\n|(define (a)|\n  |(d1 '(x y))|\n\n  |1)|\n(a)");
    EXPECT_TRUE(code.advance(START + 150ms));
    EXPECT_EQ(drawn(code, text), "; top\n(define (a)\n  ([d1] '(<x> y))\n\n  1)\n(a)");
    // and an editor which is shown names alone isn't shown it
    code.showInstants(false);
    code.flash(SET, 0, 5, START + 1s);
    EXPECT_EQ(drawn(code, text), "; top\n(define (a)\n  ([d1] '(x y))\n\n  1)\n(a)");
}
