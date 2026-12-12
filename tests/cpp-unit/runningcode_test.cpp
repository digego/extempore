// Which code is shown as running, and when. A buffer is drawn with each mark
// in brackets: [name] runs, {name} is struck and <step> is sounding.

#include "RunningCode.h"

#include <gtest/gtest.h>

#include <chrono>
#include <string>

using extemp::RunningCode;
using namespace std::chrono_literals;

namespace {

constexpr const char* SET = "file:///set.xtm";
const RunningCode::Time START = RunningCode::Time() + 1h;

std::string drawn(const RunningCode& Code, std::string Text, bool Instants = true,
                  const std::string& Uri = SET) {
    const auto marks = Code.marks(Uri, Instants);
    for (auto mark = marks.rbegin(); mark != marks.rend(); ++mark) {
        const std::string around = mark->kind == RunningCode::Mark::Kind::Running  ? "[]"
                                   : mark->kind == RunningCode::Mark::Kind::Struck ? "{}"
                                                                                   : "<>";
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
    EXPECT_EQ(code.advance(START), RunningCode::Change::Names);  // it is going to
    EXPECT_EQ(code.advance(START + 499ms), RunningCode::Change::None);
    EXPECT_EQ(drawn(code, text), "(define ([bass] beat)\n  (callback (now) 'bass beat))\n(bass 0)");
    EXPECT_EQ(code.advance(START + 500ms), RunningCode::Change::Instant);
    EXPECT_EQ(drawn(code, text), "(define ({bass} beat)\n  (callback (now) 'bass beat))\n(bass 0)");
    EXPECT_EQ(code.next(), START + 590ms);
    EXPECT_EQ(code.advance(START + 590ms), RunningCode::Change::Instant);
    EXPECT_EQ(drawn(code, text), "(define ([bass] beat)\n  (callback (now) 'bass beat))\n(bass 0)");
    // an editor which is slow to draw is shown names alone
    code.hear("bass", START + 700ms, 0s, {});
    EXPECT_EQ(code.advance(START + 700ms), RunningCode::Change::Instant);
    EXPECT_EQ(drawn(code, text, false),
              "(define ([bass] beat)\n  (callback (now) 'bass beat))\n(bass 0)");
    // and then it stops
    code.advance(START + 1699ms);
    EXPECT_NE(drawn(code, text), text);
    EXPECT_EQ(code.advance(START + 1700ms), RunningCode::Change::Names);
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
    EXPECT_EQ(code.advance(START), RunningCode::Change::Instant);
    EXPECT_EQ(drawn(code, text), "(define (kick beat)\n"
                                 "  (<play> kit 36 80 .5) ; (play kit 38 80 .5)\n"
                                 "  (if #t (play kit (if a '(38 40) 41) 80 1/2)))\n"
                                 "(define (kick beat) (play kit 38 80 1/2))");
    EXPECT_EQ(code.next(), START + 800ms);
    EXPECT_EQ(code.advance(START + 1s), RunningCode::Change::Instant);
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
    EXPECT_EQ(code.advance(START + 3s), RunningCode::Change::None);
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
    EXPECT_EQ(code.advance(START + 8100ms), RunningCode::Change::Names);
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
    EXPECT_EQ(drawn(code, text, false), "([d1] (note '(c2 ~ c2 c3)) (vel '(.5 1)) (sound 'bass))");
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
    EXPECT_EQ(drawn(code, "(define (b) 1)", true, "file:///lib.xtm"), "(define ({b}) 1)");
    code.closed("file:///lib.xtm");
    EXPECT_TRUE(code.marks("file:///lib.xtm", true).empty());
    code.forget();
    EXPECT_TRUE(code.marks(SET, true).empty());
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
