// Finding the top-level form at a position (src/FormFinder.cpp), which
// extempore send, the REPL and the language server all rely on.

#include <gtest/gtest.h>

#include "FormFinder.h"

#include <string>
#include <string_view>

using namespace extemp::forms;

namespace {

const std::string_view kSong = R"xtm(;; a song
(define tempo 120)   ; "quoted (paren" in a comment

(define (play beat)
  (println "a string with ) and ( in it" #\( #\))
  (callback (*metro* (+ beat 1)) 'play (+ beat 1)))

#| a block comment (with parens |#
(bind-func osc:[double,double]*
  (lambda (freq) (* 0.1 (sin freq))))
)xtm";

std::string formAt(std::string_view Text, std::size_t Line, std::size_t Column) {
    const auto form = at(Text, offsetOf(Text, Line, Column));
    return form ? std::string(Text.substr(form->begin, form->end - form->begin)) : "<none>";
}

}  // namespace

TEST(FormFinder, FindsEachTopLevelForm) {
    const auto forms = topLevel(kSong);
    ASSERT_EQ(forms.size(), 3u);
    EXPECT_EQ(forms[0].line, 2u);
    EXPECT_EQ(forms[1].line, 4u);
    EXPECT_EQ(forms[2].line, 9u);
    for (const auto& form : forms) {
        EXPECT_TRUE(form.closed);
    }
}

TEST(FormFinder, TheEnclosingForm) {
    EXPECT_TRUE(formAt(kSong, 2, 3).starts_with("(define tempo"));
    const auto play = formAt(kSong, 5, 10);
    EXPECT_TRUE(play.starts_with("(define (play beat)"));
    EXPECT_TRUE(play.ends_with("'play (+ beat 1)))"));
}

TEST(FormFinder, DelimitersInStringsCommentsAndCharactersAreSkipped) {
    EXPECT_EQ(formAt(kSong, 2, 30), "(define tempo 120)");
    EXPECT_TRUE(formAt(kSong, 6, 1).starts_with("(define (play beat)"));
}

TEST(FormFinder, TypesWithBrackets) {
    EXPECT_TRUE(formAt(kSong, 10, 5).starts_with("(bind-func osc:[double,double]*"));
    EXPECT_TRUE(formAt(kSong, 10, 5).ends_with("(sin freq))))"));
}

TEST(FormFinder, ADatumCommentHidesTheNextDatum) {
    const std::string_view text = "#;(old version)\n(f #;(g) 1)\n#; x (h)\n#;'(i)\n";
    const auto forms = topLevel(text);
    ASSERT_EQ(forms.size(), 2u);
    EXPECT_EQ(text.substr(forms[0].begin, forms[0].end - forms[0].begin), "(f #;(g) 1)");
    EXPECT_EQ(text.substr(forms[1].begin, forms[1].end - forms[1].begin), "(h)");
    EXPECT_TRUE(problems(text).empty());
}

TEST(FormFinder, BetweenFormsTakesTheOneBefore) {
    EXPECT_EQ(formAt(kSong, 3, 1), "(define tempo 120)");
    EXPECT_TRUE(formAt(kSong, 8, 3).starts_with("(define (play beat)"));
}

TEST(FormFinder, BeforeAnyFormTakesTheFirst) {
    EXPECT_EQ(formAt(kSong, 1, 1), "(define tempo 120)");
}

TEST(FormFinder, PositionsPastTheEndAreClamped) {
    EXPECT_TRUE(formAt(kSong, 400, 1).starts_with("(bind-func osc"));
    EXPECT_EQ(formAt(kSong, 2, 4000), "(define tempo 120)");
}

TEST(FormFinder, AnUnterminatedFormRunsToTheEnd) {
    const std::string_view text = "(a)\n(b (c)";
    const auto forms = topLevel(text);
    ASSERT_EQ(forms.size(), 2u);
    EXPECT_FALSE(forms[1].closed);
    EXPECT_EQ(forms[1].line, 2u);
    EXPECT_EQ(formAt(text, 2, 2), "(b (c)");
}

TEST(FormFinder, NoForms) {
    EXPECT_FALSE(at("; nothing\n", 0).has_value());
    EXPECT_TRUE(topLevel("").empty());
}

TEST(FormFinder, ColumnsCountCharactersNotBytes) {
    const std::string_view text = "(a \"\xC3\xA9\xC3\xA9\") (b)";  // (a "éé") (b)
    EXPECT_EQ(formAt(text, 1, 10), "(b)");                         // the tenth character opens (b)
    EXPECT_EQ(formAt(text, 1, 8), "(a \"\xC3\xA9\xC3\xA9\")");
}

TEST(FormFinder, CompleteMeansNothingIsLeftOpen) {
    EXPECT_TRUE(complete("(+ 1 2)"));
    EXPECT_TRUE(complete("x"));
    EXPECT_TRUE(complete("(a) ; (not open"));
    EXPECT_FALSE(complete("(define x"));
    EXPECT_FALSE(complete("(println \"half a string"));
    EXPECT_FALSE(complete("#| half a comment"));
    EXPECT_TRUE(complete("(println \"(\")"));
}

TEST(FormFinder, ProblemsAReaderWouldTripOn) {
    EXPECT_TRUE(problems(kSong).empty());
    const auto stray = problems("(a))\n(b)");
    ASSERT_EQ(stray.size(), 1u);
    EXPECT_EQ(stray[0].offset, 3u);
    const auto open = problems("(a)\n(b (c)");
    ASSERT_EQ(open.size(), 1u);
    EXPECT_EQ(open[0].offset, 4u);
    EXPECT_EQ(problems("(println \"half").size(), 2u);  // the string, and the form around it
    EXPECT_EQ(problems("#| half").size(), 1u);
}

TEST(FormFinder, DefinitionsAreNamed) {
    const std::string_view text = R"xtm((bind-func osc:[double,double]*
  (lambda (freq) (* 0.1 (sin freq))))
(define tempo 120)
(define (play beat) beat)
(bind-type Pair <i64,i64>)
(bind-lib libc printf [i32,i8*]*)
(define-macro (twice x) `(begin ,x ,x))
(println 'not-a-definition)
(bind-val gain SAMPLE 0.5)
(define sys:tempo 120)
(bind-func static svf_lp:[float,float]*
  (lambda (x) x))
(bind-func static
  (lambda (x) x))
)xtm";
    const auto defs = definitions(text);
    ASSERT_EQ(defs.size(), 9u);
    const char* names[] = {"osc",   "tempo", "play",      "Pair",  "printf",
                           "twice", "gain",  "sys:tempo", "svf_lp"};
    const char* heads[] = {"bind-func",    "define",   "define", "bind-type", "bind-lib",
                           "define-macro", "bind-val", "define", "bind-func"};
    for (std::size_t i = 0; i < defs.size(); ++i) {
        EXPECT_EQ(defs[i].name, names[i]);
        EXPECT_EQ(defs[i].head, heads[i]);
        EXPECT_EQ(text.substr(defs[i].nameOffset, defs[i].name.size()), names[i]);
    }
    EXPECT_EQ(defs[2].form.line, 4u);
}

namespace {

// The call around the end of Text, as "head argument (before ...)", with a
// trailing ' if the cursor is in quoted data.
std::string callIn(std::string_view Text) {
    const auto call = callAt(Text, Text.size());
    if (!call) {
        return "<none>";
    }
    std::string shown = std::string(call->head) + " " + std::to_string(call->argument) + " (";
    for (const auto argument : call->before) {
        shown += (shown.back() == '(' ? "" : " ") + std::string(argument);
    }
    return shown + ")" + (call->quoted ? " '" : "");
}

std::string localsIn(std::string_view Text) {
    std::string shown;
    for (const auto name : localsAt(Text, Text.size())) {
        shown += (shown.empty() ? "" : " ") + std::string(name);
    }
    return shown;
}

}  // namespace

TEST(FormFinder, TheCallAroundACursor) {
    EXPECT_EQ(callIn("(ctl "), "ctl 0 ()");
    EXPECT_EQ(callIn("(ctl 'ba"), "ctl 0 () '");
    EXPECT_EQ(callIn("(ctl 'bass 'cu"), "ctl 1 ('bass) '");
    EXPECT_EQ(callIn("(ctl 'bass 'cutoff 800 "), "ctl 3 ('bass 'cutoff 800)");
    EXPECT_EQ(callIn("(ctl 'bass '"), "ctl 1 ('bass) '");
    EXPECT_EQ(callIn("(define x 1)\n(d1 (sound 'bd*4)\n    (vel "), "vel 0 ()");
    // an argument which is a call or a string is passed over whole
    EXPECT_EQ(callIn("(f (g 1 2) \"a (string\" x"), "f 2 ((g 1 2) \"a (string\")");
    // only what comes before the cursor counts
    const std::string_view whole = "(ctl 'bass 'cutoff 800)";
    EXPECT_EQ(callAt(whole, 9)->argument, 0u);
    EXPECT_EQ(callAt(whole, 14)->argument, 1u);
}

TEST(FormFinder, QuotedDataIsNoCall) {
    EXPECT_EQ(callIn("(sound '(bd ~ sn"), "sound 0 () '");
    EXPECT_EQ(callIn("(sound '(bd (hh hh) <sn "), "sound 0 () '");
    EXPECT_EQ(callIn("(note '#(<c3 ab2> <eb3 "), "note 0 () '");
    EXPECT_EQ(callIn("(f 1 `(a ,(fast 3 "), "fast 1 (3)");
    EXPECT_EQ(callIn("(f 1 `(a ,x "), "f 1 (1) '");
    EXPECT_EQ(callIn("'(ctl 'bass "), "<none>");
}

TEST(FormFinder, NoCallAtTheTopLevelOrInAHeadAStringOrAComment) {
    EXPECT_EQ(callIn(""), "<none>");
    EXPECT_EQ(callIn("(define x 1) y"), "<none>");
    EXPECT_EQ(callIn("(ct"), "<none>");
    EXPECT_EQ(callIn("(ctl 'bass \"cut"), "<none>");
    EXPECT_EQ(callIn("(ctl 'bass ; cut"), "<none>");
    EXPECT_EQ(callIn("(ctl 'bass #| cut"), "<none>");
    // and after them it is a call again
    EXPECT_EQ(callIn("(ctl 'bass ; the track\n  'cu"), "ctl 1 ('bass) '");
    EXPECT_EQ(callIn("(f #\\( "), "f 1 (#\\()");
    // a head which is no symbol is no name
    EXPECT_EQ(callIn("((compose f g) x "), " 1 (x)");
}

namespace {

// Text with the names selfNamesAt gives in [ ], the cursor being where Text
// has its |.
std::string namesIn(std::string_view Text) {
    std::string text(Text);
    const auto cursor = text.find('|');
    text.erase(cursor, 1);
    const auto names = selfNamesAt(text, cursor);
    if (!names) {
        return "<none>";
    }
    const std::string name(names->name);  // not a view of the text being changed
    for (auto at = names->offsets.rbegin(); at != names->offsets.rend(); ++at) {
        EXPECT_EQ(text.substr(*at, name.size()), name);
        text.insert(*at + name.size(), "]");
        text.insert(*at, "[");
    }
    return text;
}

// Text's outline: each call as head/first, then each quoted datum's atoms.
std::string outlineOf(std::string_view Text) {
    const auto found = outline(Text);
    std::string said;
    for (const auto& call : found.calls) {
        said += std::string(call.head) + "/" + std::string(call.first) + " ";
    }
    for (const auto& quoted : found.quoted) {
        said += "[";
        for (const auto atom : quoted.atoms) {
            said += (said.back() == '[' ? "" : " ") + std::string(atom);
        }
        said += "]";
    }
    return said;
}

}  // namespace

TEST(FormFinder, WhatATextCallsAndQuotes) {
    EXPECT_EQ(outlineOf("(d1 (note '(c2 ~ (c3 <a b>*2)))\n    (sound 'bd*4))"),
              "d1/ note/ sound/bd*4 [c2 ~ c3 <a b>*2][bd*4]");
    EXPECT_EQ(outlineOf("(:> kick 4 0 (play) `(1 0.5) '#(a #(b c)))"),
              ":>/kick play/ [1 0.5][a b c]");
    EXPECT_EQ(outlineOf("(play-pattern 'bass x) (define (go) (d2 silence))"),
              "play-pattern/bass define/ go/ d2/silence [bass]");
    // what is commented out, and a list which isn't all there to be read
    EXPECT_EQ(outlineOf("; (d1 '(a))\n#| (d1 '(b)) |# #;(d1 '(c)) (d1 `(x ,y) '(z))"), "d1/ [z]");
    EXPECT_EQ(outlineOf("(f \"(d1 '(a))\" #\\( '(b \"c d\"))"), "f/ [b \"c d\"]");
    // as it is being typed
    EXPECT_EQ(outlineOf(") (d1 (sound '(a b"), "d1/ sound/ ");
    EXPECT_EQ(outlineOf("(d1 '"), "d1/ ");
    const std::string_view text = "(x) (d1 '(a))";
    EXPECT_EQ(outline(text).calls[1].begin, 4u);
    EXPECT_EQ(outline(text).calls[1].end, text.size());
}

TEST(FormFinder, WhereADefinitionNamesItself) {
    EXPECT_EQ(namesIn("(define (ba|ss beat) (callback (*metro* (+ beat 1)) 'bass (+ beat 1)))"),
              "(define ([bass] beat) (callback (*metro* (+ beat 1)) '[bass] (+ beat 1)))");
    EXPECT_EQ(namesIn("(define bass| (lambda (b) (callback (now) bass b)))"),
              "(define [bass] (lambda (b) (callback (now) [bass] b)))");
    EXPECT_EQ(namesIn("(bind-func |fib:[i64,i64]* (lambda (n) (+ (fib (- n 1)) (fib:i64 n))))"),
              "(bind-func [fib]:[i64,i64]* (lambda (n) (+ ([fib] (- n 1)) ([fib]:i64 n))))");
    // only that form, and only whole names
    EXPECT_EQ(namesIn("(bass 1)\n(define (|bass x) (bass2 x) (my-bass x))"),
              "(bass 1)\n(define ([bass] x) (bass2 x) (my-bass x))");
}

TEST(FormFinder, WhatOnlyLooksLikeADefinitionsOwnName) {
    // a quoted name is data, such as a track's, unless it is a callback's
    EXPECT_EQ(namesIn("(define (|bass b) (ctl 'bass 'gain b) (callback b 'other 'bass))"),
              "(define ([bass] b) (ctl 'bass 'gain b) (callback b 'other 'bass))");
    EXPECT_EQ(namesIn("(define (|bass b) \"bass\" ; bass\n #| bass |# '(bass) b)"),
              "(define ([bass] b) \"bass\" ; bass\n #| bass |# '(bass) b)");
    // a cursor anywhere but in the name is in none
    EXPECT_EQ(namesIn("(define (bass b) (callback b 'ba|ss))"), "<none>");
    EXPECT_EQ(namesIn("(ba|ss 1)"), "<none>");
    EXPECT_EQ(namesIn("(define (|bass b) (bass b)"), "<none>");
    // nor is one which the definition binds again
    EXPECT_EQ(namesIn("(define (|bass b) (let ((bass 1)) (+ bass b)))"), "<none>");
}

TEST(FormFinder, TheNamesBoundAroundACursor) {
    EXPECT_EQ(localsIn("(define (play beat dur) (let ((a 1) (b 2)) (+ a "), "a b play beat dur");
    EXPECT_EQ(localsIn("(bind-func osc:[double,double]* (lambda (freq:double phase) (* "),
              "freq phase");
    EXPECT_EQ(localsIn("(let loop ((i 0) (acc '())) (if "), "loop i acc");
    EXPECT_EQ(localsIn("(lambda args (dotimes (i 4) (let* ((x:i64 i)) "), "x i args");
    EXPECT_EQ(localsIn("(define (f x . rest) (lambda* (y (z 1)) "), "y z f x rest");
    // a binding which isn't finished binds nothing yet, and data binds nothing
    EXPECT_EQ(localsIn("(let ((a 1) (b "), "");
    EXPECT_EQ(localsIn("(define tempo 120) '(let ((a 1)) "), "");
    EXPECT_EQ(localsIn("(define tempo "), "");
}
