#pragma once

// Finding top-level forms in Extempore source text, for the clients which
// evaluate "the form at the cursor" (extempore send, extempore lsp) and the
// REPL's "is this input complete?". It follows s7's reader for what hides a
// parenthesis: strings, ; comments, #| block comments |# and #\ character
// literals.

#include <cstddef>
#include <optional>
#include <string_view>
#include <vector>

namespace extemp::forms {

struct Form {
    std::size_t begin = 0;  // offset of its opening parenthesis
    std::size_t end = 0;    // one past its closing parenthesis
    std::size_t line = 1;   // the line it starts on, from 1
    bool closed = true;     // false for a last form which runs to the end unterminated
};

// Each top-level list in Text, in order.
std::vector<Form> topLevel(std::string_view Text);

// The offset of a line and column, both from 1, the column counted in
// characters (code points). Out-of-range values are clamped.
std::size_t offsetOf(std::string_view Text, std::size_t Line, std::size_t Column);

// The form at Offset: the one enclosing it, else the nearest one before it,
// else the first one after it. Empty if Text has no forms.
std::optional<Form> at(std::string_view Text, std::size_t Offset);

// False while Text ends inside a list, a string or a block comment: a REPL
// reads another line.
bool complete(std::string_view Text);

// Something a reader would trip on: a closing parenthesis with nothing open,
// or a list, string or block comment which never ends.
struct Problem {
    std::size_t offset = 0;  // where it is (for an unterminated thing, where it starts)
    std::string_view message;
};
std::vector<Problem> problems(std::string_view Text);

// A top-level form which names something: (bind-func name ...), (define name
// ...), (define (name args) ...), (bind-lib library name ...) and the like.
struct Definition {
    Form form;
    std::string_view head;  // "bind-func", "define", ...
    std::string_view name;  // without the :type which may follow an xtlang name
    std::size_t nameOffset = 0;
};
std::vector<Definition> definitions(std::string_view Text);

// A definition's name, and where the definition says it: first as it is
// defined, then each time it names itself. That is the name as code, or quoted
// as the function a callback is to call, as a temporal recursion has it:
// (callback time 'name ...). Anywhere else a quoted name is data.
struct SelfNames {
    std::string_view name;
    std::vector<std::size_t> offsets;
};

// For the definition whose own name Offset is in or at the end of. Nothing if
// it isn't in one, or if the definition also binds the name to something else.
std::optional<SelfNames> selfNamesAt(std::string_view Text, std::size_t Offset);

// The call a cursor is in, and where in it: at the end of (ctl 'bass 'cu that
// is ctl, in its second argument, after 'bass. Quoted data is passed over on
// the way out, so the call around '(bd ~ sn is the one the list is an argument
// of. The text may stop anywhere: only what comes before Offset is read.
struct Call {
    std::size_t begin = 0;                 // offset of its opening parenthesis
    std::string_view head;                 // its first element, if that is a symbol
    std::size_t argument = 0;              // the argument the cursor is in, from 0
    std::vector<std::string_view> before;  // the arguments before it, as written
    bool quoted = false;                   // the cursor is in quoted data: 'x, or a quoted list
};

// Nothing if Offset is at the top level, in a call's head, a string or a
// comment, or inside data which is no call's argument.
std::optional<Call> callAt(std::string_view Text, std::size_t Offset);

// The names bound around Offset by the forms which enclose it, innermost
// first: the arguments of a lambda or a (define (name args) ...), and what a
// let, let*, letrec, letz, do, dotimes or doloop binds. A name is given
// without its :type.
std::vector<std::string_view> localsAt(std::string_view Text, std::size_t Offset);

// What a text calls and what it quotes, at any depth of its code, for finding
// where something which is running was written.
struct Outline {
    struct Call {
        std::size_t begin = 0;
        std::size_t end = 0;
        std::string_view head;      // its first element, if that is a symbol,
        std::string_view first;     // and its first argument, if that is one or a quoted one
        std::size_t firstAtom = 0;  // which of the atoms are in it, however deep
        std::size_t endAtom = 0;
    };
    struct Quoted {
        std::size_t begin = 0;
        std::vector<std::string_view> atoms;  // in order, however deep in its lists
    };
    std::vector<Call> calls;
    std::vector<Quoted> quoted;
    std::vector<std::string_view> atoms;  // the whole text's
};

// Comments, and what #; comments out, aren't in it. Nor is a quoted list with
// anything unquoted in it, since its atoms aren't all there to be read.
Outline outline(std::string_view Text);

}  // namespace extemp::forms
