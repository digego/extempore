#include "FormFinder.h"

#include <algorithm>

namespace extemp::forms {

namespace {

// One pass over the text: the top-level forms, and whether it ends inside a
// string or a block comment.
struct Scan {
    std::vector<Form> forms;
    std::vector<Problem> problems;
    bool insideAtom = false;
};

Scan scan(std::string_view Text) {
    Scan result;
    const std::size_t n = Text.size();
    std::size_t depth = 0;
    std::size_t start = 0;
    std::size_t startLine = 1;
    std::size_t line = 1;
    // a top-level datum after #; is commented out, so it isn't a form
    bool commentNext = false;
    bool startCommented = false;
    for (std::size_t i = 0; i < n; ++i) {
        const char c = Text[i];
        const char next = i + 1 < n ? Text[i + 1] : '\0';
        if (depth == 0 && commentNext && !std::string_view(" \t\r\n;#('`,@").contains(c)) {
            commentNext = false;  // the commented datum is an atom
        }
        if (c == '\n') {
            ++line;
        } else if (c == ';') {
            const auto newline = Text.find('\n', i);
            if (newline == std::string_view::npos) {
                break;
            }
            i = newline - 1;  // the newline is counted on the next pass
        } else if (c == '"') {
            const std::size_t opened = i;
            for (++i; i < n && Text[i] != '"'; ++i) {
                if (Text[i] == '\\') {
                    ++i;
                }
                if (i < n && Text[i] == '\n') {
                    ++line;
                }
            }
            if (i >= n) {
                result.insideAtom = true;
                result.problems.push_back({opened, "this string never ends"});
            }
        } else if (c == '#' && next == ';') {
            commentNext = depth == 0;
            ++i;
        } else if (c == '#' && next == '|') {
            const std::size_t opened = i;
            const auto close = Text.find("|#", i + 2);
            const auto end = close == std::string_view::npos ? n : close + 2;
            line += std::size_t(std::count(Text.begin() + i, Text.begin() + end, '\n'));
            if (close == std::string_view::npos) {
                result.insideAtom = true;
                result.problems.push_back({opened, "this block comment never ends"});
                break;
            }
            i = close + 1;
        } else if (c == '#' && next == '\\') {
            commentNext = false;
            i += 2;  // the character after #\ is never a delimiter
            if (i < n && Text[i] == '\n') {
                ++line;
            }
        } else if (c == '(') {
            if (depth == 0) {
                start = i;
                startLine = line;
                startCommented = commentNext;
                commentNext = false;
            }
            ++depth;
        } else if (c == ')') {
            if (depth == 0) {
                result.problems.push_back({i, "this closing parenthesis has nothing to close"});
            } else if (--depth == 0 && !startCommented) {
                result.forms.push_back({start, i + 1, startLine, true});
            }
        }
    }
    if (depth > 0) {
        if (!startCommented) {
            result.forms.push_back({start, n, startLine, false});
        }
        result.problems.push_back(
            {start, "this form never ends: a closing parenthesis is missing"});
    }
    return result;
}

}  // namespace

std::vector<Form> topLevel(std::string_view Text) {
    return scan(Text).forms;
}

std::size_t offsetOf(std::string_view Text, std::size_t Line, std::size_t Column) {
    std::size_t offset = 0;
    for (std::size_t line = 1; line < Line; ++line) {
        const auto newline = Text.find('\n', offset);
        if (newline == std::string_view::npos) {
            break;  // past the last line: stay on it
        }
        offset = newline + 1;
    }
    for (std::size_t column = 1; column < Column && offset < Text.size() && Text[offset] != '\n';
         ++column) {
        // one character: a lead byte and its continuation bytes
        do {
            ++offset;
        } while (offset < Text.size() && (static_cast<unsigned char>(Text[offset]) & 0xC0) == 0x80);
    }
    return offset;
}

std::optional<Form> at(std::string_view Text, std::size_t Offset) {
    const auto forms = topLevel(Text);
    if (forms.empty()) {
        return std::nullopt;
    }
    const Form* before = nullptr;
    for (const auto& form : forms) {
        if (form.begin > Offset) {
            break;
        }
        if (Offset < form.end) {
            return form;
        }
        before = &form;
    }
    return before ? *before : forms.front();
}

bool complete(std::string_view Text) {
    const auto result = scan(Text);
    return !result.insideAtom && (result.forms.empty() || result.forms.back().closed);
}

std::vector<Problem> problems(std::string_view Text) {
    return scan(Text).problems;
}

std::vector<Definition> definitions(std::string_view Text) {
    const auto isSpace = [](char c) { return c == ' ' || c == '\t' || c == '\n' || c == '\r'; };
    std::vector<Definition> found;
    for (const auto& form : topLevel(Text)) {
        std::size_t i = form.begin + 1;
        // the next token of the form from i: [begin, end)
        const auto token = [&](std::size_t& Begin, std::size_t& End) {
            while (i < form.end && isSpace(Text[i])) {
                ++i;
            }
            Begin = i;
            while (i < form.end && !isSpace(Text[i]) && Text[i] != '(' && Text[i] != ')') {
                ++i;
            }
            End = i;
            return End > Begin;
        };
        std::size_t begin = 0;
        std::size_t end = 0;
        if (!token(begin, end)) {
            continue;
        }
        const std::string_view head = Text.substr(begin, end - begin);
        if (!head.starts_with("bind-") && !head.starts_with("define")) {
            continue;
        }
        // (bind-lib library name ...) and its kin name the library first
        if (head.starts_with("bind-lib") && !token(begin, end)) {
            continue;
        }
        while (i < form.end && isSpace(Text[i])) {
            ++i;
        }
        if (i < form.end && Text[i] == '(') {
            ++i;  // (define (name args) ...)
        }
        if (!token(begin, end)) {
            continue;
        }
        // (bind-func static name ...) says how the function is compiled first
        if (head == "bind-func" && Text.substr(begin, end - begin) == "static" &&
            !token(begin, end)) {
            continue;
        }
        std::string_view name = Text.substr(begin, end - begin);
        // an xtlang name may have its type after it; a Scheme name is all name
        if (!head.starts_with("define")) {
            name = name.substr(0, name.find(':'));
        }
        if (name.empty() || name.front() == '"') {
            continue;
        }
        found.push_back({form, head, name, begin});
    }
    return found;
}

// --- where a cursor is

namespace {

struct Span {
    std::size_t begin = 0;
    std::size_t end = 0;
};

// A list which is still open where the text stops, and those of its elements
// which are finished.
struct Frame {
    std::size_t start = 0;    // where it starts: its parenthesis, or the quote before that
    std::size_t open = 0;     // its parenthesis
    bool data = false;        // quoted, or inside something quoted
    std::vector<Span> items;  // each from the quote before it, if it has one
};

struct Walk {
    std::vector<Frame> frames;    // outermost first; the first is the top level
    std::optional<Span> current;  // the atom the text stops at the end of
    bool quoted = false;          // what comes next (or the current atom) is quoted data
    bool inside = false;          // the text stops in a string or a comment
};

bool isSpace(char C) {
    return C == ' ' || C == '\t' || C == '\n' || C == '\r';
}

// Reads the whole of Text, as far as a cursor at its end is concerned.
Walk walk(std::string_view Text) {
    Walk result;
    result.frames.emplace_back();
    const std::size_t n = Text.size();
    // a quote, backquote or comma (or the # of a vector) before the next datum
    std::optional<std::size_t> prefix;
    bool quote = false;
    bool unquote = false;
    const auto data = [&] { return !unquote && (quote || result.frames.back().data); };
    const auto finished = [&] {
        prefix.reset();
        quote = false;
        unquote = false;
    };
    std::size_t i = 0;
    while (i < n) {
        const char c = Text[i];
        const char next = i + 1 < n ? Text[i + 1] : '\0';
        if (isSpace(c)) {
            ++i;
        } else if (c == ';') {
            const auto newline = Text.find('\n', i);
            if (newline == std::string_view::npos) {
                result.inside = true;
                break;
            }
            i = newline + 1;
        } else if (c == '#' && next == '|') {
            const auto close = Text.find("|#", i + 2);
            if (close == std::string_view::npos) {
                result.inside = true;
                break;
            }
            i = close + 2;
        } else if (c == '#' && next == ';') {
            i += 2;  // the datum it comments out is read like any other
        } else if (c == '"') {
            const std::size_t opened = i;
            for (++i; i < n && Text[i] != '"'; ++i) {
                if (Text[i] == '\\') {
                    ++i;
                }
            }
            if (i >= n) {
                result.inside = true;
                break;
            }
            ++i;
            result.frames.back().items.push_back({prefix.value_or(opened), i});
            finished();
        } else if (c == '\'' || c == '`' || c == ',') {
            prefix = prefix.value_or(i);
            quote = c != ',';
            unquote = c == ',';
            i += c == ',' && next == '@' ? 2 : 1;
        } else if (c == '#' && next == '(') {
            prefix = prefix.value_or(i);  // a vector
            ++i;
        } else if (c == '(') {
            result.frames.push_back({prefix.value_or(i), i, data(), {}});
            finished();
            ++i;
        } else if (c == ')') {
            if (result.frames.size() > 1) {
                const std::size_t start = result.frames.back().start;
                result.frames.pop_back();
                result.frames.back().items.push_back({start, i + 1});
            }
            finished();
            ++i;
        } else {
            const std::size_t begin = i;
            if (c == '#' && next == '\\') {
                i += 3;  // the character after #\ is never a delimiter
            }
            while (i < n && !isSpace(Text[i]) && Text[i] != '(' && Text[i] != ')' &&
                   Text[i] != '"' && Text[i] != ';') {
                ++i;
            }
            const Span atom{prefix.value_or(begin), std::min(i, n)};
            if (i >= n) {
                result.current = atom;
                result.quoted = data();
                return result;
            }
            result.frames.back().items.push_back(atom);
            finished();
        }
    }
    result.quoted = data();
    return result;
}

std::string_view textOf(std::string_view Text, Span Where) {
    return Text.substr(Where.begin, Where.end - Where.begin);
}

bool isList(std::string_view Datum) {
    const auto open = Datum.find_first_not_of("'`,@#");
    return open != std::string_view::npos && Datum[open] == '(';
}

bool isSymbol(std::string_view Datum) {
    return !Datum.empty() && !std::string_view("('`,#\"").contains(Datum.front());
}

// The elements of a list which is closed.
std::vector<std::string_view> elements(std::string_view List) {
    std::vector<std::string_view> found;
    if (!isList(List) || List.back() != ')') {
        return found;
    }
    const std::string_view inner =
        List.substr(List.find('(') + 1, List.size() - List.find('(') - 2);
    const Walk inside = walk(inner);
    for (const Span item : inside.frames.front().items) {
        found.push_back(textOf(inner, item));
    }
    if (inside.current) {
        found.push_back(textOf(inner, *inside.current));
    }
    return found;
}

}  // namespace

std::optional<SelfNames> selfNamesAt(std::string_view Text, std::size_t Offset) {
    const auto all = definitions(Text);
    const auto found = std::ranges::find_if(all, [&](const Definition& D) {
        return D.nameOffset <= Offset && Offset <= D.nameOffset + D.name.size();
    });
    if (found == all.end() || !found->form.closed) {
        return std::nullopt;
    }
    const std::string_view name = found->name;
    const std::string_view form =
        Text.substr(found->form.begin, found->form.end - found->form.begin);
    const bool typed = !found->head.starts_with("define");  // name:type is the name
    const auto delimits = [](char C) {
        return isSpace(C) || std::string_view("()\"';`,@").contains(C);
    };
    // localsAt counts the name in (define (name args) ...) as one
    const std::ptrdiff_t own = Text[found->nameOffset - 1] == '(' ? 1 : 0;
    SelfNames result{name, {found->nameOffset}};
    const std::size_t first = found->nameOffset - found->form.begin + name.size();
    for (auto at = form.find(name, first); at != std::string_view::npos;
         at = form.find(name, at + 1)) {
        const std::size_t end = at + name.size();
        if (!delimits(form[at - 1]) ||
            (end < form.size() && !delimits(form[end]) && !(typed && form[end] == ':'))) {
            continue;  // part of a longer name
        }
        const Walk here = walk(form.substr(0, end));
        if (here.inside || !here.current) {
            continue;  // in a string or a comment
        }
        if (std::ranges::count(localsAt(form, end), name) > own) {
            return std::nullopt;
        }
        if (here.quoted) {
            const auto call = callAt(form, end);
            if (!call || !call->head.starts_with("callback") || call->argument != 1 ||
                form[at - 1] != '\'') {
                continue;
            }
        }
        result.offsets.push_back(found->form.begin + at);
    }
    return result;
}

std::optional<Call> callAt(std::string_view Text, std::size_t Offset) {
    Text = Text.substr(0, std::min(Offset, Text.size()));
    const Walk found = walk(Text);
    if (found.inside) {
        return std::nullopt;
    }
    for (std::size_t k = found.frames.size() - 1; k > 0; --k) {
        const Frame& frame = found.frames[k];
        if (frame.data) {
            continue;
        }
        if (frame.items.empty()) {
            return std::nullopt;  // in its head
        }
        Call call;
        call.begin = frame.open;
        if (const auto head = textOf(Text, frame.items.front()); isSymbol(head)) {
            call.head = head;
        }
        call.argument = frame.items.size() - 1;
        for (std::size_t item = 1; item < frame.items.size(); ++item) {
            call.before.push_back(textOf(Text, frame.items[item]));
        }
        call.quoted = found.quoted;
        return call;
    }
    return std::nullopt;
}

std::vector<std::string_view> localsAt(std::string_view Text, std::size_t Offset) {
    Text = Text.substr(0, std::min(Offset, Text.size()));
    const Walk found = walk(Text);
    std::vector<std::string_view> names;
    const auto name = [&](std::string_view Datum) {
        if (!isSymbol(Datum) || Datum == ".") {
            return;
        }
        const auto colon = Datum.find(':');
        names.push_back(colon == 0 ? Datum : Datum.substr(0, colon));
    };
    // a binding is a name, or a list which starts with one
    const auto binding = [&](std::string_view Datum) {
        if (isList(Datum)) {
            if (const auto parts = elements(Datum); !parts.empty()) {
                name(parts.front());
            }
        } else {
            name(Datum);
        }
    };
    const auto each = [&](std::string_view List, const auto& Take) {
        for (const auto part : elements(List)) {
            Take(part);
        }
    };
    for (std::size_t k = found.frames.size() - 1; k > 0; --k) {
        const Frame& frame = found.frames[k];
        if (frame.data || frame.items.size() < 2) {
            continue;
        }
        const auto item = [&](std::size_t I) {
            return I < frame.items.size() ? textOf(Text, frame.items[I]) : std::string_view();
        };
        const std::string_view head = item(0);
        if (head == "lambda" || head == "lambda*" || head.starts_with("define")) {
            if (isList(item(1))) {
                each(item(1), binding);
            } else if (head.starts_with("lambda")) {
                name(item(1));
            }
        } else if (head == "let" || head == "let*" || head == "letrec" || head == "letrec*" ||
                   head == "letz" || head == "do") {
            const bool named = !isList(item(1));
            if (named) {
                name(item(1));
            }
            each(item(named ? 2 : 1), binding);
        } else if (head == "dotimes" || head == "doloop") {
            binding(item(1));
        }
    }
    return names;
}

Outline outline(std::string_view Text) {
    struct Frame {
        std::optional<std::size_t> call;  // which of the calls it is, if it is code
        std::size_t items = 0;
        bool quoted = false;  // the list a quote is of
        bool muted = false;   // commented out
    };
    Outline result;
    std::vector<Frame> frames(1);
    std::optional<Outline::Quoted> data;  // the quoted list being read
    bool whole = true;                    // with nothing in it unquoted
    bool quoteNext = false;
    bool muteNext = false;
    const auto muted = [&] { return frames.back().muted || muteNext; };
    const auto datumEnded = [&] {
        ++frames.back().items;
        quoteNext = false;
        muteNext = false;
    };
    const std::size_t n = Text.size();
    for (std::size_t i = 0; i < n;) {
        const char c = Text[i];
        const char next = i + 1 < n ? Text[i + 1] : '\0';
        if (isSpace(c)) {
            ++i;
        } else if (c == ';') {
            i = std::min(Text.find('\n', i), n);
        } else if (c == '#' && next == '|') {
            const auto close = Text.find("|#", i + 2);
            i = close == std::string_view::npos ? n : close + 2;
        } else if (c == '#' && next == ';') {
            muteNext = true;
            i += 2;
        } else if (c == '\'' || c == '`') {
            quoteNext = true;
            ++i;
        } else if (c == ',') {
            whole = false;
            i += next == '@' ? 2 : 1;
        } else if (c == '(' || (c == '#' && next == '(')) {
            Frame frame;
            frame.muted = muted();
            if (!frame.muted && !data) {
                if (quoteNext || c == '#') {
                    data = Outline::Quoted{i, {}};
                    whole = true;
                    frame.quoted = true;
                } else {
                    frame.call = result.calls.size();
                    result.calls.push_back({i, n, {}, {}, result.atoms.size(), 0});
                }
            }
            quoteNext = false;
            muteNext = false;
            frames.push_back(frame);
            i += c == '#' ? 2 : 1;
        } else if (c == ')') {
            ++i;
            if (frames.size() == 1) {
                continue;
            }
            const Frame frame = frames.back();
            frames.pop_back();
            if (frame.call) {
                result.calls[*frame.call].end = i;
                result.calls[*frame.call].endAtom = result.atoms.size();
            }
            if (frame.quoted) {
                if (whole && !data->atoms.empty()) {
                    result.quoted.push_back(std::move(*data));
                }
                data.reset();
            }
            datumEnded();
        } else {
            const std::size_t begin = i;
            if (c == '"') {
                for (++i; i < n && Text[i] != '"'; ++i) {
                    i += Text[i] == '\\' ? 1 : 0;
                }
                i = std::min(i + 1, n);
            } else {
                i += c == '#' && next == '\\' ? 3 : 1;  // the character after #\ is no delimiter
                while (i < n && !isSpace(Text[i]) && !std::string_view("()\";").contains(Text[i])) {
                    ++i;
                }
                i = std::min(i, n);
            }
            const std::string_view atom = Text.substr(begin, i - begin);
            const Frame& in = frames.back();
            if (!muted()) {
                result.atoms.push_back(atom);
            }
            if (muted()) {
                // it says nothing
            } else if (data) {
                data->atoms.push_back(atom);
            } else {
                if (in.call && in.items == 0 && !quoteNext && isSymbol(atom)) {
                    result.calls[*in.call].head = atom;
                } else if (in.call && in.items == 1 && isSymbol(atom)) {
                    result.calls[*in.call].first = atom;
                }
                if (quoteNext) {
                    result.quoted.push_back({begin, {atom}});
                }
            }
            datumEnded();
        }
    }
    return result;
}

}  // namespace extemp::forms
