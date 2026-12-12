#include "RunningCode.h"

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <iterator>

namespace extemp {

namespace {

// More than this is a piece gone wrong, or a time which is never coming.
constexpr std::size_t MAX_COMING = 4096;

std::optional<double> number(const std::string& Atom) {
    char* end = nullptr;
    const double value = std::strtod(Atom.c_str(), &end);
    if (end == Atom.c_str()) {
        return std::nullopt;
    }
    if (*end == '/') {
        const char* below = end + 1;
        const double divisor = std::strtod(below, &end);
        if (end == below || *end != '\0' || divisor == 0.0) {
            return std::nullopt;
        }
        return value / divisor;
    }
    return *end == '\0' ? std::optional(value) : std::nullopt;
}

// An atom as it is compared: a number needn't be written as Scheme writes it.
std::string normalised(std::string_view Atom) {
    std::string atom(Atom);
    if (const auto value = number(atom)) {
        char written[32];
        std::snprintf(written, sizeof(written), "%.5g", *value);
        return written;
    }
    return atom;
}

std::string normalisedAll(std::string_view Literal) {
    std::string all;
    for (std::size_t start = 0; start <= Literal.size();) {
        const std::size_t end = std::min(Literal.find(' ', start), Literal.size());
        all += (start == 0 ? "" : " ") + normalised(Literal.substr(start, end - start));
        start = end + 1;
    }
    return all;
}

// The part of an atom which is a step: <c3 and b>*2 are c3 and b.
std::string_view stepOf(std::string_view Atom) {
    const auto begin = Atom.find_first_not_of('<');
    if (begin == std::string_view::npos) {
        return Atom;
    }
    return Atom.substr(begin, Atom.find('>', begin) - begin);
}

// What a call would start, if it is one which starts something: (d1 ...) may
// play d1, and (:> name ...) and (play-pattern 'name ...) play name.
std::string_view startedBy(const forms::Outline::Call& Call) {
    return Call.head == ":>" || Call.head == "play-pattern" ? Call.first : Call.head;
}

}  // namespace

void RunningCode::buffer(const std::string& Uri, std::string Text) {
    Buffer& buffer = m_buffers[Uri];
    // the one stretch which is different: places after it move with the text
    const std::string& old = buffer.text;
    const std::size_t shorter = std::min(old.size(), Text.size());
    std::size_t before = 0;
    while (before < shorter && old[before] == Text[before]) {
        ++before;
    }
    std::size_t after = 0;
    while (after < shorter - before &&
           old[old.size() - 1 - after] == Text[Text.size() - 1 - after]) {
        ++after;
    }
    const std::size_t changedTo = old.size() - after;
    const std::size_t grownBy = Text.size() - old.size();  // wraps if it shrank, and back
    const auto move = [&](Place& At) {
        if (At.uri == Uri && At.begin >= before && At.begin >= changedTo) {
            At.begin += grownBy;
        }
    };
    for (auto& entry : m_evaluated) {
        move(entry.second);
    }
    for (auto& entry : m_defined) {
        move(entry.second);
    }
    for (auto& entry : m_names) {
        if (entry.second.place) {
            move(*entry.second.place);
        }
    }
    buffer.text = std::move(Text);
    buffer.outline = forms::outline(buffer.text);
    buffer.definitions = forms::definitions(buffer.text);
    buffer.quoted.clear();
    for (std::size_t i = 0; i < buffer.outline.quoted.size(); ++i) {
        std::string atoms;
        for (const std::string_view atom : buffer.outline.quoted[i].atoms) {
            atoms += (atoms.empty() ? "" : " ") + normalised(atom);
        }
        buffer.quoted.emplace(std::move(atoms), i);
    }
}

void RunningCode::closed(const std::string& Uri) {
    m_buffers.erase(Uri);
}

void RunningCode::evaluated(const std::string& Uri, std::size_t Begin, std::size_t End) {
    const auto found = m_buffers.find(Uri);
    if (found == m_buffers.end()) {
        return;
    }
    for (const auto& definition : found->second.definitions) {
        if (definition.form.begin >= Begin && definition.form.end <= End) {
            m_defined.insert_or_assign(std::string(definition.name),
                                       Place{Uri, definition.form.begin});
            return;  // what it calls hasn't been
        }
    }
    for (const auto& call : found->second.outline.calls) {
        if (const auto name = startedBy(call);
            call.begin >= Begin && call.end <= End && !name.empty()) {
            m_evaluated.insert_or_assign(std::string(name), Place{Uri, call.begin});
        }
    }
}

void RunningCode::hear(std::string Name, Time At, std::chrono::duration<double> Lasts,
                       std::vector<Step> Steps) {
    if (m_coming.size() >= MAX_COMING) {
        return;
    }
    for (Step& step : Steps) {
        step.first = normalisedAll(step.first);
    }
    std::ranges::sort(Steps);
    const auto repeated = std::ranges::unique(Steps);
    Steps.erase(repeated.begin(), repeated.end());
    if (!Name.empty()) {
        ++m_names[Name].coming;
    }
    m_coming.emplace(At, Event{std::move(Name), Lasts, std::move(Steps)});
}

RunningCode::Change RunningCode::advance(Time Now) {
    Change change = Change::None;
    const auto changed = [&](Change To) { change = std::max(change, To); };
    while (!m_coming.empty() && m_coming.begin()->first <= Now) {
        const Time at = m_coming.begin()->first;
        Event event = std::move(m_coming.begin()->second);
        m_coming.erase(m_coming.begin());

        const auto lasts = std::chrono::duration_cast<Clock::duration>(event.lasts);
        if (!event.name.empty()) {
            Named& name = m_names[event.name];
            --name.coming;
            if (name.last != at) {
                const Clock::duration between = name.last ? at - *name.last : GRACE;
                name.until =
                    at + lasts + std::clamp<Clock::duration>(between, GRACE, LONGEST_GRACE);
                name.last = at;
            }
            std::optional<Place> place = name.place;
            if (event.steps.empty()) {
                // with nothing to go by, it is the last call's
                if (const auto last = m_evaluated.find(event.name); last != m_evaluated.end()) {
                    place = last->second;
                }
            } else if (const auto call = bestCall(event.name, event.steps)) {
                place = Place{*call->uri, call->begin};
            }
            if (place != name.place) {
                name.place = place;
                changed(Change::Names);
            }
        }
        // a sequence which is being rewritten has no steps to light
        if (!written(event)) {
            if (event.name.empty()) {
                continue;
            }
            event.steps.clear();
        }
        Clock::duration lit = STRUCK;
        if (!event.steps.empty()) {
            lit = std::max<Clock::duration>(
                LEAST, std::chrono::duration_cast<Clock::duration>(event.lasts * SOUNDING));
        } else if (lasts > Clock::duration::zero()) {
            lit = std::clamp<Clock::duration>(lasts * 6 / 10, LEAST, STRUCK);
        }
        changed(Change::Instant);
        if (at + lit > Now) {
            m_lit.push_back({std::move(event.name), std::move(event.steps), at + lit});
        }
    }
    if (std::erase_if(m_lit, [&](const Lit& L) { return L.until <= Now; })) {
        changed(Change::Instant);
    }
    for (auto& entry : m_names) {
        Named& name = entry.second;
        const bool running = name.coming > 0 || name.until > Now;
        if (running != name.running) {
            name.running = running;
            changed(Change::Names);
        }
    }
    return change;
}

std::optional<RunningCode::Time> RunningCode::next() const {
    std::optional<Time> soonest;
    const auto consider = [&](Time At) { soonest = soonest ? std::min(*soonest, At) : At; };
    if (!m_coming.empty()) {
        consider(m_coming.begin()->first);
    }
    for (const Lit& lit : m_lit) {
        consider(lit.until);
    }
    for (const auto& entry : m_names) {
        if (entry.second.running && entry.second.coming == 0) {
            consider(entry.second.until);
        }
    }
    return soonest;
}

// Whether a buffer has any of what an event came from.
bool RunningCode::written(const Event& Of) const {
    return std::ranges::any_of(Of.steps, [&](const Step& S) {
        return std::ranges::any_of(m_buffers, [&](const auto& Entry) {
            return Of.name.empty() ? !notesIn(Entry.second, S.first).empty()
                                   : Entry.second.quoted.contains(S.first);
        });
    });
}

// The heads of the calls which are written with these atoms.
std::vector<std::string_view> RunningCode::notesIn(const Buffer& In, const std::string& Call) {
    const std::string_view head = std::string_view(Call).substr(0, Call.find(' '));
    const auto length = std::size_t(std::ranges::count(Call, ' ')) + 1;
    std::vector<std::string_view> heads;
    for (const auto& call : In.outline.calls) {
        if (call.head != head || call.endAtom != call.firstAtom + length) {
            continue;
        }
        std::string atoms;
        for (std::size_t i = call.firstAtom; i < call.endAtom; ++i) {
            atoms += (atoms.empty() ? "" : " ") + normalised(In.outline.atoms[i]);
        }
        if (atoms == Call) {
            heads.push_back(call.head);
        }
    }
    return heads;
}

std::optional<RunningCode::Found> RunningCode::definitionOf(std::string_view Name) const {
    const auto evaluated = m_defined.find(Name);
    std::optional<Found> last;
    for (const auto& [uri, buffer] : m_buffers) {
        for (const auto& definition : buffer.definitions) {
            if (definition.name != Name) {
                continue;
            }
            last =
                Found{&uri, &buffer, definition.form.begin, definition.form.end, definition.name};
            if (evaluated != m_defined.end() && evaluated->second.uri == uri &&
                evaluated->second.begin == definition.form.begin) {
                return last;
            }
        }
    }
    return last;
}

bool RunningCode::defines(const Buffer& In, std::size_t At) const {
    return std::ranges::any_of(In.definitions, [&](const auto& D) {
        if (At < D.form.begin || At >= D.form.end) {
            return false;
        }
        const auto current = definitionOf(D.name);
        return current && current->buffer == &In && current->begin == D.form.begin;
    });
}

std::vector<RunningCode::Found> RunningCode::callsOf(std::string_view Name) const {
    std::vector<Found> found;
    for (const auto& [uri, buffer] : m_buffers) {
        for (const auto& call : buffer.outline.calls) {
            if (const auto name = startedBy(call); name == Name) {
                found.push_back({&uri, &buffer, call.begin, call.end, name});
            }
        }
    }
    return found;
}

// How many of an event's sequences are written in a call.
std::size_t RunningCode::stepsIn(const Found& Call, const std::vector<Step>& Steps) {
    return std::size_t(std::ranges::count_if(Steps, [&](const Step& S) {
        const auto [first, last] = Call.buffer->quoted.equal_range(S.first);
        return std::any_of(first, last, [&](const auto& Entry) {
            const std::size_t at = Call.buffer->outline.quoted[Entry.second].begin;
            return at >= Call.begin && at < Call.end;
        });
    }));
}

// A set has several calls of d1, for the stages of a piece. The one an event
// came from is the one its steps are written in, and of those the last which
// was evaluated.
std::optional<RunningCode::Found> RunningCode::bestCall(const std::string& Name,
                                                        const std::vector<Step>& Steps) const {
    const auto isAt = [](const Found& Call, const std::optional<Place>& At) {
        return At && *Call.uri == At->uri && Call.begin == At->begin;
    };
    const auto evaluated = m_evaluated.find(Name);
    const auto running = m_names.find(Name);
    const std::optional<Place> last =
        evaluated != m_evaluated.end() ? std::optional(evaluated->second) : std::nullopt;
    const std::optional<Place> shown =
        running != m_names.end() ? running->second.place : std::nullopt;
    std::optional<Found> best;
    std::pair<std::size_t, int> bestScore{0, 0};
    for (const Found& call : callsOf(Name)) {
        const std::pair score{stepsIn(call, Steps), isAt(call, last)    ? 2
                                                    : isAt(call, shown) ? 1
                                                                        : 0};
        if (score.first > 0 && (!best || score > bestScore)) {
            best = call;
            bestScore = score;
        }
    }
    return best;
}

// Where Name is written: its definition, or the call which started it.
std::optional<RunningCode::Found> RunningCode::find(const std::string& Name) const {
    if (const auto definition = definitionOf(Name)) {
        return definition;
    }
    const auto calls = callsOf(Name);
    const auto at = [&](const Place& Where) -> std::optional<Found> {
        const auto found = std::ranges::find_if(calls, [&](const Found& Call) {
            return *Call.uri == Where.uri && Call.begin == Where.begin;
        });
        return found == calls.end() ? std::nullopt : std::optional(*found);
    };
    const auto running = m_names.find(Name);
    if (const auto place = running != m_names.end() ? running->second.place : std::nullopt) {
        if (const auto call = at(*place)) {
            return call;
        }
    }
    if (const auto evaluated = m_evaluated.find(Name); evaluated != m_evaluated.end()) {
        if (const auto call = at(evaluated->second)) {
            return call;
        }
    }
    // one of several, and nothing to say which, is better not shown
    return calls.size() == 1 ? std::optional(calls.front()) : std::nullopt;
}

std::vector<RunningCode::Mark> RunningCode::marks(const std::string& Uri, bool Instants) const {
    std::vector<Mark> marks;
    const auto found = m_buffers.find(Uri);
    if (found == m_buffers.end()) {
        return marks;
    }
    const Buffer& buffer = found->second;
    const auto add = [&](std::string_view At, Mark::Kind Kind) {
        const auto begin = std::size_t(At.data() - buffer.text.data());
        marks.push_back({begin, begin + At.size(), Kind});
    };
    for (const auto& [name, state] : m_names) {
        const auto at = state.running ? find(name) : std::nullopt;
        if (at && at->buffer == &buffer) {
            const bool struck = Instants && std::ranges::any_of(m_lit, [&](const Lit& L) {
                                    return L.steps.empty() && L.name == name;
                                });
            add(at->name, struck ? Mark::Kind::Struck : Mark::Kind::Running);
        }
    }
    for (const Lit& lit : m_lit) {
        if (!Instants || lit.steps.empty()) {
            continue;
        }
        if (lit.name.empty()) {
            for (const std::string_view head : notesIn(buffer, lit.steps.front().first)) {
                if (defines(buffer, std::size_t(head.data() - buffer.text.data()))) {
                    add(head, Mark::Kind::Step);
                }
            }
            continue;
        }
        const auto call = find(lit.name);
        for (const auto& [literal, atom] : lit.steps) {
            // in the call itself, or else where a definition gives it a name:
            // (define chords '(...))
            const bool inCall = call && stepsIn(*call, {{literal, atom}}) > 0;
            const auto itsOwn = [&](std::size_t At) {
                return inCall ? call->buffer == &buffer && At >= call->begin && At < call->end
                              : defines(buffer, At);
            };
            const auto [first, last] = buffer.quoted.equal_range(literal);
            for (auto entry = first; entry != last; ++entry) {
                const auto& quoted = buffer.outline.quoted[entry->second];
                if (atom >= 0 && std::size_t(atom) < quoted.atoms.size() && itsOwn(quoted.begin)) {
                    add(stepOf(quoted.atoms[std::size_t(atom)]), Mark::Kind::Step);
                }
            }
        }
    }
    std::ranges::sort(marks, [](const Mark& A, const Mark& B) {
        return A.begin != B.begin ? A.begin < B.begin : A.kind > B.kind;
    });
    std::vector<Mark> apart;
    for (const Mark& mark : marks) {
        if (mark.end > mark.begin && (apart.empty() || mark.begin >= apart.back().end)) {
            apart.push_back(mark);
        }
    }
    return apart;
}

void RunningCode::forget() {
    m_coming.clear();
    m_lit.clear();
    m_names.clear();
    m_evaluated.clear();
    m_defined.clear();
}

}  // namespace extemp
