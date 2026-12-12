#pragma once

// Which parts of the open buffers are running, for the language server to show
// as they do: the name of each callback and pattern which is going, an instant
// each time one happens, and the steps of a pattern and the calls of play which
// are sounding. The
// extempore says what is about to happen (nrepl::Event); this keeps it until
// its time and finds the code it was written as.
//
// It reads no clock and has no thread: the caller says what time it is and asks
// when to come back.

#include "FormFinder.h"

#include <chrono>
#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace extemp {

class RunningCode {
  public:
    using Clock = std::chrono::steady_clock;
    using Time = Clock::time_point;

    // A name is struck for this long when its event happens, if there are no
    // steps in the buffers to light, or less for a note which is over sooner.
    static constexpr std::chrono::milliseconds STRUCK{90};
    // A step is lit for this much of its note, so that the same step twice in a
    // row is seen to be two, but for no less than LEAST: an editor draws thirty
    // frames or so a second.
    static constexpr double SOUNDING = 0.8;
    static constexpr std::chrono::milliseconds LEAST{60};
    // A name runs while it has an event to come: a temporal recursion always
    // has. A pattern's are only known of a moment ahead, so it runs on until
    // this long after the last, or as long as it last went between two, up to
    // the second of these.
    static constexpr std::chrono::milliseconds GRACE{1000};
    static constexpr std::chrono::milliseconds LONGEST_GRACE{8000};

    // A sequence's atoms with a space between them, and the number of one.
    using Step = std::pair<std::string, std::int64_t>;

    void buffer(const std::string& Uri, std::string Text);
    void closed(const std::string& Uri);

    // The form at [Begin, End) of a buffer has been evaluated: of several
    // definitions of a name, or calls which start a pattern of the same name,
    // the one which is running.
    void evaluated(const std::string& Uri, std::size_t Begin, std::size_t End);

    // Name is to happen at At, from these steps of a pattern if it was one.
    // With no name, it is a note: the one step is the call which plays it.
    void hear(std::string Name, Time At, std::chrono::duration<double> Lasts,
              std::vector<Step> Steps);

    // Whether what is shown has changed by Now, and if it is only in what is
    // lit for an instant.
    enum class Change : std::uint8_t { None, Instant, Names };
    Change advance(Time Now);
    // When it will next.
    std::optional<Time> next() const;

    struct Mark {
        enum class Kind : std::uint8_t { Running, Struck, Step };
        std::size_t begin = 0;
        std::size_t end = 0;
        Kind kind = Kind::Running;
        bool operator==(const Mark&) const = default;
    };
    // In order, no two overlapping. Names alone unless Instants.
    std::vector<Mark> marks(const std::string& Uri, bool Instants) const;

    void forget();

  private:
    struct Buffer {
        std::string text;
        forms::Outline outline;  // of text
        std::vector<forms::Definition> definitions;
        std::multimap<std::string, std::size_t, std::less<>> quoted;  // by normalised atoms
    };
    // A call in a buffer, by where it begins. Edits before it move it.
    struct Place {
        std::string uri;
        std::size_t begin = 0;
        bool operator==(const Place&) const = default;
    };
    struct Found {
        const std::string* uri = nullptr;
        const Buffer* buffer = nullptr;
        std::size_t begin = 0;
        std::size_t end = 0;
        std::string_view name;  // as it is written there
    };
    struct Event {
        std::string name;
        std::chrono::duration<double> lasts{};
        std::vector<Step> steps;
    };
    struct Lit {
        std::string name;
        std::vector<Step> steps;
        Time until;
    };
    struct Named {
        bool running = false;
        std::size_t coming = 0;      // how many events it has to come
        std::optional<Time> last;    // when it last happened,
        Time until;                  // and how long after that it runs
        std::optional<Place> place;  // which of its calls it is
    };

    std::map<std::string, Buffer, std::less<>> m_buffers;
    std::multimap<Time, Event> m_coming;
    std::vector<Lit> m_lit;
    std::map<std::string, Named, std::less<>> m_names;      // what has run
    std::map<std::string, Place, std::less<>> m_evaluated;  // name -> its call
    std::map<std::string, Place, std::less<>> m_defined;    // name -> its definition

    bool written(const Event& Of) const;
    static std::vector<std::string_view> notesIn(const Buffer& In, const std::string& Call);
    // The definition of Name which was last evaluated, or else the last there is.
    std::optional<Found> definitionOf(std::string_view Name) const;
    // Whether what is at an offset is in a definition, and that one.
    bool defines(const Buffer& In, std::size_t At) const;
    std::vector<Found> callsOf(std::string_view Name) const;
    std::optional<Found> find(const std::string& Name) const;
    std::optional<Found> bestCall(const std::string& Name, const std::vector<Step>& Steps) const;
    static std::size_t stepsIn(const Found& Call, const std::vector<Step>& Steps);
};

}  // namespace extemp
