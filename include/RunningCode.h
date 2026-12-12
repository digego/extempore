#pragma once

// Which parts of the open buffers are running, for the language server to show
// as they do: the name of each callback and pattern which is going, an instant
// each time one happens, the steps of a pattern and the calls of play which
// are sounding, and a form as it is evaluated. The extempore says what is about
// to happen (nrepl::Event); this keeps it until it is over and finds the code
// it was written as.
//
// Each thing it hears of is a light, with a time to come on and a time to go
// off, and what is shown is whatever is lit at the time it was last given. It
// reads no clock and has no thread: the caller says what time it is and asks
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
    // A name runs from when it is first heard of until a while after the last
    // of its events: this long, or as long as it last went between two, up to
    // the second of these. A temporal recursion is heard of a callback ahead,
    // and a pattern's notes only a moment ahead.
    static constexpr std::chrono::milliseconds GRACE{1000};
    static constexpr std::chrono::milliseconds LONGEST_GRACE{8000};
    // A form is lit for this long when it is evaluated.
    static constexpr std::chrono::milliseconds FLASH{150};

    // A sequence's atoms with a space between them, and the number of one.
    using Step = std::pair<std::string, std::int64_t>;

    // Whether to show what is lit for an instant (a name as it is struck, a
    // step, a note, a form as it is evaluated) as well as which names are
    // running. An editor which is slow to draw is better without.
    void showInstants(bool Show) {
        m_instants = Show;
    }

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

    // What is at [Begin, End) of a buffer has been sent to be evaluated, or
    // has just been by someone else: it is lit until Until.
    void flash(const std::string& Uri, std::size_t Begin, std::size_t End, Time Until);

    // The time is Now. Returns whether what is shown, in any buffer, is other
    // than it was the last time.
    bool advance(Time Now);
    // When it will next be.
    std::optional<Time> next() const;

    struct Mark {
        enum class Kind : std::uint8_t { Running, Struck, Step, Evaluated };
        std::size_t begin = 0;
        std::size_t end = 0;
        Kind kind = Kind::Running;
        bool operator==(const Mark&) const = default;
    };
    // What is shown at the time advance was last given: in order, no two
    // overlapping and none over the end of a line.
    std::vector<Mark> marks(const std::string& Uri) const;

    void forget();

  private:
    struct Buffer {
        std::string text;
        forms::Outline outline;  // of text
        std::vector<forms::Definition> definitions;
        std::multimap<std::string, std::size_t, std::less<>> quoted;  // by normalised atoms
        std::vector<Mark> shown;  // its marks, as advance last found them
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
    // Something which happens: a callback, a note of a pattern, or (with no
    // name) a note which a call plays, whose one step is the call.
    struct Light {
        std::string name;
        std::vector<Step> steps;
        Time from;
        Time sounds;  // when its steps, or its call, go dark
        Time struck;  // when its name does, if it has no steps in the buffers
    };
    struct Flash {
        Place at;
        std::size_t length = 0;
        Time until;
    };
    struct Named {
        std::optional<Time> last;    // when it last happens, of what has been heard,
        Time until;                  // and when it stops running if no more is
        std::optional<Place> place;  // which of its calls it is
    };

    bool m_instants = true;
    Time m_now;
    std::map<std::string, Buffer, std::less<>> m_buffers;
    std::vector<Light> m_lights;
    std::vector<Flash> m_flashes;
    std::map<std::string, Named, std::less<>> m_names;      // what has run
    std::map<std::string, Place, std::less<>> m_evaluated;  // name -> its call
    std::map<std::string, Place, std::less<>> m_defined;    // name -> its definition

    bool written(const Light& Of) const;
    // When a light goes off: as its steps if they are written, or as its name.
    Time off(const Light& Of) const;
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
