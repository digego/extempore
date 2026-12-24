#pragma once

#include <functional>

namespace extemp {

class SchemeProcess;

namespace jit {

// Call Work, and return once it has finished. LLVM can take most of a second
// over one compile, so in a session it works on a thread of its own, and
// Process (whose task thread this is) runs the callbacks which come due while
// it waits. When they couldn't run anyway, Work runs on the calling thread.
//
// Work mustn't touch Scheme. What it logs and what it throws come back to the
// caller.
void offThread(SchemeProcess& Process, const std::function<void()>& Work);

}  // namespace jit
}  // namespace extemp
