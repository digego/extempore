#include "CompileThread.h"

#include "Log.h"
#include "SchemeProcess.h"

#include "llvm/ADT/Twine.h"
#include "llvm/Support/Threading.h"
#include "llvm/Support/thread.h"

#include <atomic>
#include <condition_variable>
#include <deque>
#include <exception>
#include <mutex>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace extemp::jit {

namespace {

// LLVM recurses, and the default for a thread is half a megabyte on macOS.
constexpr unsigned kStackSize = 8U * 1024 * 1024;

struct Job {
    const std::function<void()>* work;
    std::atomic<bool>* done;
    SchemeProcess* process;  // which is waiting for it
};

// Started by the first job, and never stopped: a session ends with _Exit.
class CompileThread {
    std::mutex m_mutex;
    std::condition_variable m_posted;
    std::deque<Job> m_jobs;

  public:
    CompileThread() {
        llvm::thread(std::optional<unsigned>(kStackSize), [this] { run(); }).detach();
    }

    void post(const Job& Next) {
        {
            const std::lock_guard<std::mutex> lock(m_mutex);
            m_jobs.push_back(Next);
        }
        m_posted.notify_one();
    }

  private:
    Job next() {
        std::unique_lock<std::mutex> lock(m_mutex);
        m_posted.wait(lock, [this] { return !m_jobs.empty(); });
        const Job job = m_jobs.front();
        m_jobs.pop_front();
        return job;
    }

    [[noreturn]] void run() {
        llvm::set_thread_name("compile");
        // on Linux a thread starts with the priority of the one which made it
        llvm::set_thread_priority(llvm::ThreadPriority::Default);
        while (true) {
            const Job job = next();
            (*job.work)();
            job.done->store(true);  // work and done can be gone from here on
            job.process->wake();
        }
    }
};

struct Line {
    log::Level level;
    std::string text;
};

void keepLine(void* Lines, log::Level Level, std::string_view Text) {
    static_cast<std::vector<Line>*>(Lines)->push_back({Level, std::string(Text)});
}

}  // namespace

void offThread(SchemeProcess& Process, const std::function<void()>& Work) {
    if (!Process.canInterleave()) {
        Work();
        return;
    }
    static auto* thread = new CompileThread;
    std::vector<Line> logged;
    std::exception_ptr thrown;
    std::atomic<bool> done{false};
    const std::function<void()> work = [&] {
        const log::ScopedForward forward(keepLine, &logged);
        try {
            Work();
        } catch (...) {
            thrown = std::current_exception();
        }
    };
    thread->post({&work, &done, &Process});
    Process.serveUntil(done);
    for (const auto& line : logged) {
        log::forward(line.level, line.text);
    }
    if (thrown) {
        std::rethrow_exception(thrown);
    }
}

}  // namespace extemp::jit
