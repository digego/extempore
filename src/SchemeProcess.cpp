/*
 * Copyright (c) 2011, Andrew Sorensen
 *
 * All rights reserved.
 *
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice,
 *    this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice,
 *    this list of conditions and the following disclaimer in the documentation
 *    and/or other materials provided with the distribution.
 *
 * Neither the name of the authors nor other contributors may be used to endorse
 * or promote products derived from this software without specific prior written
 * permission.
 *
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE
 * LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
 * POSSIBILITY OF SUCH DAMAGE.
 *
 */

#include "Log.h"
#include "TaskScheduler.h"
#include "SchemeProcess.h"
#include "HangReport.h"
#include "SchemeFFI.h"
#include "SchemeFFIRegistry.h"
#include "ext/UdpSocket.h"
#include "ExtemporeVersion.h"
#include "AudioDevice.h"
#include "NreplServer.h"

#include <iosfwd>
#include <iomanip>
#include <stdexcept>
#include <cerrno>
#include <algorithm>
#include <charconv>

#include <sys/types.h>

#include <chrono>
#include <cstdlib>
#include <format>
#include <functional>
#include <memory>
#include <optional>
#include <thread>
#include <vector>

#include "UNIV.h"

namespace {

// How long the server thread blocks in poll() before re-checking m_running.
constexpr int SERVER_POLL_TIMEOUT_MS = 250;

int poll_sockets(std::vector<pollfd>& Fds) {
    return extemp::net::poll(Fds, SERVER_POLL_TIMEOUT_MS);
}
bool poll_interrupted() {
    return extemp::net::interrupted(extemp::net::lastError());
}

const char TERMINATION_CHAR = 23;

}  // namespace

namespace extemp::zones {
llvm_zone_t* llvm_zone_create(uint64_t);
}  // namespace extemp::zones

#include "EXTLLVM.h"

namespace extemp {

thread_local SchemeProcess* SchemeProcess::sm_current = nullptr;
std::atomic<bool> SchemeProcess::sm_allowRemote{false};
std::array<std::atomic<SchemeProcess*>, 16> SchemeProcess::sm_live{};
std::mutex SchemeProcess::sm_liveMutex;
std::atomic<uint64_t> SchemeProcess::sm_pushes{0};
std::mutex SchemeProcess::sm_idleMutex;
std::condition_variable SchemeProcess::sm_idleCond;
uint64_t SchemeProcess::sm_idleEvents = 0;
const char* SchemeProcess::sm_banner = "\n"
                                       "##########################################\n"
                                       "##                                      ##\n"
                                       "##               EXTEMPORE              ##\n"
                                       "##                                      ##\n"
                                       "##    (c) Andrew Sorensen, Ben Swift    ##\n"
                                       "##                                      ##\n"
                                       "##           ben@benswift.me            ##\n"
                                       "##                                      ##\n"
                                       "##########################################\n"
                                       "     ################################\n"
                                       "          ######################\n"
                                       "               ############\n"
                                       "                    ##\n\n"
                                       "              " EXTEMPORE_VERSION "\n\n";

SchemeProcess::SchemeProcess(const std::string& LoadPath, const std::string& Name, int ServerPort,
                             bool Banner, const std::string& InitExpr)
    : m_loadPath(LoadPath), m_name(Name), m_serverPort(ServerPort), m_banner(Banner),
      m_initExpr(InitExpr), m_libsLoaded(false), m_running(true),
      m_threadTask(&taskTrampoline, this, "SP_task"),
      m_threadServer(&serverTrampoline, this, "SP_server") {
    if (m_loadPath.empty() || m_loadPath.back() != '/') {
        m_loadPath.push_back('/');
    }
    m_scheme = scheme_init_new();
    m_defaultZone = extemp::zones::llvm_zone_create(uint64_t{50} * 1024 *
                                                    1024);  // allocate default zone of 50M
    m_maxDuration = DEFAULT_CALL_TIME;
    FILE* initscm = fopen((m_loadPath + "runtime/init.xtm").c_str(), "r");
    if (!initscm) {
        log::error("could not open {}runtime/init.xtm, exiting", m_loadPath);
        log::flush();
        exit(1);
    }
    scheme_load_file(m_scheme, initscm);
    m_serverSocket = socket(AF_INET, SOCK_STREAM, 0);
    if (m_serverSocket == INVALID_SOCKET) {
        // Returning here would leave the callbacks and FFI uninitialised, so a
        // process that cannot get a socket is not worth keeping.
        log::error(log::server, "could not open a TCP socket for the {} process, exiting", m_name);
        log::flush();
        exit(1);
    }
    int flag = 1;
    setsockopt(m_serverSocket, IPPROTO_TCP, TCP_NODELAY, reinterpret_cast<char*>(&flag),
               sizeof(flag));
    setsockopt(m_serverSocket, SOL_SOCKET, SO_REUSEADDR, reinterpret_cast<char*>(&flag),
               sizeof(flag));
    s7_define_variable(m_scheme->sc, "*callback*",
                       mk_cptr(m_scheme->sc, mk_cb(this, SchemeProcess, schemeCallback)));
    m_extemporeCallback = mk_cb(this, SchemeProcess, extemporeCallback);
    ffi::initSchemeFFI(m_scheme->sc);
    // Straight from s7, not through the foreign function table: the compiler
    // calls it at every step. It has to be a function s7 takes to be unsafe
    // (see s7_run_isolated).
    s7_define_function(
        m_scheme->sc, "sys:yield",
        [](s7_scheme* sc, s7_pointer) {
            sm_current->yield();
            return s7_unspecified(sc);
        },
        0, 0, false,
        "(sys:yield) lets the callbacks which are due run, in the middle of the current code");
    for (auto& slot : sm_live) {
        SchemeProcess* empty = nullptr;
        if (slot.compare_exchange_strong(empty, this)) {
            break;
        }
    }
}

std::vector<std::string> SchemeProcess::liveNames() {
    std::vector<std::string> names;
    for (const auto& slot : sm_live) {
        if (SchemeProcess* process = slot.load()) {
            names.push_back(process->m_name);
        }
    }
    return names;
}

SchemeProcess* SchemeProcess::find(const std::string& Name) {
    for (const auto& slot : sm_live) {
        SchemeProcess* process = slot.load();
        if (process && process->m_name == Name) {
            return process;
        }
    }
    return nullptr;
}

namespace {

// The session's last startup line: where an editor can send code.
std::string readyMessage(int LegacyPort) {
    const std::uint16_t nreplPort = nrepl::boundPort();
    if (nreplPort != 0 && univ::LEGACY_SERVER) {
        return std::format(
            "Ready: connect your editor to nREPL port {} (or the legacy server on {})", nreplPort,
            LegacyPort);
    }
    if (nreplPort != 0) {
        return std::format("Ready: connect your editor to nREPL port {}", nreplPort);
    }
    if (univ::LEGACY_SERVER) {
        return std::format("Ready: connect your editor to port {}", LegacyPort);
    }
    return "Ready";
}

}  // namespace

bool SchemeProcess::start(bool subsume) {
    const bool serve = univ::MODE == univ::Mode::Session && univ::LEGACY_SERVER;
    if (serve) {
        log::debug(log::server, "starting {} process", m_name);
        // set socket options
        int t_reuse = 1;
        setsockopt(m_serverSocket, SOL_SOCKET, SO_REUSEADDR, reinterpret_cast<char*>(&t_reuse),
                   sizeof(t_reuse));
        struct sockaddr_in address;
        memset(&address, 0, sizeof(address));
        address.sin_family = AF_INET;
        address.sin_port = htons(m_serverPort);
        address.sin_addr.s_addr = htonl(INADDR_ANY);  // serverImpl checks who connects
        if (bind(m_serverSocket, reinterpret_cast<sockaddr*>(&address), sizeof(address)) < 0) {
            log::error(log::server, "could not bind server socket on port {}: {}", m_serverPort,
                       net::errorText(net::lastError()));
            m_running = false;
            return false;
        }
        if (listen(m_serverSocket, 5) < 0) {
            log::error(log::server, "could not listen on port {}: {}", m_serverPort,
                       net::errorText(net::lastError()));
            m_running = false;
            return false;
        }
        log::debug(log::server, "the {} process is listening on TCP port {}", m_name, m_serverPort);
    }
    if (subsume) {
        m_threadTask.setSubsume();
    }
    if (serve) {
        m_threadServer.start();
    }
    m_threadTask.start();
    return true;
}

void SchemeProcess::stop() {
    {
        const std::lock_guard<std::recursive_mutex> lock(m_guardMutex);
        m_running = false;
    }
    m_guardCond.notify_all();  // wake the task thread so it can exit its loop
    // the server thread notices m_running on its next poll() timeout
}

SchemeProcess::~SchemeProcess() {
    {
        const std::lock_guard<std::mutex> lock(sm_liveMutex);
        for (auto& slot : sm_live) {
            SchemeProcess* self = this;
            slot.compare_exchange_strong(self, nullptr);
        }
    }
    stop();
    m_threadTask.join();
    m_threadServer.join();
    if (m_serverSocket != INVALID_SOCKET) {  // the server thread never ran
        closesocket(m_serverSocket);
    }
    scheme_deinit(m_scheme);
    extemp::zones::llvm_zone_destroy(m_defaultZone);
    delete m_extemporeCallback;
}

void SchemeProcess::pushTask(SchemeTask Task) {
    const std::lock_guard<std::recursive_mutex> lock(m_guardMutex);
    if (Task.getSerial() == 0) {
        Task.setSerial(++m_lastSerial);
    }
    if (Task.isCallback()) {
        m_callbacksQueued.fetch_add(1);
    }
    // at the end, unless it is going back to a place it had before
    const auto place =
        std::ranges::upper_bound(m_taskQueue, Task.getSerial(), {}, &SchemeTask::getSerial);
    m_taskQueue.insert(place, std::move(Task));
    sm_pushes.fetch_add(1);
    m_guardCond.notify_one();
}

void SchemeProcess::addCallback(TaskI* TaskAdd, SchemeTask::Type Type) {
    auto task(static_cast<Task<SchemeObj*>*>(TaskAdd));
    pushTask(SchemeTask(TaskAdd->getDuration(), task->getArg(), "callback", Type));
}

void SchemeProcess::createSchemeTask(void* Arg, const std::string& Label, SchemeTask::Type Type) {
    pushTask(SchemeTask(m_maxDuration, Arg, Label, Type));
}

void SchemeProcess::release(SchemeObj* Obj) {
    pushTask(SchemeTask(m_maxDuration, Obj, "release", SchemeTask::Type::RELEASE));
}

// Called by the task thread, holding m_guardMutex, as it finds its queue empty.
void SchemeProcess::setIdle() {
    m_busy = false;
    wakeIdleWaiters();
}

void SchemeProcess::wakeIdleWaiters() {
    {
        const std::lock_guard<std::mutex> lock(sm_idleMutex);
        ++sm_idleEvents;
    }
    sm_idleCond.notify_all();
}

bool SchemeProcess::waitAllIdle(const std::atomic<bool>& Cancel) {
    return waitAll(Cancel, false);
}

bool SchemeProcess::waitAllDone(const std::atomic<bool>& Cancel) {
    return waitAll(Cancel, true);
}

bool SchemeProcess::waitAll(const std::atomic<bool>& Cancel, bool SchedulerToo) {
    while (!Cancel.load(std::memory_order_acquire)) {
        const uint64_t events = [] {
            const std::lock_guard<std::mutex> lock(sm_idleMutex);
            return sm_idleEvents;
        }();
        const uint64_t pushes = sm_pushes.load();
        bool idle = true;
        {
            const std::lock_guard<std::mutex> live(sm_liveMutex);
            for (const auto& slot : sm_live) {
                SchemeProcess* process = slot.load();
                if (!process) {
                    continue;
                }
                const std::lock_guard<std::recursive_mutex> lock(process->m_guardMutex);
                if (process->m_busy || !process->m_taskQueue.empty()) {
                    idle = false;
                    break;
                }
            }
        }
        // The scheduler is looked at after the processes: only a running task
        // (or a thread outside the queues) can schedule another.
        const bool waiting = idle && SchedulerToo && !TaskScheduler::I()->quiescent();
        // Each process was idle at some moment of the pass; with no push since
        // it began, none has been given work since, so all are idle now.
        if (idle && !waiting && sm_pushes.load() == pushes) {
            return true;
        }
        if (waiting) {
            // a task is waiting for its time, which no event announces
            std::this_thread::sleep_for(std::chrono::milliseconds(1));
            continue;
        }
        if (idle) {
            continue;
        }
        std::unique_lock<std::mutex> lock(sm_idleMutex);
        sm_idleCond.wait(lock, [&] {
            return sm_idleEvents != events || Cancel.load(std::memory_order_acquire);
        });
    }
    return false;
}

bool SchemeProcess::loadFile(const std::string& File, const std::string& Path) {
    auto fullPath((Path.empty() ? std::string() : (Path + "/")) + File);
    auto impscm(fopen(fullPath.c_str(), "r"));
    if (!impscm) {
        log::error("could not open {}: {}", fullPath, strerror(errno));
        return false;
    }
    scheme_load_file(m_scheme, impscm);
    return true;
}

void SchemeProcess::runTask(const SchemeTask& Task) {
    switch (Task.getType()) {
    case SchemeTask::Type::SCHEME_CALLBACK:
    case SchemeTask::Type::EXTEMPORE_CALLBACK:
    case SchemeTask::Type::OSC:
    case SchemeTask::Type::RESUMED:
        runCallback(Task);
        break;
    case SchemeTask::Type::RELEASE:
        delete static_cast<SchemeObj*>(Task.getPtr());
        break;
    case SchemeTask::Type::LOCAL_PROCESS_STRING: {
        const std::unique_ptr<std::string> code(static_cast<std::string*>(Task.getPtr()));
        const uint64_t now(univ::TIME);
        scheme_load_string(m_scheme, code->c_str(), now, now + Task.getMaxDuration());
        // Nothing else will ever end a run whose startup expression failed
        // before reaching its (quit). A session carries on, and so does a
        // render, which ends at its duration.
        if (m_scheme->retcode && univ::MODE != univ::Mode::Session &&
            univ::MODE != univ::Mode::Render && Task.getLabel() == "file_init") [[unlikely]] {
            log::debug("the startup expression failed, so exiting");
            ffi::exitExtempore(1);
        }
    } break;
    case SchemeTask::Type::REPL:
        evalForClient(Task);
        break;
    case SchemeTask::Type::NREPL:
        nrepl::runRequest(m_scheme, static_cast<nrepl::Request*>(Task.getPtr()),
                          Task.getMaxDuration());
        break;
    }
}

void SchemeProcess::runCallback(const SchemeTask& Task) {
    const uint64_t now(univ::TIME);
    switch (Task.getType()) {
    case SchemeTask::Type::EXTEMPORE_CALLBACK: {
        auto s(static_cast<llvm_callback_struct_*>(Task.getPtr()));
        s->fptr(s->dat, s->zone);
    } break;
    case SchemeTask::Type::OSC: {
        const std::unique_ptr<std::string> code(static_cast<std::string*>(Task.getPtr()));
        scheme_load_string(m_scheme, code->c_str(), now, now + Task.getMaxDuration());
    } break;
    default: {  // a Scheme function and its arguments
        const std::unique_ptr<SchemeObj> call(static_cast<SchemeObj*>(Task.getPtr()));
        pointer func = pair_car(call->getValue());
        if (is_proc(func)) {
            scheme_call(m_scheme, func, pair_cdr(call->getValue()), now, Task.getMaxDuration());
        } else {
            std::stringstream ss;
            univ::printSchemeCell(m_scheme->sc, ss, call->getValue());
            log::error(log::scheme, "ignoring a callback request: {} is not callable", ss.str());
        }
    }
    }
}

// An expression from the legacy TCP server, whose client gets its value.
void SchemeProcess::evalForClient(const SchemeTask& Task) {
    const std::unique_ptr<std::string> code(static_cast<std::string*>(Task.getPtr()));
    if (code->length() <= 1) {
        return;
    }
    const std::string& label = Task.getLabel();
    int client = 0;
    std::from_chars(label.data(), label.data() + label.size(), client);
    const bool reply = !code->starts_with("(ipc");
    if (code->back() == TERMINATION_CHAR) {
        code->pop_back();
    }
    const uint64_t now(univ::TIME);
    scheme_load_string(m_scheme, code->c_str(), now, now + Task.getMaxDuration());
    if (!reply) {
        return;
    }
    std::string answer = "error";
    if (!m_scheme->retcode) [[likely]] {
        std::stringstream ss;
        if (m_banner) {
            uint64_t time(univ::TIME);
            const auto hours(time / univ::HOUR());
            time -= hours * univ::HOUR();
            const auto minutes(time / univ::MINUTE());
            time -= minutes * univ::MINUTE();
            const auto seconds(time / univ::SECOND());
            ss << std::format("\n[extempore {:02}:{:02}:{:02}]: ", hours % 100, minutes % 60,
                              seconds % 60);
        }
        univ::printSchemeCell(m_scheme->sc, ss, m_scheme->value);
        answer = ss.str();
    }
    send(client, answer.c_str(), int(answer.length() + 1), 0);
}

// ---------------------------------------------------------------------------
// Callbacks in the middle of a task
// ---------------------------------------------------------------------------

namespace {

// How long a task can have the thread to itself after callbacks have.
constexpr auto kTaskShare = std::chrono::milliseconds(20);

}  // namespace

void SchemeProcess::runDueCallbacks() {
    const auto start = clock::now();
    // Only the ones which are waiting now, and then the task has the thread for
    // as long as they took (up to a limit): a callback which is always due,
    // because it schedules itself for now or takes longer than its period,
    // would otherwise leave no time for the task.
    for (int waiting = m_callbacksQueued.load(); waiting > 0; --waiting) {
        std::optional<SchemeTask> callback;
        {
            const std::lock_guard<std::recursive_mutex> lock(m_guardMutex);
            const auto it = std::ranges::find_if(m_taskQueue, &SchemeTask::isCallback);
            if (it == m_taskQueue.end()) {
                break;
            }
            callback = std::move(*it);
            m_taskQueue.erase(it);
            m_callbacksQueued.fetch_sub(1);
        }
        runInTask(*callback);
    }
    const auto end = clock::now();
    m_nextCallbacks = end + std::min<clock::duration>(end - start, kTaskShare);
}

// Run Callback in the middle of the running task, which carries on afterwards
// as if nothing had happened. What the interpreter keeps for the task is
// s7_run_isolated's to save, and the rest is saved here.
void SchemeProcess::runInTask(const SchemeTask& Callback) {
    Interpreter* const sc = m_scheme;
    const int retcode = sc->retcode;
    const uint64_t callStart = sc->call_start_time;
    const uint64_t callEnd = sc->call_end_time;
    const uint64_t request = sc->running_serial;
    const auto stopReason = sc->stop_reason;
    const uint64_t serial = m_currentSerial;
    const int taskType = m_taskType.load();
    const uint64_t taskStart = m_taskStart.load();
    const uint64_t began = univ::TIME;
    {
        const zones::SetAside taskZones(m_zoneBase);
        const nrepl::RequestSetAside taskRequest;
        m_current = Current::CallbackInTask;
        m_currentSerial = Callback.getSerial();
        m_taskType.store(int(Callback.getType()));
        m_taskStart.store(std::max<uint64_t>(began, 1));
        sc->running_serial = 0;  // an interrupt is for the task

        struct Call {
            SchemeProcess* process;
            const SchemeTask* callback;
        } call{this, &Callback};
        s7_run_isolated(
            sc->sc,
            [](void* Context) noexcept {
                const auto* c = static_cast<const Call*>(Context);
                scheme_use_noted_ports(c->process->m_scheme);
                c->process->runCallback(*c->callback);
            },
            &call);
    }
    m_taskStart.store(taskStart);
    m_taskType.store(taskType);
    m_currentSerial = serial;
    m_current = Current::Task;
    sc->stop_reason = stopReason;
    sc->running_serial = request;
    sc->call_end_time = callEnd ? callEnd + (univ::TIME - began) : 0;  // not the task's time
    sc->call_start_time = callStart;
    sc->retcode = retcode;
}

void SchemeProcess::serveUntil(const std::atomic<bool>& Done) {
    while (!Done.load()) {
        runDueCallbacks();
        std::unique_lock<std::recursive_mutex> lock(m_guardMutex);
        m_guardCond.wait(lock, [&] { return Done.load() || m_callbacksQueued.load() > 0; });
    }
}

void SchemeProcess::wake() {
    // with the lock, so that a task thread which is about to wait hears it
    const std::lock_guard<std::recursive_mutex> lock(m_guardMutex);
    m_guardCond.notify_all();
}

void SchemeProcess::callInTurn(pointer Func) {
    auto* call = new SchemeObj(this, s7_list(m_scheme->sc, 1, Func));
    SchemeTask task(m_maxDuration, call, "resumed", SchemeTask::Type::RESUMED);
    task.setSerial(m_currentSerial);
    pushTask(std::move(task));
}

void* SchemeProcess::taskImpl() {
    sm_current = this;
    loadFile("runtime/index.xtm", univ::SHARE_DIR);  // first: sys:load notes definitions in it
    loadFile("runtime/scheme.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-globals.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-caches.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-aot.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-transforms.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-ast.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-typecheck.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-driver.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-bind.xtm", univ::SHARE_DIR);
    loadFile("runtime/xtc-codegen.xtm", univ::SHARE_DIR);
    loadFile("runtime/nrepl.xtm", univ::SHARE_DIR);
    // s7 calls this every few thousand steps. With it set, s7 also compiles
    // closures and do loops without its fast paths that loop in C, where it
    // can't be called (see Begin_Hook_Interval in s7.c). So it is set once the
    // runtime has loaded: the xtlang compiler keeps those fast paths, and what
    // is defined after it can always be stopped.
    s7_set_begin_hook(m_scheme->sc, [](s7_scheme*, bool* Stop) {
        *Stop = scheme_should_stop(sm_current->m_scheme);
    });
    // only load extempore.xtm in primary process
    if (m_name == "primary") {
        const std::lock_guard<std::recursive_mutex> lock(m_guardMutex);
        // The startup tasks' deadlines are in audio time, which an offline
        // render runs many times faster than the wall clock, so they get an
        // hour rather than the default timeout.
        const uint64_t startupBudget = uint64_t{60} * 60 * univ::SECOND();
        pushTask(SchemeTask(startupBudget, new std::string("(sys:compile-init-ll)"), "file_init",
                            SchemeTask::Type::LOCAL_PROCESS_STRING));

        if (extemp::univ::EXT_LOADBASE) {
            pushTask(SchemeTask(startupBudget,
                                new std::string("(sys:load \"libs/base/base.xtm\" 'quiet)"),
                                "file_init", SchemeTask::Type::LOCAL_PROCESS_STRING));
        }
        // the base library is in, and the servers are listening
        if (univ::MODE == univ::Mode::Session) {
            pushTask(SchemeTask(
                startupBudget, new std::string("(log:info \"" + readyMessage(m_serverPort) + "\")"),
                "file_init", SchemeTask::Type::LOCAL_PROCESS_STRING));
        }
        if (!m_initExpr.empty()) {
            if (univ::MODE == univ::Mode::Session) {
                log::info("Evaluating {}", m_initExpr);
            }
            pushTask(SchemeTask(startupBudget, new std::string(m_initExpr), "file_init",
                                SchemeTask::Type::LOCAL_PROCESS_STRING));
        }
    }
    m_libsLoaded = true;
    while (m_running) [[likely]] {
        {
            // Sleep until a producer pushes a task (or stop() is called); the
            // predicate is checked under m_guardMutex so no notify is missed.
            std::unique_lock<std::recursive_mutex> lock(m_guardMutex);
            if (m_taskQueue.empty()) {
                setIdle();
            }
            m_guardCond.wait(lock, [this] { return !m_taskQueue.empty() || !m_running; });
            m_busy = true;
        }
        while (!taskQueueEmpty() && m_running) [[likely]] {
            const SchemeTask task = [&]() {
                const std::lock_guard<std::recursive_mutex> lock(m_guardMutex);
                SchemeTask t = std::move(m_taskQueue.front());
                m_taskQueue.pop_front();
                if (t.isCallback()) {
                    m_callbacksQueued.fetch_sub(1);
                }
                return t;
            }();
            m_taskType.store(int(task.getType()));
            m_taskStart.store(std::max<uint64_t>(univ::TIME, 1));
            // Only in a session: the others finish each thing before the next,
            // which is what makes a render come out the same every time.
            m_current = univ::MODE == univ::Mode::Session ? Current::Task : Current::Other;
            m_currentSerial = task.getSerial();
            m_nextCallbacks = {};
            m_zoneBase = zones::llvm_threads_get_zone_stack();
            scheme_note_ports(m_scheme);
            runTask(task);
            m_current = Current::Other;
            m_taskStart.store(0);
        }
    }
    {
        // a stopped process has no more work to wait for
        const std::lock_guard<std::recursive_mutex> lock(m_guardMutex);
        setIdle();
    }
    log::debug(log::scheme, "{} task thread exiting", m_name);
    return this;
}

#ifndef _WIN32
void SchemeProcess::writeHangReports() {
    static const char* const typeNames[] = {
        "REPL",    "SCHEME_CALLBACK", "LOCAL_PROCESS_STRING", "EXTEMPORE_CALLBACK", "OSC", "NREPL",
        "RELEASE", "RESUMED"};
    for (const auto& slot : sm_live) {
        SchemeProcess* process = slot.load();
        if (!process) {
            continue;
        }
        hang_report::Line line;
        line << "process " << process->m_name.c_str() << ": ";
        const uint64_t start = process->m_taskStart.load();
        if (start == 0) {
            line << "idle";
        } else {
            const int type = process->m_taskType.load();
            line << "evaluating a "
                 << (type >= 0 && type < int(std::size(typeNames)) ? typeNames[type] : "?")
                 << " task for ";
            line.seconds(int64_t(univ::TIME) - int64_t(start));
            line << ", its time limit ";
            const uint64_t end = process->m_scheme->call_end_time;
            if (end == 0) {
                line << "unset";
            } else {
                line << "in ";
                line.seconds(int64_t(end) - int64_t(univ::TIME));
            }
        }
        if (process->m_guardMutex.try_lock()) {
            line << ", " << uint64_t(process->m_taskQueue.size()) << " tasks queued";
            process->m_guardMutex.unlock();
        } else {
            line << ", queue locked";
        }
        line.write();
    }
}
#endif

namespace {

// Whether a connection comes from this machine, through 127.0.0.0/8.
bool isThisMachine(const sockaddr_in& Address) {
    return ntohl(Address.sin_addr.s_addr) >> 24 == 127;
}

}  // namespace

void* SchemeProcess::serverImpl() {
    while (!m_libsLoaded && m_running) {
        std::this_thread::sleep_for(std::chrono::microseconds(1000));
    }
    struct Client {
        SOCKET fd;
        std::string buffer;  // bytes received but not yet terminated by CRLF
    };
    std::vector<Client> clients;
    std::vector<pollfd> fds;
    constexpr size_t BUFLEN = 1024;
    constexpr size_t MAX_PENDING = size_t{10} * 1024 * 1024;
    char buf[BUFLEN];
    while (m_running) {
        // Level-triggered poll over the listening socket plus every client:
        // fds[0] is the server, fds[i + 1] is clients[i].
        fds.clear();
        fds.push_back({m_serverSocket, POLLIN, 0});
        for (const auto& client : clients) {
            fds.push_back({client.fd, POLLIN, 0});
        }
        const int res = poll_sockets(fds);
        if (res == 0) {  // timeout: loop around and re-check m_running
            continue;
        }
        if (res < 0) [[unlikely]] {
            if (poll_interrupted()) {
                continue;
            }
            log::error(log::server, "{} server: {}", m_name, net::errorText(net::lastError()));
            // don't spin on a persistent failure
            std::this_thread::sleep_for(std::chrono::milliseconds(10));
            continue;
        }
        if (fds[0].revents & POLLIN) [[unlikely]] {  // new connection on the server socket
            sockaddr_in client_address;
            socklen_t clientAddressSize(sizeof(client_address));
            const auto sock(accept(m_serverSocket, reinterpret_cast<sockaddr*>(&client_address),
                                   &clientAddressSize));
            if (sock == INVALID_SOCKET) [[unlikely]] {
                log::error(log::server, "could not accept a connection to the {} process: {}",
                           m_name, net::errorText(net::lastError()));
            } else if (!sm_allowRemote && !isThisMachine(client_address)) {
                log::warn(log::server,
                          "turned away a connection to the {} process from {}: (ipc:allow-remote) "
                          "lets other machines connect",
                          m_name, UdpSocket::addressText(client_address));
                closesocket(sock);
            } else {
                log::info(log::server, "Accepted a connection to the {} process", m_name);
                clients.push_back({sock, std::string()});
                std::string outString;
                if (m_banner) {
                    outString += sm_banner;
                    uint64_t time(univ::TIME);
                    const auto hours(time / univ::HOUR());
                    time -= hours * univ::HOUR();
                    const auto minutes(time / univ::MINUTE());
                    time -= minutes * univ::MINUTE();
                    const auto seconds(time / univ::SECOND());
                    outString += std::format("[extempore {:02}:{:02}:{:02}]: ", hours % 100,
                                             minutes % 60, seconds % 60);
                } else {
                    outString += "Welcome to extempore!";
                }
                send(sock, outString.c_str(), int(outString.length() + 1), 0);
            }
        }
        // Only the clients that were polled this round (a client accepted
        // above has no pollfd yet and is picked up next time around).
        for (size_t i = 0; i + 1 < fds.size(); ++i) {
            const auto revents = fds[i + 1].revents;
            if (!revents) {
                continue;
            }
            auto& client = clients[i];
            bool disconnected = (revents & POLLNVAL) != 0;
            if (!disconnected) {
                const auto n = recv(client.fd, buf, BUFLEN, 0);
                if (n == 0) {
                    disconnected = true;
                } else if (n < 0) {
#ifdef _WIN32
                    disconnected = true;
#else
                    if (errno != EINTR && errno != EAGAIN && errno != EWOULDBLOCK) {
                        log::error(log::server,
                                   "could not read from a client of the {} process: {}", m_name,
                                   strerror(errno));
                        disconnected = true;
                    }
#endif
                } else {
                    client.buffer.append(buf, size_t(n));
                    // Each expression is terminated by CRLF. Hand every complete
                    // expression in the accumulated buffer to the task thread and
                    // keep whatever trails the last terminator.
                    std::string::size_type pos = 0;
                    for (auto end = client.buffer.find("\r\n", pos); end != std::string::npos;
                         pos = end + 2, end = client.buffer.find("\r\n", pos)) {
                        auto* s = new std::string(client.buffer.substr(pos, end - pos + 1));
                        pushTask(SchemeTask(m_maxDuration, s, std::to_string(client.fd),
                                            SchemeTask::Type::REPL));
                    }
                    client.buffer.erase(0, pos);
                    if (client.buffer.size() > MAX_PENDING) [[unlikely]] {
                        log::error(log::server,
                                   "eval string too large (no terminator received before the 10MB "
                                   "limit)");
                        client.buffer.clear();
                    }
                }
            }
            if (disconnected) {
                log::info(log::server, "A client of the {} process disconnected", m_name);
                closesocket(client.fd);
                client.fd = INVALID_SOCKET;
            }
        }
        std::erase_if(clients, [](const Client& c) { return c.fd == INVALID_SOCKET; });
    }
    for (const auto& client : clients) {
        closesocket(client.fd);
    }
    if (closesocket(m_serverSocket)) {
        log::error(log::server, "could not close the {} server socket: {}", m_name,
                   net::errorText(net::lastError()));
    }
    m_serverSocket = INVALID_SOCKET;
    log::debug(log::server, "{} server thread exiting", m_name);
    return this;
}

}  // namespace extemp
