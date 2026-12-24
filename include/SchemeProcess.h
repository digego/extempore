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

#pragma once

#include "SchemeS7.h"
#include "SchemeS7Private.h"
#include <string>
#include "Task.h"
#include "EXTThread.h"
#include <array>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <deque>
#include <mutex>
#include <vector>
#include <map>
#include <sstream>
#include <assert.h>

#include "ext/NetCompat.h"

struct llvm_zone_t;
struct llvm_zone_stack;

namespace extemp {

class SchemeObj;

class SchemeTask {
  public:
    enum class Type : uint8_t {
        REPL,
        SCHEME_CALLBACK,
        LOCAL_PROCESS_STRING,
        EXTEMPORE_CALLBACK,
        OSC,      // an OSC message, as a call to the Scheme which handles it
        NREPL,    // an nREPL request (nrepl::Request), see NreplServer.h
        RELEASE,  // a SchemeObj another thread has finished with
        RESUMED   // the rest of a callback which had to wait its turn
    };

  private:
    uint64_t m_maxDuration;
    void* m_ptr;
    std::string m_label;
    Type m_type;
    uint64_t m_serial = 0;  // its place in the queue

  public:
    SchemeTask(uint64_t MaxDuration, void* Ptr, const std::string& Label, Type TaskType)
        : m_maxDuration(MaxDuration), m_ptr(Ptr), m_label(Label), m_type(TaskType) {}

    uint64_t getMaxDuration() const {
        return m_maxDuration;
    }
    void* getPtr() const {
        return m_ptr;
    }
    const std::string& getLabel() const {
        return m_label;
    }
    Type getType() const {
        return m_type;
    }
    uint64_t getSerial() const {
        return m_serial;
    }
    void setSerial(uint64_t Serial) {
        m_serial = Serial;
    }
    // Something which has its own time to happen, so it can run in the middle
    // of a task which is compiling (see SchemeProcess::yield).
    bool isCallback() const {
        return m_type == Type::SCHEME_CALLBACK || m_type == Type::EXTEMPORE_CALLBACK ||
               m_type == Type::OSC;
    }
};

class SchemeProcess {
  private:
    using task_queue_type = std::deque<SchemeTask>;
    using clock = std::chrono::steady_clock;

  private:
    std::string m_loadPath;
    std::string m_name;
    uint16_t m_serverPort;
    bool m_banner;
    std::string m_initExpr;
    // Set once by the task thread after the runtime libs finish loading and
    // the startup tasks are queued, so a request queued after it runs after
    // them. Read by server threads spin-waiting for it; must be synchronised.
    std::atomic<bool> m_libsLoaded;
    std::recursive_mutex m_guardMutex;
    std::condition_variable_any m_guardCond;
    std::atomic<bool> m_running;
    EXTThread m_threadTask;
    EXTThread m_threadServer;
    scheme* m_scheme;
    uint64_t m_maxDuration;
    SOCKET m_serverSocket;
    task_queue_type m_taskQueue;  // in order of serial number
    uint64_t m_lastSerial = 0;
    std::atomic<int> m_callbacksQueued{0};
    llvm_zone_t* m_defaultZone;
    extemp::CM* m_extemporeCallback;

    // The task being evaluated, for the hang report: the TIME it started (0
    // while idle) and its type.
    std::atomic<uint64_t> m_taskStart{0};
    std::atomic<int> m_taskType{0};
    // What the task thread is running: nothing which callbacks can interrupt,
    // a task which they can, or one of those callbacks. The rest is for that
    // thread too.
    enum class Current : uint8_t { Other, Task, CallbackInTask };
    Current m_current = Current::Other;
    uint64_t m_currentSerial = 0;
    clock::time_point m_nextCallbacks;      // the task has the thread until then
    llvm_zone_stack* m_zoneBase = nullptr;  // the zones there were as the task began
    // False only while the task thread is waiting on an empty queue; true from
    // construction, so a process still loading its runtime counts as busy.
    // Guarded by m_guardMutex.
    bool m_busy = true;

    static const char* sm_banner;
    static thread_local SchemeProcess* sm_current;
    // Every live process, for the hang report (which can't take a lock) and
    // for IPC to reach a process in this address space by name.
    static std::array<std::atomic<SchemeProcess*>, 16> sm_live;
    // Held by waitAllIdle while it looks at the live processes and by the
    // destructor while it leaves sm_live, so a process isn't destroyed under
    // the waiter.
    static std::mutex sm_liveMutex;
    // Every push to any process's queue, so waitAllIdle can tell that nothing
    // was queued while it looked.
    static std::atomic<uint64_t> sm_pushes;
    // Counts task threads going idle (and wakeIdleWaiters calls), guarded by
    // sm_idleMutex, so a waiter can't miss one between looking and sleeping.
    static std::mutex sm_idleMutex;
    static std::condition_variable sm_idleCond;
    static uint64_t sm_idleEvents;

  private:
    void schemeCallback(TaskI* Task) {
        addCallback(Task, SchemeTask::Type::SCHEME_CALLBACK);
    }
    void extemporeCallback(TaskI* Task) {
        addCallback(Task, SchemeTask::Type::EXTEMPORE_CALLBACK);
    }
    void addCallback(TaskI* Task, SchemeTask::Type Type);
    void pushTask(SchemeTask Task);
    void setIdle();
    static bool waitAll(const std::atomic<bool>& Cancel, bool SchedulerToo);
    void* serverImpl();
    void* taskImpl();
    void runTask(const SchemeTask& Task);
    void runCallback(const SchemeTask& Task);
    void evalForClient(const SchemeTask& Task);
    void runDueCallbacks();
    void runInTask(const SchemeTask& Callback);
    // The task thread is the sole consumer of m_taskQueue, but producers (the
    // server thread and the scheduler/REPL callbacks) push under m_guardMutex --
    // so the consumer's emptiness checks must take the same lock too, or they
    // race the push() on the deque's internals.
    bool taskQueueEmpty() {
        const std::lock_guard<std::recursive_mutex> lock(m_guardMutex);
        return m_taskQueue.empty();
    }
    bool loadFile(const std::string& File, const std::string& Path = std::string());

    static void* serverTrampoline(void* Arg) {
        return reinterpret_cast<SchemeProcess*>(Arg)->serverImpl();
    }
    static void* taskTrampoline(void* Arg) {
        return reinterpret_cast<SchemeProcess*>(Arg)->taskImpl();
    }

  public:
    SchemeProcess(const std::string& LoadPath, const std::string& Name, int ServerPort = 7010,
                  bool Banner = false, const std::string& InitExpr = std::string());
    // Stops and joins the task and server threads, then tears down the
    // interpreter. The primary/utility processes live for the whole run; this
    // is for processes created (and possibly abandoned) by ipc:new.
    ~SchemeProcess();
    SchemeProcess(const SchemeProcess&) = delete;
    SchemeProcess& operator=(const SchemeProcess&) = delete;

    uint64_t getMaxDuration() const {
        return m_maxDuration;
    }
    void setMaxDuration(uint64_t MaxDuration) {
        m_maxDuration = MaxDuration;
    }
    bool getRunning() const {
        return m_running;
    }
    bool libsLoaded() const {
        return m_libsLoaded;
    }
    llvm_zone_t* getDefaultZone() {
        return m_defaultZone;
    }
    const std::string& getName() {
        return m_name;
    }
    extemp::CM* getExtemporeCallback() const {
        return m_extemporeCallback;
    }
    void setPriority(int Priority) {
        m_threadTask.setPriority(Priority, false);
        m_threadServer.setPriority(Priority, false);
    }
    int getPriority() {
        assert(m_threadTask.getPriority() == m_threadServer.getPriority());
        return m_threadTask.getPriority();
    }

    void addGlobal(const char* Symbol, pointer Arg) {
        scheme_define(m_scheme, m_scheme->global_env, mk_symbol(m_scheme, Symbol), Arg);
    }
    void addForeignFunc(const char* Symbol, foreign_func Func) {
        scheme_define(m_scheme, m_scheme->global_env, mk_symbol(m_scheme, Symbol),
                      mk_foreign_func(m_scheme, Func));
    }
    void addGlobalCptr(const char* Symbol, void* Ptr) {
        scheme_define(m_scheme, m_scheme->global_env, mk_symbol(m_scheme, Symbol),
                      mk_cptr(m_scheme, Ptr));
    }
    void addSchemeGlobal(const char* Symbol, void* Cptr) {
        scheme_define(m_scheme, m_scheme->global_env, mk_symbol(m_scheme, Symbol),
                      mk_cptr(m_scheme, Cptr));
    }
    void createSchemeTask(void* Arg, const std::string& label, SchemeTask::Type TaskType);
    // Delete Obj on this process's task thread. Any thread can call it.
    void release(SchemeObj* Obj);

    // The xtlang compiler can keep the task thread for seconds, and callbacks
    // have their times to keep. So in a session they run in the middle of a
    // task which is compiling, in places the compiler chooses; other tasks
    // (evals above all) still wait for it to end. These are for the task
    // thread.
    //
    // Let the callbacks which are due run, if they can and it is their turn.
    void yield() {
        if (m_callbacksQueued.load(std::memory_order_relaxed) > 0 && canInterleave() &&
            clock::now() >= m_nextCallbacks) {
            runDueCallbacks();
        }
    }
    // Whether the running task is one which callbacks can run in the middle of.
    bool canInterleave() const {
        return m_current == Current::Task;
    }
    // Run callbacks as they come due, until Done: another thread sets it, and
    // then calls wake.
    void serveUntil(const std::atomic<bool>& Done);
    void wake();
    // Whether a callback is running in the middle of a task. It can't compile
    // there, since the compiler does one thing at a time.
    bool inTask() const {
        return m_current == Current::CallbackInTask;
    }
    // Call Func, with no arguments, when the running callback would have had
    // its turn if it had waited for one.
    void callInTurn(pointer Func);
    void stop();  // asks both threads to exit; they are joined by the destructor
    bool start(bool subsume = false);

    static SchemeProcess* I() {
        return sm_current;
    }
    static SchemeProcess* find(const std::string& Name);
    // Blocks until every live process is idle (its queue empty and no task
    // running) with nothing queued meanwhile, or until Cancel is set (after
    // which wakeIdleWaiters makes it return promptly). False if cancelled.
    static bool waitAllIdle(const std::atomic<bool>& Cancel);
    // As waitAllIdle, and the scheduler has nothing waiting either: no code is
    // running and none is due to. Work outside the task queues (a thread the
    // code spawned, OSC or MIDI input) isn't counted.
    static bool waitAllDone(const std::atomic<bool>& Cancel);
    static void wakeIdleWaiters();
    static std::vector<std::string> liveNames();
#ifndef _WIN32
    // For HangReport, from a signal handler: writes each process's state to
    // stderr.
    static void writeHangReports();
#endif
};

// A Scheme value which a scheduled task holds, safe from the garbage collector
// meanwhile. The interpreter's thread makes it and deletes it: another thread
// which has finished with one sends it back (SchemeProcess::release).
class SchemeObj {
  private:
    scheme* m_scheme;
    pointer m_value;
    s7_int m_gcLoc;

  public:
    SchemeObj(scheme* Scheme, pointer Value)
        : m_scheme(Scheme), m_value(Value), m_gcLoc(s7_gc_protect(Scheme->sc, Value)) {}
    ~SchemeObj() {
        s7_gc_unprotect_at(m_scheme->sc, m_gcLoc);
    }
    SchemeObj(const SchemeObj&) = delete;
    SchemeObj& operator=(const SchemeObj&) = delete;

    pointer getValue() const {
        return m_value;
    }
    scheme* getScheme() const {
        return m_scheme;
    }
};

}  // namespace extemp
