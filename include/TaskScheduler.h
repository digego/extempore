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

#include "PriorityQueue.h"
#include "EXTThread.h"
#include "UNIV.h"

#include <atomic>
#include <mutex>
#include <semaphore>

namespace extemp {

class TaskScheduler {
  private:
    std::atomic<unsigned> m_numFrames;
    PriorityQueue<TaskI> m_queue;
    EXTThread m_queueThread;
    // One permit per audio buffer: the audio callback releases, the scheduler
    // thread acquires. A binary semaphore saturates at one, so a tick that
    // arrives while the scheduler is still inside pass() is not lost, it
    // just coalesces with the next.
    std::binary_semaphore m_tick{0};
    std::recursive_mutex m_queueMutex;
    // steady_clock nanoseconds at the start of the latest pass, for the hang
    // report
    std::atomic<int64_t> m_lastPass{0};
    // Tasks popped from the queue whose run() hasn't returned; raised under
    // m_queueMutex, so quiescent() can't see the queue empty and miss one.
    std::atomic<int> m_dispatching{0};
    // How many of the queued tasks are housekeeping (TaskI::isHousekeeping);
    // guarded by m_queueMutex.
    size_t m_housekeeping = 0;

    static TaskScheduler sm_instance;

  private:
    void* queueThreadImpl();
    // Run what starts in the next Frames samples. The queue is unlocked while a
    // task runs, so a task can queue another for the same pass.
    void pass(uint64_t Frames);
    // With no audio device there is no callback to advance TIME, so this does:
    // four passes to a block, by the wall clock, until a stop is requested.
    void keepTime();
    // The next task if it starts before Before, taken from the queue and
    // counted in m_dispatching, else null. The caller holds m_queueMutex.
    TaskI* take(uint64_t Before);
    static void run(TaskI* Task);

    static void* queueThread(void* Arg) {
        return reinterpret_cast<TaskScheduler*>(Arg)->queueThreadImpl();
    }

  public:
    TaskScheduler();
    ~TaskScheduler();

    void start() {
        m_queueThread.start();
    }
    void setFrames(unsigned Frames) {
        m_numFrames = Frames;
    }
    // Called from the audio callback once per buffer. No lock is taken on this
    // side, so it is safe to call from the real-time thread.
    void tick() {
        m_tick.release();
    }

    // For an offline render, which runs no scheduler thread: runs, on the
    // calling thread, every task now in the queue that starts before Until.
    // A task added while those run waits for the next call, so a task that
    // reschedules itself for the same instant can't hold the caller here.
    void runDue(uint64_t Until);
    // True when no task is waiting for its time, housekeeping aside, and none
    // is being handed to its process.
    bool quiescent() {
        const std::lock_guard<std::recursive_mutex> lock(m_queueMutex);
        return m_queue.size() == m_housekeeping && m_dispatching.load() == 0;
    }

    void add(TaskI* Task) {
        const std::lock_guard<std::recursive_mutex> lock(m_queueMutex);
        m_queue.add(Task);
        m_housekeeping += Task->isHousekeeping();
    }
    void addHousekeeping(TaskI* Task) {
        Task->markHousekeeping();
        add(Task);
    }
    template <typename T>
    static void addTask(uint64_t StartTime, uint64_t Duration, CM* ClassMember, const T& Arg) {
        sm_instance.add(new Task<T>(StartTime, Duration, ClassMember, Arg));
    };

#ifndef _WIN32
    // For HangReport, from a signal handler: writes the queue's state to stderr.
    void writeHangReport();
#endif

    static TaskScheduler* I() {
        return &sm_instance;
    };
};

}  // namespace extemp
