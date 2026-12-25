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

#include "SchemeREPL.h"
#include "Log.h"
#include "UNIV.h"
#include "ext/NetCompat.h"
#include "ext/NetUtil.h"

#include <array>
#include <chrono>
#include <cstdio>
#include <cstring>
#include <iostream>
#include <thread>

namespace extemp {

std::unordered_map<std::string, SchemeREPL*> SchemeREPL::sm_repls;
std::mutex SchemeREPL::sm_replsMutex;

SchemeREPL::SchemeREPL(const std::string& Title)
    : m_title(Title), m_serverSocket(INVALID_SOCKET), m_connected(false), m_active(true) {
    const std::lock_guard<std::mutex> lock(sm_replsMutex);
    sm_repls[m_title] = this;
}

SchemeREPL::~SchemeREPL() {
    closeREPL();
    const std::lock_guard<std::mutex> lock(sm_replsMutex);
    const auto iter(sm_repls.find(m_title));
    if (iter != sm_repls.end() && iter->second == this) {
        sm_repls.erase(iter);
    }
}

SchemeREPL* SchemeREPL::I(const std::string& name) {
    const std::lock_guard<std::mutex> lock(sm_replsMutex);
    const auto iter(sm_repls.find(name));
    if (iter == sm_repls.end()) {
        return nullptr;
    }
    return iter->second;
}

void SchemeREPL::writeString(std::string&& String) {
    if (m_serverSocket == INVALID_SOCKET) {
        return;
    }
    const std::lock_guard<std::recursive_mutex> lock(m_writeLock);
    String.push_back('\r');
    String.push_back('\n');
    int length = String.length();
    const char* b = String.c_str();
    while (true) {
        const int lth = (length > 1024) ? 1024 : length;
        const long chars_written = net::send(m_serverSocket, b, size_t(lth));
        if (chars_written != lth) {
            extemp::log::error("could not send an expression to the {} process: check for "
                               "non-ascii characters in your code",
                               m_title);
        }
        length -= lth;
        if (length < 1) {
            return;
        }
        b += lth;
    }
}

bool SchemeREPL::connectToProcessAtHostname(const std::string& hostname, int port) {
    if (m_connected) {
        return false;
    }
    /* Address resolution stage */

    net::ensureInitialised();
    const uint32_t resolved = extemp::net_util::resolve_ipv4(hostname.c_str());
    if (!resolved) {
        extemp::log::error("could not resolve host name {}", hostname);
        return false;
    }
    // wait for main server to start up first time out of the gates.
    std::this_thread::sleep_for(std::chrono::seconds(1));

    struct sockaddr_in sa;
    memset(&sa, 0, sizeof(sa));
    sa.sin_family = AF_INET;
    sa.sin_port = htons(uint16_t(port));
    sa.sin_addr.s_addr = resolved;
    m_serverSocket = socket(AF_INET, SOCK_STREAM, 0);

    if (m_serverSocket == INVALID_SOCKET) {
        extemp::log::error("could not open a socket to connect to the {} process: {}", m_title,
                           net::lastError());
        return false;
    }
    int flag = 1;
    const int result = setsockopt(m_serverSocket,     /* socket affected */
                                  IPPROTO_TCP,        /* set option at TCP level */
                                  TCP_NODELAY,        /* name of option */
                                  (const char*)&flag, /* the cast is historical cruft */
                                  int(sizeof(int)));  /* length of option value */
    if (result < 0) {
        extemp::log::warn("could not turn off TCP Nagle's algorithm for the {} process", m_title);
    }
    if (connect(m_serverSocket, (struct sockaddr*)&sa, int(sizeof(sa)))) {
        extemp::log::error("could not connect to the {} process at {}:{}: error {}", m_title,
                           hostname, port, net::lastError());
        return false;
    }

    // should now be connected
    const long rc = net::recv(m_serverSocket, m_buf, sizeof(m_buf));
    if (rc <= 0) {
        this->closeREPL();
        extemp::log::error("could not connect to the {} process: {}:{} closed the connection. If "
                           "it is another machine, it has to call (ipc:allow-remote) first",
                           m_title, hostname, port);
        return false;
    }
    extemp::log::info("Connected to the {} process at {}:{}", m_title, hostname, port);
    m_connected = true;
    // The process answers most of what it is sent. Nobody here wants the
    // answers, but if they aren't read they fill the connection, and then the
    // process waits for ever to send the next one.
    m_reader = std::thread([socket = m_serverSocket] {
        std::array<char, 1024> answers;
        long got = 0;
        do {
            got = net::recv(socket, answers.data(), answers.size());
        } while (got > 0 || (got < 0 && net::interrupted(net::lastError())));
    });
    return true;
}

void SchemeREPL::closeREPL() {
    m_active = false;
    if (m_serverSocket != INVALID_SOCKET) {
        shutdown(m_serverSocket, SHUT_RDWR);  // which ends m_reader
        if (m_reader.joinable()) {
            m_reader.join();
        }
        closesocket(m_serverSocket);
        m_serverSocket = INVALID_SOCKET;
    }
    m_connected = false;
}

}  // namespace extemp
