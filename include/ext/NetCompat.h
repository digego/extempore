#pragma once

// Berkeley-sockets compatibility shim: Winsock2 on Windows, the BSD socket
// headers everywhere else. Include this and write one code path in terms of
// SOCKET, INVALID_SOCKET, closesocket() and the extemp::net helpers below,
// instead of branching on _WIN32 at each call site.
//
// For a UDP socket with RAII lifetime, prefer ext/UdpSocket.h, which is built
// on the same primitives.

#ifdef _WIN32
// As in UNIV.h: the SDK version defaults must be in scope before any Windows
// header, or winsock2.h hides WSAPoll and struct pollfd behind _WIN32_WINNT.
#include <SDKDDKVer.h>
#endif

#include <cstddef>
#include <cstdint>
#include <mutex>
#include <string>
#include <vector>

#ifdef _WIN32
#include <winsock2.h>
#include <ws2tcpip.h>

// winsock2.h already supplies SOCKET, INVALID_SOCKET, closesocket() and the
// WSAPoll flavour of struct pollfd.

// Winsock spells the shutdown(2) constants SD_*; keep the POSIX names.
constexpr int SHUT_RD = SD_RECEIVE;
constexpr int SHUT_WR = SD_SEND;
constexpr int SHUT_RDWR = SD_BOTH;
#else
#include <arpa/inet.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <unistd.h>
#include <cerrno>
#include <cstring>

using SOCKET = int;
inline constexpr SOCKET INVALID_SOCKET = -1;

inline int closesocket(SOCKET Socket) {
    return ::close(Socket);
}
#endif

namespace extemp::net {

// Winsock refuses every socket call (getaddrinfo included) until WSAStartup
// has run; a no-op on POSIX.
inline void ensureInitialised() {
#ifdef _WIN32
    static std::once_flag flag;
    std::call_once(flag, []() {
        WSADATA wsa;
        WSAStartup(MAKEWORD(2, 2), &wsa);
    });
#endif
}

// Resolves Host (IPv4) to an address in network byte order. Returns 0 on
// failure. Thread-safe (uses getaddrinfo, not gethostbyname).
inline std::uint32_t resolveIpv4(const char* Host) {
    if (!Host) {
        return 0;
    }
    ensureInitialised();
    struct addrinfo hints{};
    hints.ai_family = AF_INET;
    hints.ai_socktype = SOCK_STREAM;
    struct addrinfo* res = nullptr;
    if (getaddrinfo(Host, nullptr, &hints, &res) != 0 || !res) {
        return 0;
    }
    const std::uint32_t addr = reinterpret_cast<sockaddr_in*>(res->ai_addr)->sin_addr.s_addr;
    freeaddrinfo(res);
    return addr;
}

inline void setNonBlocking(SOCKET Socket) {
#ifdef _WIN32
    u_long mode = 1;
    ::ioctlsocket(Socket, FIONBIO, &mode);
#else
    ::fcntl(Socket, F_SETFL, ::fcntl(Socket, F_GETFL, 0) | O_NONBLOCK);
#endif
}

// Let a server have its port again straight after the last one to have it ends,
// though not while that still runs. Windows does so without an option: there,
// SO_REUSEADDR would share the port, and SO_EXCLUSIVEADDRUSE would keep it from
// the next server while a client of the last one is still connected.
inline void setReuseAddress([[maybe_unused]] SOCKET Socket) {
#ifndef _WIN32
    const int on = 1;
    ::setsockopt(Socket, SOL_SOCKET, SO_REUSEADDR, &on, sizeof(on));
#endif
}

// The errno of the socket API. Winsock keeps its own per-thread code rather
// than setting errno.
inline int lastError() {
#ifdef _WIN32
    return WSAGetLastError();
#else
    return errno;
#endif
}

inline std::string errorText(int Code) {
#ifdef _WIN32
    return "winsock error " + std::to_string(Code);
#else
    return std::strerror(Code);
#endif
}

// True when the call failed only because it would have blocked.
inline bool wouldBlock(int Code) {
#ifdef _WIN32
    return Code == WSAEWOULDBLOCK;
#else
    return Code == EAGAIN || Code == EWOULDBLOCK;
#endif
}

// True when the call was cut short by a signal. Winsock has no such case.
inline bool interrupted([[maybe_unused]] int Code) {
#ifdef _WIN32
    return false;
#else
    return Code == EINTR;
#endif
}

// True when a send failed because the datagram was larger than the path would
// carry.
inline bool messageTooBig(int Code) {
#ifdef _WIN32
    return Code == WSAEMSGSIZE;
#else
    return Code == EMSGSIZE;
#endif
}

// The type of a buffer length in the socket calls.
#ifdef _WIN32
using IoSize = int;
#else
using IoSize = std::size_t;
#endif

// send(2)/recv(2) over a connected socket, returning the byte count or -1.
// Winsock takes char* buffers with int lengths and returns int; that is the
// whole of the difference.
inline long send(SOCKET Socket, const void* Buffer, std::size_t Length) {
#ifdef _WIN32
    return ::send(Socket, static_cast<const char*>(Buffer), static_cast<int>(Length), 0);
#else
    return ::send(Socket, Buffer, Length, 0);
#endif
}

inline long recv(SOCKET Socket, void* Buffer, std::size_t Length) {
#ifdef _WIN32
    return ::recv(Socket, static_cast<char*>(Buffer), static_cast<int>(Length), 0);
#else
    return ::recv(Socket, Buffer, Length, 0);
#endif
}

// poll(2) over a set of sockets. WSAPoll is Winsock's analogue and shares both
// the struct pollfd layout and the return convention.
inline int poll(std::vector<pollfd>& Fds, int TimeoutMs) {
#ifdef _WIN32
    return ::WSAPoll(Fds.data(), ULONG(Fds.size()), TimeoutMs);
#else
    return ::poll(Fds.data(), nfds_t(Fds.size()), TimeoutMs);
#endif
}

}  // namespace extemp::net
