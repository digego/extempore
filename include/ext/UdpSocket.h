#pragma once

// A UDP socket with RAII lifetime: closing on destruction means a socket cannot
// outlive the object that owns it.
//
// Winsock must already be initialised by the process (net::ensureInitialised).

#include "ext/NetCompat.h"

#include <cstdint>
#include <cstring>
#include <string>

namespace extemp {

class UdpSocket {
  public:
    UdpSocket() = default;
    ~UdpSocket() {
        close();
    }
    UdpSocket(const UdpSocket&) = delete;
    UdpSocket& operator=(const UdpSocket&) = delete;

    // Non-blocking, broadcast-capable UDP socket, unbound. Sending only.
    bool open() {
        close();
        const SOCKET handle = ::socket(AF_INET, SOCK_DGRAM, IPPROTO_UDP);
        if (handle == INVALID_SOCKET) {
            return false;
        }
        int broadcast = 1;
        ::setsockopt(handle, SOL_SOCKET, SO_BROADCAST, reinterpret_cast<const char*>(&broadcast),
                     sizeof(broadcast));
        net::setNonBlocking(handle);
        m_handle = handle;
        return true;
    }

    // As open(), then bound to Port on every interface. Leaves the socket
    // closed if either step fails.
    bool bindAny(int Port) {
        if (!open()) {
            return false;
        }
        sockaddr_in address;
        std::memset(&address, 0, sizeof(address));
        address.sin_family = AF_INET;
        address.sin_port = htons(static_cast<uint16_t>(Port));
        address.sin_addr.s_addr = htonl(INADDR_ANY);
        if (::bind(m_handle, reinterpret_cast<sockaddr*>(&address), sizeof(address)) != 0) {
            close();
            return false;
        }
        return true;
    }

    // Returns the number of bytes read, or -1 (nothing available, or an
    // error -- see net::lastError()). Sender is only meaningful on success.
    long recvFrom(void* Buffer, std::size_t Size, sockaddr_in& Sender) {
        std::memset(&Sender, 0, sizeof(Sender));
        socklen_t senderSize = sizeof(Sender);
        return ::recvfrom(m_handle, static_cast<char*>(Buffer), static_cast<net::IoSize>(Size), 0,
                          reinterpret_cast<sockaddr*>(&Sender), &senderSize);
    }

    // Returns the number of bytes sent, or -1 (see net::lastError()).
    long sendTo(const void* Buffer, std::size_t Size, const sockaddr_in& Dest) {
        return ::sendto(m_handle, static_cast<const char*>(Buffer), static_cast<net::IoSize>(Size),
                        0, reinterpret_cast<const sockaddr*>(&Dest), sizeof(Dest));
    }

    void close() {
        if (m_handle != INVALID_SOCKET) {
            closesocket(m_handle);
            m_handle = INVALID_SOCKET;
        }
    }

    bool isOpen() const {
        return m_handle != INVALID_SOCKET;
    }

    // Dotted-quad form of an address, using the reentrant inet_ntop rather
    // than inet_ntoa's shared static buffer.
    static std::string addressText(const sockaddr_in& Address) {
        char text[INET_ADDRSTRLEN] = {0};
        if (!::inet_ntop(AF_INET, &Address.sin_addr, text, sizeof(text))) {
            return std::string();
        }
        return std::string(text);
    }

  private:
    SOCKET m_handle{INVALID_SOCKET};
};

}  // namespace extemp
