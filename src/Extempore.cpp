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

#include "UNIV.h"
#include "SchemeProcess.h"
#include "AudioDevice.h"
#include "TaskScheduler.h"
#include "HangReport.h"
#include "Formatter.h"
#include "NreplServer.h"
#include "NreplClient.h"
#include "LanguageServer.h"
#include "EXTLLVM.h"
#include "CommandLine.h"
#include "SchemeFFI.h"
#include "Telemetry.h"

#include "ExtemporeVersion.h"

#include "llvm/Support/Program.h"

#include <algorithm>
#include <array>
#include <cerrno>
#include <charconv>
#include <cstdint>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

#ifndef _WIN32
#include <csignal>
#include <unistd.h>
#else
#undef min
#undef max
#include "llvm/TargetParser/Host.h"
#endif

#ifdef __APPLE__
#include <Cocoa/Cocoa.h>
#include <AppKit/AppKit.h>
#endif

namespace {

// WARNING EVIL WINDOWS TERMINATION CODE!
#ifdef _WIN32

BOOL CtrlHandler(DWORD fdwCtrlType) {
    switch (fdwCtrlType) {
    case CTRL_C_EVENT:
        extemp::nrepl::removePortFile();
        TerminateProcess(GetCurrentProcess(), 1);
        return (TRUE);
    default:
        return FALSE;
    }
}

#else  // !_WIN32

// Only async-signal-safe calls here: write(2) and _Exit are on the POSIX safe
// list, printf/exit are not. AudioDevice::stop() (which finalises the WAV
// extempore render writes) is not safe to call from a handler either, so a
// render interrupted by a signal is left with a provisional header; (quit)
// is the clean way to end one.
void sig_handler(int Signo) {
    // a REPL which is waiting on an evaluation takes Ctrl-C as "stop that"
    if (Signo == SIGINT && extemp::nrepl::client::interruptFromSignal()) {
        return;
    }
    if (Signo == SIGINT) {
        static const char msg[] = "\nextempore: SIGINT, exiting\n";
        const ssize_t r = ::write(STDERR_FILENO, msg, sizeof(msg) - 1);
        (void)r;
        extemp::nrepl::removePortFile();
        _Exit(128 + SIGINT);
    } else if (Signo == SIGTERM) {
        static const char msg[] = "\nextempore: SIGTERM, exiting\n";
        const ssize_t r = ::write(STDERR_FILENO, msg, sizeof(msg) - 1);
        (void)r;
        extemp::nrepl::removePortFile();
        _Exit(128 + SIGTERM);
    }
}

void install_signal_handlers() {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = sig_handler;
    sigemptyset(&sa.sa_mask);
    if (sigaction(SIGINT, &sa, nullptr) != 0) {
        extemp::log::warn("can't catch SIGINT");
    }
    if (sigaction(SIGTERM, &sa, nullptr) != 0) {
        extemp::log::warn("can't catch SIGTERM");
    }
    extemp::hang_report::install();
}

#endif

struct Settings {
    std::string initexpr;
    int primary_port = 7099;
    bool nrepl = true;
    std::uint16_t nrepl_port = extemp::nrepl::DEFAULT_PORT;
    bool nrepl_port_given = false;
    std::string nrepl_bind = "127.0.0.1";
    bool telemetry = false;
    std::string telemetry_host = extemp::telemetry::DEFAULT_HOST;
    std::uint16_t telemetry_port = extemp::telemetry::DEFAULT_PORT;
    bool repl_mode = false;
    std::string sharedir;  // --share-dir, empty when not given
    // exec (without --wait) and compile: exit once the code has finished,
    // nothing is scheduled and every process is idle
    bool exit_when_done = false;
    // the file a subcommand was given, looked for before anything starts
    std::string file;
};

enum class ParseResult : std::uint8_t { Continue, Exit };

// A Scheme string literal for Text.
std::string scheme_string(std::string_view Text) {
    std::string out = "\"";
    for (const char c : Text) {
        if (c == '\\' || c == '"') {
            out += '\\';
        }
        out += c;
    }
    return out + '"';
}

// Set Out from a whole-number option the parser has already checked; false if
// the number doesn't fit.
template <typename T>
bool set_whole(const extemp::cli::Invocation& Inv, std::string_view Name, T& Out) {
    const auto text = Inv.get(Name);
    if (!text) {
        return true;
    }
    T value{};
    const auto [end, ec] = std::from_chars(text->data(), text->data() + text->size(), value);
    if (ec != std::errc()) {
        std::cerr << "extempore: --" << Name << " " << *text << " is too large" << std::endl;
        return false;
    }
    Out = value;
    return true;
}

// extempore test with several files: each runs in a process of its own, so no
// file's result depends on the ones before it.
int run_test_files(const extemp::cli::Invocation& Inv) {
    const std::string self = extemp::univ::executable_file();
    if (self.empty()) {
        std::cerr << "extempore: can't find the extempore executable to run each test file with"
                  << std::endl;
        return 2;
    }
    std::vector<std::string> failed;
    for (const auto& file : Inv.files) {
        std::vector<std::string> args{self, "test", file};
        const auto options = extemp::cli::optionArguments(Inv);
        args.insert(args.end(), options.begin(), options.end());
        const std::vector<llvm::StringRef> argv(args.begin(), args.end());
        std::cout << "\n=== " << file << std::endl;
        std::string error;
        const int rc = llvm::sys::ExecuteAndWait(self, argv, std::nullopt, {}, 0, 0, &error);
        if (rc != 0) {
            failed.push_back(file);
            if (!error.empty()) {
                std::cerr << "extempore: " << error << std::endl;
            }
        }
    }
    std::cout << "\n" << Inv.files.size() << " test files, " << failed.size() << " failed";
    for (const auto& file : failed) {
        std::cout << "\n  " << file;
    }
    std::cout << std::endl;
    return failed.empty() ? 0 : 1;
}

// extempore fmt: format the .xtm files named (a directory's, recursively),
// or stdin to stdout. With --check it changes nothing, lists the files which
// aren't formatted and exits 1 if there are any.
int run_fmt(const extemp::cli::Invocation& Inv) {
    namespace fs = std::filesystem;
    const bool check = Inv.has("check");
    if (Inv.files.empty()) {
        const std::string text{std::istreambuf_iterator<char>(std::cin), {}};
        const auto result = extemp::format::format(text);
        if (!result) {
            std::cerr << "extempore: " << result.error() << std::endl;
            return 1;
        }
        if (check) {
            return *result == text ? 0 : 1;
        }
        std::cout << *result;
        return 0;
    }
    std::vector<fs::path> files;
    for (const auto& name : Inv.files) {
        std::error_code ec;
        if (!fs::is_directory(name, ec)) {
            files.emplace_back(name);
            continue;
        }
        for (auto it = fs::recursive_directory_iterator(name, ec); it != fs::end(it);
             it.increment(ec)) {
            const auto leaf = it->path().filename().string();
            if (it->is_directory(ec) && (leaf.starts_with('.') || leaf == "aot-cache")) {
                it.disable_recursion_pending();
            } else if (it->is_regular_file(ec) && it->path().extension() == ".xtm") {
                files.push_back(it->path());
            }
        }
    }
    std::ranges::sort(files);
    int status = 0;
    for (const auto& file : files) {
        std::ifstream in(file, std::ios::binary);
        if (!in) {
            std::cerr << "extempore: can't read " << file.string() << std::endl;
            status = 1;
            continue;
        }
        const std::string text{std::istreambuf_iterator<char>(in), {}};
        const auto result = extemp::format::format(text);
        if (!result) {
            std::cerr << "extempore: " << file.string() << ": " << result.error() << std::endl;
            status = 1;
        } else if (*result != text) {
            if (check) {
                std::cout << file.string() << std::endl;
                status = 1;
            } else if (!(std::ofstream(file, std::ios::binary) << *result)) {
                std::cerr << "extempore: can't write " << file.string() << std::endl;
                status = 1;
            }
        }
    }
    return status;
}

// A session's greeting, above the startup messages: for a person at a
// terminal only, so it goes straight to stderr rather than into the log, and
// never into a pipe, a log file or a -q run. Plain ASCII, which every console
// draws.
void print_greeting() {
    namespace log = extemp::log;
    if (!log::is_terminal(stderr) || !log::enabled(log::Level::Info)) {
        return;
    }
    const std::string text = log::dim("   .-.     .-.     .-.\n"
                                      "  /   \\   /   \\   /   \\     ") +
                             log::bold("e x t e m p o r e") + "\n" +
                             log::dim("-'     '-'     '-'     '-   cyberphysical programming") +
                             "\n\n";
    std::fputs(text.c_str(), stderr);
}

// Which messages show (include/Log.h): a session says what it is doing, the
// subcommands only what goes wrong; then EXTEMPORE_LOG, then -q and -v.
void configure_logging(const extemp::cli::Invocation& Inv) {
    namespace log = extemp::log;
    namespace univ = extemp::univ;
    const bool session = univ::MODE == univ::Mode::Session;
    log::Settings logging;
    logging.filter.base = session ? log::Level::Info : log::Level::Warning;
    if (const char* spec = std::getenv("EXTEMPORE_LOG")) {
        if (const auto bad = log::parse_filter(spec, logging.filter); !bad.empty()) {
            std::cerr << "extempore: EXTEMPORE_LOG: can't read \"" << bad
                      << "\" (a level, or COMPONENT=LEVEL)" << std::endl;
        }
    }
    if (Inv.has("q")) {
        logging.filter.base = log::Level::Error;
    }
    const auto more = Inv.all("v").size();
    logging.filter.base = log::Level(std::min<std::size_t>(std::size_t(logging.filter.base) + more,
                                                           std::size_t(log::Level::Trace)));
    const std::string_view when = Inv.get("timestamps").value_or("auto");
    logging.timestamps =
        when == "always" || (when == "auto" && session && !log::is_terminal(stderr));
    log::configure(logging);
    log::start();
}

// Act on a parsed command line (src/CommandLine.cpp). Returns Exit, with the
// process's exit status, when there is no runtime to start.
ParseResult apply_invocation(const extemp::cli::Invocation& Inv, Settings& settings, int& status) {
    namespace cli = extemp::cli;
    namespace jit = extemp::jit;
    namespace log = extemp::log;
    namespace lsp = extemp::lsp;
    namespace nrepl = extemp::nrepl;
    namespace univ = extemp::univ;
    using cli::Command;
    using extemp::AudioDevice;
    status = 0;
    log::decide_colour(Inv.get("color").value_or("auto"));
    for (const auto& notice : Inv.notices) {
        std::cerr << "extempore: " << notice << std::endl;
    }
    if (!Inv.error.empty()) {
        std::cerr << "extempore: " << Inv.error << " (see extempore --help)" << std::endl;
        status = 2;
        return ParseResult::Exit;
    }
    if (Inv.help) {
        std::cout << cli::help(Inv.command);
        return ParseResult::Exit;
    }
    switch (Inv.command) {
    case Command::Version:
        std::cout << "Extempore " << EXTEMPORE_VERSION << std::endl;
        return ParseResult::Exit;
    case Command::Devices:
        AudioDevice::printDevices();
        return ParseResult::Exit;
    case Command::Fmt:
        status = run_fmt(Inv);
        return ParseResult::Exit;
    case Command::Send:
    case Command::Buffer:
    case Command::Repl:
    case Command::Lsp:
    case Command::Status: {
        // clients of a running extempore: nothing of the runtime starts here
        nrepl::client::Target target;
        if (const auto host = Inv.get("host")) {
            target.host = std::string(*host);
        }
        std::uint16_t port = 0;
        if (Inv.has("port")) {
            if (!set_whole(Inv, "port", port)) {
                status = 2;
                return ParseResult::Exit;
            }
            target.port = port;
        }
        target.process = std::string(Inv.get("process").value_or(""));
        target.client = std::string(Inv.get("as").value_or(""));
        if (const char* env = std::getenv("EXTEMPORE_CLIENT"); target.client.empty() && env) {
            target.client = env;
        }
        if (Inv.command == Command::Status) {
            status = nrepl::client::status(target);
        } else if (Inv.command == Command::Lsp) {
            status = lsp::run(target);
        } else if (Inv.command == Command::Repl) {
            status = nrepl::client::repl(target, false);
        } else if (Inv.command == Command::Buffer) {
            nrepl::client::BufferOptions options;
            options.file = Inv.files.front();
            options.old = Inv.get("old");
            options.replacement = std::string(Inv.get("new").value_or(""));
            options.append = Inv.get("append");
            options.send = Inv.has("send");
            status = nrepl::client::buffer(target, options);
        } else {
            nrepl::client::SendOptions options;
            if (!Inv.files.empty()) {
                options.code = Inv.files.front();
            }
            options.file = std::string(Inv.get("file").value_or(""));
            options.buffer = Inv.has("buffer");
            if (!set_whole(Inv, "line", options.line) ||
                !set_whole(Inv, "column", options.column)) {
                status = 2;
                return ParseResult::Exit;
            }
            status = nrepl::client::send(target, options);
        }
        return ParseResult::Exit;
    }
    case Command::Test:
        if (Inv.files.size() > 1) {
            status = run_test_files(Inv);
            return ParseResult::Exit;
        }
        break;
    default:
        break;
    }

    // options of every subcommand which starts a runtime
    if (const auto dir = Inv.get("share-dir")) {
        settings.sharedir = std::string(*dir);
    }
    if (Inv.has("no-base")) {
        univ::EXT_LOADBASE = false;
    }
    bool ok = set_whole(Inv, "opt-level", jit::OPTIMIZATION_LEVEL) &&
              set_whole(Inv, "sample-rate", univ::SAMPLE_RATE) &&
              set_whole(Inv, "channels", univ::CHANNELS) &&
              set_whole(Inv, "frames", univ::NUM_FRAMES) &&
              set_whole(Inv, "in-channels", univ::IN_CHANNELS);
    if (ok && (univ::SAMPLE_RATE == 0 || univ::NUM_FRAMES == 0 || univ::CHANNELS == 0)) {
        std::cerr << "extempore: --sample-rate, --frames and --channels must be more than 0"
                  << std::endl;
        ok = false;
    }
    if (!ok) {
        status = 2;
        return ParseResult::Exit;
    }
    for (const auto& [name, value] : Inv.scriptArgs) {
        univ::CMDPARAMS[name] = value;
    }
    const std::string file = Inv.files.empty() ? std::string() : Inv.files.front();
    settings.file = file;
    // loads File, and has the run exit with status 1 if a form in it failed
    const auto load = [](const std::string& File) {
        return "(if (not (sys:load " + scheme_string(File) + ")) (sys:note-failure))";
    };

    switch (Inv.command) {
    case Command::Session: {
        const std::string expr(Inv.get("e").value_or(""));
        if (!file.empty() && !expr.empty()) {
            settings.initexpr = "(begin (sys:load " + scheme_string(file) + ") " + expr + ")";
        } else if (!file.empty()) {
            settings.initexpr = "(sys:load " + scheme_string(file) + ")";
        } else {
            settings.initexpr = expr;
        }
        // a device is an index, or a regex on its name
        const auto device = [&](std::string_view Name, uint32_t& Index, std::string& Pattern) {
            if (const auto value = Inv.get(Name)) {
                const auto [end, ec] =
                    std::from_chars(value->data(), value->data() + value->size(), Index);
                if (ec != std::errc() || end != value->data() + value->size()) {
                    Pattern = std::string(*value);
                }
            }
        };
        device("device", univ::AUDIO_DEVICE, univ::AUDIO_DEVICE_NAME);
        device("in-device", univ::AUDIO_IN_DEVICE, univ::AUDIO_IN_DEVICE_NAME);
        int latency = 0;
        if (!set_whole(Inv, "latency", latency)) {
            status = 2;
            return ParseResult::Exit;
        }
        univ::AUDIO_OUTPUT_LATENCY = latency / 1000.0;
        univ::AUDIO_NONE = Inv.has("no-audio");
        if (Inv.has("realtime")) {
#ifdef _WIN32
            SetPriorityClass(GetCurrentProcess(), REALTIME_PRIORITY_CLASS);
#else
            std::cerr << "extempore: --realtime is for Windows only" << std::endl;
#endif
        }
        if (Inv.has("repl")) {
#ifndef _WIN32
            settings.repl_mode = true;
#else
            std::cerr << "extempore: --repl is not supported on Windows" << std::endl;
            status = 2;
            return ParseResult::Exit;
#endif
        }
        if (Inv.has("nrepl-port")) {
            settings.nrepl_port_given = true;
        }
        if (!set_whole(Inv, "nrepl-port", settings.nrepl_port) ||
            !set_whole(Inv, "legacy-port", settings.primary_port)) {
            status = 2;
            return ParseResult::Exit;
        }
        if (const auto bind = Inv.get("nrepl-bind")) {
            settings.nrepl_bind = std::string(*bind);
        }
        if (Inv.has("no-nrepl")) {
            settings.nrepl = false;
        }
        settings.telemetry =
            Inv.has("telemetry") || Inv.has("telemetry-port") || Inv.has("telemetry-host");
        if (!set_whole(Inv, "telemetry-port", settings.telemetry_port)) {
            status = 2;
            return ParseResult::Exit;
        }
        if (settings.telemetry_port == 0) {
            std::cerr << "extempore: --telemetry-port 0 is not a port to send to" << std::endl;
            status = 2;
            return ParseResult::Exit;
        }
        if (const auto host = Inv.get("telemetry-host")) {
            settings.telemetry_host = std::string(*host);
        }
        if (Inv.has("no-legacy-server")) {
            univ::LEGACY_SERVER = false;
        }
    } break;
    case Command::Exec:
        univ::MODE = univ::Mode::Exec;
        settings.exit_when_done = !Inv.has("wait");
        settings.initexpr = file.empty() ? std::string(Inv.get("e").value_or("")) : load(file);
        break;
    case Command::Test: {
        univ::MODE = univ::Mode::Test;
        std::string report;
        if (const auto dir = Inv.get("junit")) {
            std::error_code ec;
            std::filesystem::create_directories(std::filesystem::path(*dir), ec);
            // named as ctest names them: the file's path with its slashes
            // flattened
            std::string safe = file;
            std::ranges::replace(safe, '/', '_');
            std::ranges::replace(safe, '\\', '_');
            std::ranges::replace(safe, ':', '_');
            report = " " + scheme_string((std::filesystem::path(*dir) / (safe + ".xml")).string());
        }
        settings.initexpr = "(xtmtest-run-tests " + scheme_string(file) + " #t #t" + report + ")";
    } break;
    case Command::Render: {
        univ::MODE = univ::Mode::Render;
        univ::AUDIO_OUTFILE_PATH = std::string(Inv.get("o").value_or(""));
        univ::AUDIO_OUTFILE_DURATION =
            std::strtod(std::string(Inv.get("duration").value_or("0")).c_str(), nullptr);
        univ::SEEDED = true;
        if (!set_whole(Inv, "seed", univ::SEED)) {
            status = 2;
            return ParseResult::Exit;
        }
        settings.initexpr = load(file);
    } break;
    case Command::Compile:
        univ::MODE = univ::Mode::Compile;
        univ::EXT_LOADBASE = false;  // a library loads what it needs; an executable never has base
        settings.exit_when_done = true;
        if (const auto arch = Inv.get("arch")) {
            univ::ARCH = std::string(*arch);
        }
        if (const auto cpu = Inv.get("cpu")) {
            univ::CPU = std::string(*cpu);
        }
        for (const auto attr : Inv.all("attr")) {
            univ::ATTRS.emplace_back(attr);
        }
        if (Inv.has("exe")) {
            // xtc:aot:compile-xtm-exe reads these two with sys:cmdarg
            if (const auto link = Inv.get("link")) {
                univ::CMDPARAMS["link"] = std::string(*link);
            }
            if (Inv.has("dll")) {
                univ::CMDPARAMS["dll"] = "";
            }
            settings.initexpr = "(xtc:aot:compile-xtm-exe " + scheme_string(file) + ")";
        } else if (Inv.has("dll")) {
            settings.initexpr = "(xtc:aot:compile-xtm-file " + scheme_string(file) + " #t)";
        } else if (const auto name = Inv.get("name")) {
            settings.initexpr = "(xtc:aot:compile-xtm-file " + scheme_string(file) + " #f " +
                                scheme_string(*name) + ")";
        } else {
            settings.initexpr = "(xtc:aot:compile-xtm-file " + scheme_string(file) + ")";
        }
        break;
    case Command::Send:
    case Command::Buffer:
    case Command::Repl:
    case Command::Lsp:
    case Command::Status:
    case Command::Fmt:
    case Command::Devices:
    case Command::Version:
        break;
    }

    // only a session and a render have an audio device (the render's is a file)
    if (univ::MODE != univ::Mode::Session && univ::MODE != univ::Mode::Render) {
        univ::AUDIO_NONE = true;
    }
    configure_logging(Inv);
    return ParseResult::Continue;
}

}  // namespace

EXPORT int extempore_init(int argc, char** argv) {
    const std::string primary_name("primary");
    const std::string utility_name("utility");
    // Under ctest or a pipe stdout would be fully buffered, and a process
    // killed for hanging would lose the lines which say how far it got.
    std::setvbuf(stdout, nullptr, _IOLBF, BUFSIZ);
#ifndef _WIN32
    install_signal_handlers();
#else
    WSADATA wsadata;
    WSAStartup(0x0202, &wsadata);  // I didn't seem to need to call this... but (?)
    SetConsoleCtrlHandler(PHANDLER_ROUTINE(CtrlHandler), TRUE);
#endif

    Settings settings;
    int status = 0;
    const std::vector<std::string_view> args(argv + (argc > 0 ? 1 : 0), argv + argc);
    if (apply_invocation(extemp::cli::parse(args), settings, status) == ParseResult::Exit) {
        return status;
    }
    extemp::univ::resolve_dirs(settings.sharedir);
    if (!settings.file.empty()) {
        // sys:load looks in the working directory, then in the share dir
        std::error_code ec;
        const std::filesystem::path file(settings.file);
        if (!std::filesystem::exists(file, ec) &&
            !std::filesystem::exists(std::filesystem::path(extemp::univ::SHARE_DIR) / file, ec)) {
            std::cerr << "extempore: can't find " << settings.file << std::endl;
            return 2;
        }
    }
    const int primary_port = settings.primary_port;
    const int utility_port = primary_port - 1;
    const bool session = extemp::univ::MODE == extemp::univ::Mode::Session;
#ifdef _WIN32
    // on Windows with MCJIT we need to add "-elf" to the target triple, see
    // http://lists.cs.uiuc.edu/pipermail/llvmdev/2013-December/068407.html
    if (extemp::univ::ARCH.empty()) {
        extemp::univ::ARCH = llvm::sys::getProcessTriple() + "-elf";
    }
#endif

    if (extemp::univ::AUDIO_NONE) {
        if (extemp::univ::TIME_DIVISION == 1) {
            extemp::univ::TIME_DIVISION = 4;
        }
        extemp::TaskScheduler::I()->setFrames(extemp::univ::NUM_FRAMES);
    }
    // an offline render runs the scheduler itself, from its render thread
    if (extemp::univ::MODE != extemp::univ::Mode::Render) {
        extemp::TaskScheduler::I()->start();
    }
    if (session) {
        print_greeting();
    }
    extemp::jit::initLLVM();
#ifdef __APPLE__
    // we need to instantiate NSApp before potentially
    // calling something OSXy (like a window) inside
    // an initexpr.
    // We DONT want to start the run loop though as it
    // never exits - do that below
    [NSApplication sharedApplication];
#endif
    if (!extemp::univ::AUDIO_NONE) {
        extemp::AudioDevice* dev = extemp::AudioDevice::I();
        dev->start();
    } else if (session) {
        extemp::log::info(extemp::log::audio, "Audio: none (--no-audio)");
    }

    // The processes below live for the whole run and are never
    // destroyed: primary->start(true) subsumes this thread and (quit) ends the
    // process with _Exit, so they are deliberately leaked rather than owned.
    if (!session) {
        // every subcommand: a single process, no servers, no utility process
        auto* primary = new extemp::SchemeProcess(extemp::univ::SHARE_DIR, primary_name,
                                                  primary_port, false, settings.initexpr);
        extemp::AudioDevice::startFileDriver();
        if (settings.exit_when_done) {
            std::thread([] {
                const std::atomic<bool> never{false};
                extemp::SchemeProcess::waitAllDone(never);
                extemp::ffi::exitExtempore(extemp::univ::failed() ? 1 : 0);
            }).detach();
        }
        primary->start(true);  // this will not return
        return 0;
    }

    // a session: utility + primary processes with server threads
    auto* utility =
        new extemp::SchemeProcess(extemp::univ::SHARE_DIR, utility_name, utility_port, false);
    if (!utility->start()) {
        extemp::log::error("the utility process failed to start");
        extemp::log::flush();
        exit(1);
    }
    auto* primary = new extemp::SchemeProcess(extemp::univ::SHARE_DIR, primary_name, primary_port,
                                              false, settings.initexpr);

    // The default port being taken (usually by another extempore) costs only
    // the nREPL server; a port asked for by name is worth stopping for, and so
    // is a --repl with no server to talk to. The utility process's threads are
    // already running, so end the process as (quit) does: exit() would run
    // static destructors under them.
    const bool serving =
        settings.nrepl && extemp::nrepl::start(settings.nrepl_bind, settings.nrepl_port);
    if (settings.nrepl && !serving && (settings.nrepl_port_given || settings.repl_mode)) {
        if (settings.repl_mode && !settings.nrepl_port_given) {
            extemp::log::error(
                "--repl needs the nREPL server: give it a free port with --nrepl-port");
        }
        extemp::log::flush();
        std::_Exit(1);
    }

    // Asked for by name, so worth stopping for, as the nREPL port is.
    if (settings.telemetry) {
        std::string reason;
        if (!extemp::telemetry::start(settings.telemetry_host, settings.telemetry_port, reason)) {
            extemp::log::error("--telemetry: {}", reason);
            extemp::log::flush();
            std::_Exit(1);
        }
    }

    if (settings.repl_mode) {
        // Runs for the life of the process and needs none of EXTThread's
        // scheduling features, so a detached std::thread does. It talks to
        // this session's own server, whichever port that got.
        extemp::nrepl::client::Target target;
        target.host = settings.nrepl_bind == "0.0.0.0" ? "127.0.0.1" : settings.nrepl_bind;
        target.port = extemp::nrepl::boundPort();
        std::thread([target] { extemp::nrepl::client::repl(target, true); }).detach();
    }

    extemp::AudioDevice::startFileDriver();
    // the primary process runs on this thread (process thread 0)
    primary->start(true);  // this will not return
    return 0;
}

int main(int argc, char** argv) {
    // nothing is expected to throw, but an allocation can fail anywhere
    try {
        return extempore_init(argc, argv);
    } catch (const std::exception& e) {
        std::fprintf(stderr, "extempore: %s\n", e.what());
        return 1;
    }
}
