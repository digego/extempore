#include "LanguageServer.h"

#include "Bencode.h"
#include "FormFinder.h"
#include "Formatter.h"

#include "llvm/Support/JSON.h"
#include "llvm/Support/raw_ostream.h"

#include <algorithm>
#include <cctype>
#include <chrono>
#include <condition_variable>
#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <thread>
#include <vector>

#ifdef _WIN32
#include <fcntl.h>
#include <io.h>
#endif

namespace extemp::lsp {

namespace {

namespace json = llvm::json;
using nrepl::client::Connection;

// --- text positions --------------------------------------------------------

// A position as LSP gives it: both from 0, the character counted in UTF-16
// code units unless the client agreed to UTF-8.
struct Position {
    std::size_t line = 0;
    std::size_t character = 0;
};

std::size_t offsetAt(std::string_view Text, Position At, bool Utf8) {
    std::size_t offset = 0;
    for (std::size_t line = 0; line < At.line; ++line) {
        const auto newline = Text.find('\n', offset);
        if (newline == std::string_view::npos) {
            return Text.size();
        }
        offset = newline + 1;
    }
    std::size_t units = 0;
    while (units < At.character && offset < Text.size() && Text[offset] != '\n') {
        const auto lead = static_cast<unsigned char>(Text[offset]);
        const std::size_t bytes = lead < 0x80 ? 1 : lead < 0xE0 ? 2 : lead < 0xF0 ? 3 : 4;
        units += Utf8 ? bytes : (bytes == 4 ? 2 : 1);
        offset = std::min(offset + bytes, Text.size());
    }
    return offset;
}

Position positionAt(std::string_view Text, std::size_t Offset, bool Utf8) {
    Offset = std::min(Offset, Text.size());
    Position at;
    std::size_t lineStart = 0;
    for (std::size_t i = 0; i < Offset; ++i) {
        if (Text[i] == '\n') {
            ++at.line;
            lineStart = i + 1;
        }
    }
    for (std::size_t i = lineStart; i < Offset;) {
        const auto lead = static_cast<unsigned char>(Text[i]);
        const std::size_t bytes = lead < 0x80 ? 1 : lead < 0xE0 ? 2 : lead < 0xF0 ? 3 : 4;
        at.character += Utf8 ? bytes : (bytes == 4 ? 2 : 1);
        i += bytes;
    }
    return at;
}

// True if [Begin, End) is a selection to evaluate as it stands. An empty range
// is a cursor, and so is a range of one character: that is what a cursor is
// in an editor whose cursor is a selection (helix, kakoune).
bool isSelection(std::string_view Text, std::size_t Begin, std::size_t End) {
    if (End <= Begin || Begin >= Text.size()) {
        return false;
    }
    const auto lead = static_cast<unsigned char>(Text[Begin]);
    const std::size_t bytes = lead < 0x80 ? 1 : lead < 0xE0 ? 2 : lead < 0xF0 ? 3 : 4;
    return End > Begin + bytes;
}

std::size_t endOfLine(std::string_view Text, std::size_t Offset) {
    const auto newline = Text.find('\n', Offset);
    return newline == std::string_view::npos ? Text.size() : newline;
}

// file:///home/me/a%20song.xtm -> /home/me/a song.xtm (and file:///C:/x -> C:/x)
std::string pathFromUri(std::string_view Uri) {
    if (!Uri.starts_with("file://")) {
        return std::string(Uri);
    }
    Uri.remove_prefix(7);
    std::string path;
    for (std::size_t i = 0; i < Uri.size(); ++i) {
        if (Uri[i] == '%' && i + 2 < Uri.size()) {
            const std::string hex(Uri.substr(i + 1, 2));
            char* end = nullptr;
            const long value = std::strtol(hex.c_str(), &end, 16);
            if (end == hex.c_str() + 2) {
                path.push_back(char(value));
                i += 2;
                continue;
            }
        }
        path.push_back(Uri[i]);
    }
    if (path.size() > 2 && path[0] == '/' && path[2] == ':') {
        path.erase(0, 1);  // a Windows drive
    }
    return path;
}

// /home/me/a song.xtm -> file:///home/me/a%20song.xtm (and C:\x -> file:///C:/x)
std::string uriFromPath(std::string_view Path) {
    std::string uri = "file://";
    if (!Path.starts_with('/')) {
        uri += '/';  // a Windows path starts with its drive
    }
    for (const char c : Path) {
        const auto byte = static_cast<unsigned char>(c);
        if (c == '\\') {
            uri += '/';
        } else if (std::isalnum(byte) || std::string_view("/-._~:").contains(c)) {
            uri += c;
        } else {
            static const char* const hex = "0123456789ABCDEF";
            uri += '%';
            uri += hex[byte >> 4];
            uri += hex[byte & 15];
        }
    }
    return uri;
}

// True if the two paths name one file.
bool sameFile(const std::string& A, const std::string& B) {
    std::error_code ec;
    if (std::filesystem::equivalent(A, B, ec) && !ec) {
        return true;
    }
    // a file which isn't there (a buffer never saved) is the same file if the
    // two paths come to the same thing: the extempore gives a path in full
    const auto whole = [](const std::string& Path) {
        std::error_code failed;
        const auto resolved = std::filesystem::weakly_canonical(Path, failed);
        return failed ? std::filesystem::path(Path).lexically_normal() : resolved;
    };
    return whole(A) == whole(B);
}

// Text to add at the end of a buffer: a blank line after what is there, and a
// newline at its own end.
std::string appended(std::string_view Buffer, std::string_view Text) {
    std::string added;
    if (!Buffer.empty()) {
        added = Buffer.ends_with("\n\n") ? "" : Buffer.ends_with('\n') ? "\n" : "\n\n";
    }
    added += Text;
    if (!added.ends_with('\n')) {
        added += '\n';
    }
    return added;
}

// A character of a symbol, as far as finding the one at the cursor goes.
bool isSymbolChar(char C) {
    return static_cast<unsigned char>(C) > ' ' && C != '(' && C != ')' && C != '"' && C != ';' &&
           C != '\'' && C != '`' && C != ',';
}

std::string trimmed(std::string_view Text) {
    const auto first = Text.find_first_not_of(" \t\r\n");
    if (first == std::string_view::npos) {
        return {};
    }
    const auto last = Text.find_last_not_of(" \t\r\n");
    return std::string(Text.substr(first, last - first + 1));
}

// A form's text with each line's indentation and trailing whitespace taken
// out, which is what formatting changes: a diagnostic keyed by it stays with
// its form when the form is reindented.
std::string formKey(std::string_view Form) {
    std::string key;
    for (std::size_t start = 0; start < Form.size();) {
        auto end = Form.find('\n', start);
        if (end == std::string_view::npos) {
            end = Form.size();
        }
        const std::string_view line = Form.substr(start, end - start);
        const auto first = line.find_first_not_of(" \t");
        const auto last = line.find_last_not_of(" \t\r");
        if (first != std::string_view::npos) {
            key += line.substr(first, last - first + 1);
        }
        key += '\n';
        start = end + 1;
    }
    return key;
}

std::string firstLine(std::string_view Text) {
    const std::string text = trimmed(Text);
    return text.substr(0, text.find('\n'));
}

// --- the server ------------------------------------------------------------

struct Document {
    std::string text;
    std::optional<std::int64_t> version;  // the editor's number for this text
    // Forms whose last evaluation failed, by formKey, with the report. A
    // diagnostic follows its form about the file, and through reformatting,
    // and goes when the form is edited or evaluates cleanly.
    std::map<std::string, std::string, std::less<>> failed;
    // Reader problems are found when the file is opened or saved. Once shown
    // they follow each edit until they are fixed; a form which is open only
    // because it is being typed isn't called a problem.
    bool hasProblems = false;
};

// An evaluation which has been sent and not yet finished.
struct Pending {
    std::string uri;
    std::string key;     // the form's formKey, for its diagnostic ("" for none)
    bool whole = false;  // the whole buffer
    std::string out;
    std::string err;
    std::vector<std::string> values;
    // from extempore/error: what went wrong, of what kind, and the line its
    // form starts on
    std::string message;
    std::string kind;
    std::int64_t errorLine = 0;
    bool failed = false;
    bool interrupted = false;
    // With evalResults "response", the executeCommand request to answer when
    // it finishes, and the range of what was sent (none for the whole buffer)
    std::optional<json::Value> request;
    std::optional<json::Object> range;
};

// A question the main thread is waiting on the answer to (completions, lookup).
struct Query {
    bool answered = false;
    bencode::Dict reply;
};

// An edit asked of the editor (workspace/applyEdit) for an extempore/buffer
// request, which is answered when the editor says whether it made it.
struct Edit {
    std::shared_ptr<struct Link> link;
    std::int64_t number = 0;  // the request's
    std::string text;         // the buffer with the edit made
    std::size_t begin = 0;    // where the new text is in it
    std::size_t end = 0;
};

// The connection to an extempore, and the thread reading from it.
struct Link {
    Connection connection;
    std::string host;
    std::uint16_t port = 0;
    std::string session;
    // the id of our extempore/editor request, which what others ask of our
    // buffers arrives under
    std::string editorId;
    std::map<std::string, Pending, std::less<>> pending;  // by request id
    std::map<std::string, std::shared_ptr<Query>, std::less<>> queries;
    bool alive = true;
};

enum MessageType : std::uint8_t { Error = 1, Warning = 2, Info = 3, Log = 4 };

class Server {
  public:
    explicit Server(nrepl::client::Target Defaults) : m_target(std::move(Defaults)) {}

    int run() {
        for (;;) {
            std::optional<json::Value> message = readMessage();
            if (!message) {
                return m_shutdown ? 0 : 1;  // stdin closed
            }
            const json::Object* object = message->getAsObject();
            if (!object) {
                continue;
            }
            const auto method = object->getString("method");
            const json::Value* id = object->get("id");
            const json::Object* params = object->getObject("params");
            static const json::Object none;
            if (!method) {
                // a response to something we asked, which only an edit is
                if (id) {
                    const std::lock_guard<std::mutex> lock(m_mutex);
                    editAnswered(*id, *object);
                }
                continue;
            }
            if (*method == "exit") {
                return m_shutdown ? 0 : 1;
            }
            std::unique_lock<std::mutex> lock(m_mutex);
            if (id) {
                request(*method, *id, params ? *params : none, lock);
            } else {
                notification(*method, params ? *params : none);
            }
        }
    }

  private:
    // --- transport

    std::optional<json::Value> readMessage() {
        std::size_t length = 0;
        std::string line;
        for (;;) {
            line.clear();
            for (int c = std::fgetc(stdin); c != '\n'; c = std::fgetc(stdin)) {
                if (c == EOF) {
                    return std::nullopt;
                }
                line.push_back(char(c));
            }
            if (!line.empty() && line.back() == '\r') {
                line.pop_back();
            }
            if (line.empty()) {
                break;
            }
            if (line.starts_with("Content-Length:")) {
                length = std::strtoul(line.c_str() + 15, nullptr, 10);
            }
        }
        std::string body(length, '\0');
        if (length && std::fread(body.data(), 1, length, stdin) != length) {
            return std::nullopt;
        }
        auto parsed = json::parse(body);
        if (!parsed) {
            llvm::consumeError(parsed.takeError());
            return json::Value(nullptr);
        }
        return std::move(*parsed);
    }

    void write(json::Object Message) {
        Message["jsonrpc"] = "2.0";
        std::string body;
        llvm::raw_string_ostream stream(body);
        stream << json::Value(std::move(Message));
        stream.flush();
        const std::lock_guard<std::mutex> lock(m_outMutex);
        std::fprintf(stdout, "Content-Length: %zu\r\n\r\n", body.size());
        std::fwrite(body.data(), 1, body.size(), stdout);
        std::fflush(stdout);
    }

    void respond(const json::Value& Id, json::Value Result) {
        write(json::Object{{"id", Id}, {"result", std::move(Result)}});
    }

    void notify(llvm::StringRef Method, json::Value Params) {
        write(json::Object{{"method", Method}, {"params", std::move(Params)}});
    }

    void showMessage(MessageType Type, const std::string& Text) {
        notify("window/showMessage",
               json::Object{{"type", int(Type)}, {"message", json::fixUTF8(Text)}});
    }

    // --- requests and notifications (m_mutex is held)

    void request(llvm::StringRef Method, const json::Value& Id, const json::Object& Params,
                 std::unique_lock<std::mutex>& Lock) {
        if (Method == "initialize") {
            respond(Id, initialize(Params));
        } else if (Method == "shutdown") {
            m_shutdown = true;
            // an editor may keep a stopped server's diagnostics on show
            for (const auto& document : m_documents) {
                notify("textDocument/publishDiagnostics",
                       json::Object{{"uri", document.first}, {"diagnostics", json::Array{}}});
            }
            respond(Id, nullptr);
        } else if (Method == "textDocument/documentSymbol") {
            respond(Id, symbols(uriOf(Params)));
        } else if (Method == "textDocument/foldingRange") {
            respond(Id, folds(uriOf(Params)));
        } else if (Method == "textDocument/formatting") {
            respond(Id, formatting(Params, false));
        } else if (Method == "textDocument/rangeFormatting") {
            respond(Id, formatting(Params, true));
        } else if (Method == "textDocument/codeAction") {
            respond(Id, codeActions(Params));
        } else if (Method == "textDocument/completion") {
            respond(Id, completion(Params, Lock));
        } else if (Method == "completionItem/resolve") {
            respond(Id, resolve(Params, Lock));
        } else if (Method == "textDocument/hover") {
            respond(Id, hover(Params, Lock));
        } else if (Method == "textDocument/signatureHelp") {
            respond(Id, signatureHelp(Params, Lock));
        } else if (Method == "textDocument/definition") {
            respond(Id, definition(Params, Lock));
        } else if (Method == "workspace/executeCommand") {
            if (!executeCommand(Id, Params)) {
                respond(Id, nullptr);
            }
        } else {
            write(json::Object{
                {"id", Id},
                {"error", json::Object{{"code", -32601},
                                       {"message", ("no such method: " + Method).str()}}}});
        }
    }

    void notification(llvm::StringRef Method, const json::Object& Params) {
        const json::Object* document = Params.getObject("textDocument");
        const std::string uri(document ? document->getString("uri").value_or("") : "");
        if (Method == "textDocument/didOpen" && document) {
            Document& doc = m_documents[uri];
            doc.text = std::string(document->getString("text").value_or(""));
            doc.version = document->getInteger("version");
            doc.hasProblems = !forms::problems(doc.text).empty();
            publishDiagnostics(uri);
            // its extempore, if one is running, learns of this editor now: an
            // eval or a completion finds one which starts later
            connect(pathFromUri(uri), true);
        } else if (Method == "textDocument/didChange") {
            const json::Array* changes = Params.getArray("contentChanges");
            const auto found = m_documents.find(uri);
            if (!changes || changes->empty() || found == m_documents.end()) {
                return;
            }
            // full-document sync: the last change is the whole text
            if (const json::Object* change = changes->back().getAsObject()) {
                found->second.text = std::string(change->getString("text").value_or(""));
            }
            found->second.version = document->getInteger("version");
            changed(uri, found->second, false);
        } else if (Method == "textDocument/didSave") {
            const auto found = m_documents.find(uri);
            if (found != m_documents.end()) {
                if (const auto text = Params.getString("text")) {
                    found->second.text = std::string(*text);
                }
                changed(uri, found->second, true);
            }
        } else if (Method == "textDocument/didClose") {
            if (m_documents.erase(uri)) {
                notify("textDocument/publishDiagnostics",
                       json::Object{{"uri", uri}, {"diagnostics", json::Array{}}});
            }
        }
    }

    static std::string uriOf(const json::Object& Params) {
        const json::Object* document = Params.getObject("textDocument");
        return std::string(document ? document->getString("uri").value_or("") : "");
    }

    json::Value initialize(const json::Object& Params) {
        if (const json::Object* options = Params.getObject("initializationOptions")) {
            if (const auto host = options->getString("host")) {
                m_target.host = std::string(*host);
            }
            if (const auto port = options->getInteger("port")) {
                m_target.port = std::uint16_t(*port);
            }
            if (const auto process = options->getString("process")) {
                m_target.process = std::string(*process);
            }
            m_evalResults = options->getString("evalResults") == llvm::StringRef("response");
        }
        // evals go under the editor's name, unless the command line gave one
        if (m_target.client.empty()) {
            const json::Object* info = Params.getObject("clientInfo");
            const auto name = info ? info->getString("name") : std::nullopt;
            m_target.client = name && !name->empty() ? std::string(*name) : "lsp";
        }
        // UTF-16 positions unless the client offers UTF-8, which needs no
        // conversion
        if (const json::Object* capabilities = Params.getObject("capabilities")) {
            if (const json::Object* workspace = capabilities->getObject("workspace")) {
                m_applyEdit = workspace->getBoolean("applyEdit").value_or(false);
                const json::Object* edits = workspace->getObject("workspaceEdit");
                m_versionedEdits = edits && edits->getBoolean("documentChanges").value_or(false);
            }
            if (const json::Object* general = capabilities->getObject("general")) {
                if (const json::Array* encodings = general->getArray("positionEncodings")) {
                    for (const auto& encoding : *encodings) {
                        if (encoding.getAsString() == llvm::StringRef("utf-8")) {
                            m_utf8 = true;
                        }
                    }
                }
            }
        }
        return json::Object{
            {"capabilities",
             json::Object{
                 {"positionEncoding", m_utf8 ? "utf-8" : "utf-16"},
                 {"textDocumentSync", json::Object{{"openClose", true},
                                                   {"change", 1},  // the whole document each time
                                                   {"save", json::Object{{"includeText", false}}}}},
                 {"documentSymbolProvider", true},
                 {"foldingRangeProvider", true},
                 {"documentFormattingProvider", true},
                 {"documentRangeFormattingProvider", true},
                 {"codeActionProvider", true},
                 // a quote starts a value which an argument may have a set of
                 {"completionProvider",
                  json::Object{{"triggerCharacters", json::Array{"'"}}, {"resolveProvider", true}}},
                 {"hoverProvider", true},
                 {"signatureHelpProvider",
                  json::Object{{"triggerCharacters", json::Array{"(", " "}}}},
                 {"definitionProvider", true},
                 {"executeCommandProvider",
                  json::Object{{"commands", json::Array{"extempore.eval", "extempore.evalBuffer",
                                                        "extempore.interrupt"}}}},
             }},
            {"serverInfo", json::Object{{"name", "extempore"}}},
        };
    }

    // --- what a parser can say

    json::Object range(const Document& Doc, std::size_t Begin, std::size_t End) const {
        return rangeIn(Doc.text, Begin, End);
    }

    json::Object rangeIn(std::string_view Text, std::size_t Begin, std::size_t End) const {
        const Position begin = positionAt(Text, Begin, m_utf8);
        const Position end = positionAt(Text, End, m_utf8);
        return json::Object{
            {"start", json::Object{{"line", std::int64_t(begin.line)},
                                   {"character", std::int64_t(begin.character)}}},
            {"end", json::Object{{"line", std::int64_t(end.line)},
                                 {"character", std::int64_t(end.character)}}},
        };
    }

    // Which of these a definition is: a function, a variable, a type or a
    // type's alias.
    static int definitionKind(std::string_view Text, const forms::Definition& Of, int Function,
                              int Variable, int Type, int Alias) {
        if (Of.head == "bind-func" || Of.head.starts_with("define-macro") ||
            Of.head == "bind-macro" || Of.head.starts_with("bind-lib") || Of.head == "bind-poly" ||
            Text.substr(Of.nameOffset - 1, 1) == "(") {
            return Function;
        }
        return Of.head == "bind-type" ? Type : Of.head == "bind-alias" ? Alias : Variable;
    }

    json::Value symbols(const std::string& Uri) {
        json::Array result;
        const auto found = m_documents.find(Uri);
        if (found == m_documents.end()) {
            return result;
        }
        const Document& doc = found->second;
        for (const auto& definition : forms::definitions(doc.text)) {
            // 12 function, 13 variable, 23 struct, 5 class (a type alias)
            const int kind = definitionKind(doc.text, definition, 12, 13, 23, 5);
            result.push_back(json::Object{
                {"name", json::fixUTF8(std::string(definition.name))},
                {"detail", std::string(definition.head)},
                {"kind", kind},
                {"range", range(doc, definition.form.begin, definition.form.end)},
                {"selectionRange",
                 range(doc, definition.nameOffset, definition.nameOffset + definition.name.size())},
            });
        }
        return result;
    }

    json::Value folds(const std::string& Uri) {
        json::Array result;
        const auto found = m_documents.find(Uri);
        if (found == m_documents.end()) {
            return result;
        }
        for (const auto& form : forms::topLevel(found->second.text)) {
            const Position begin = positionAt(found->second.text, form.begin, m_utf8);
            const Position end = positionAt(found->second.text, form.end, m_utf8);
            if (end.line > begin.line) {
                result.push_back(json::Object{{"startLine", std::int64_t(begin.line)},
                                              {"endLine", std::int64_t(end.line)}});
            }
        }
        return result;
    }

    // The edits which format a document (extempore fmt), or the lines of a
    // range of it: none if it doesn't read. Formatting keeps the line breaks,
    // so a line of the formatted text replaces the same line of the document,
    // and only the lines which change are sent (an editor keeps its cursors
    // and marks on the others). The whole document's edits also take in what
    // follows the last line: blank lines at the end, and a final newline.
    json::Value formatting(const json::Object& Params, bool InRange) {
        json::Array edits;
        const auto found = m_documents.find(uriOf(Params));
        if (found == m_documents.end()) {
            return edits;
        }
        const Document& doc = found->second;
        const auto result = format::format(doc.text);
        if (!result || *result == doc.text) {
            return edits;
        }
        const std::string_view now = doc.text;
        const std::string_view then = *result;
        const auto lineStarts = [](std::string_view Text) {
            std::vector<std::size_t> starts{0};
            for (std::size_t i = 0; i < Text.size(); ++i) {
                if (Text[i] == '\n') {
                    starts.push_back(i + 1);
                }
            }
            return starts;
        };
        const auto nowStarts = lineStarts(now);
        const auto thenStarts = lineStarts(then);
        // [begin, end) of a line, without its newline
        const auto lineOf = [](std::string_view Text, const std::vector<std::size_t>& Starts,
                               std::size_t Line) {
            const std::size_t end = Line + 1 < Starts.size() ? Starts[Line + 1] - 1 : Text.size();
            return std::pair{Starts[Line], end};
        };
        const std::size_t lines = std::min(nowStarts.size(), thenStarts.size());
        std::size_t first = 0;
        std::size_t last = lines - 1;
        const json::Object* where = InRange ? Params.getObject("range") : nullptr;
        if (where) {
            first = positionAt(now, offsetIn(doc, where->getObject("start")), m_utf8).line;
            last = std::min(last,
                            positionAt(now, offsetIn(doc, where->getObject("end")), m_utf8).line);
        }
        for (std::size_t line = first; line <= last; ++line) {
            const auto [begin, end] = lineOf(now, nowStarts, line);
            const auto [newBegin, newEnd] = lineOf(then, thenStarts, line);
            if (now.substr(begin, end - begin) != then.substr(newBegin, newEnd - newBegin)) {
                edits.push_back(json::Object{
                    {"range", range(doc, begin, end)},
                    {"newText", std::string(then.substr(newBegin, newEnd - newBegin))}});
            }
        }
        if (!where) {
            const std::size_t tail = lineOf(now, nowStarts, lines - 1).second;
            const std::size_t newTail = lineOf(then, thenStarts, lines - 1).second;
            if (now.substr(tail) != then.substr(newTail)) {
                edits.push_back(json::Object{{"range", range(doc, tail, now.size())},
                                             {"newText", std::string(then.substr(newTail))}});
            }
        }
        return edits;
    }

    // The offset of an LSP position ({line, character}) in a document.
    std::size_t offsetIn(const Document& Doc, const json::Object* At) const {
        Position position;
        if (At) {
            position.line = std::size_t(At->getInteger("line").value_or(0));
            position.character = std::size_t(At->getInteger("character").value_or(0));
        }
        return offsetAt(Doc.text, position, m_utf8);
    }

    json::Value codeActions(const json::Object& Params) {
        const std::string uri = uriOf(Params);
        const json::Object* where = Params.getObject("range");
        json::Array result;
        if (uri.empty() || !where) {
            return result;
        }
        const auto found = m_documents.find(uri);
        const bool selection =
            found != m_documents.end() &&
            isSelection(found->second.text, offsetIn(found->second, where->getObject("start")),
                        offsetIn(found->second, where->getObject("end")));
        const auto action = [&](const char* Title, const char* Command, json::Value Argument) {
            result.push_back(json::Object{
                {"title", Title},
                {"command", json::Object{{"title", Title},
                                         {"command", Command},
                                         {"arguments", json::Array{std::move(Argument)}}}},
            });
        };
        action(selection ? "Evaluate selection" : "Evaluate top-level form", "extempore.eval",
               json::Object{{"uri", uri}, {"range", json::Object(*where)}});
        action("Evaluate buffer", "extempore.evalBuffer", json::Object{{"uri", uri}});
        return result;
    }

    // --- completion and hover: questions for the extempore, when there is one

    // Asks the extempore and waits a moment for its answer. A process which
    // is busy with an evaluation answers after it, which is too late for a
    // menu, so nothing is asked while one of ours is running. Lock (m_mutex)
    // is released while waiting.
    std::optional<bencode::Dict> ask(const std::string& Uri, bencode::Dict Message,
                                     std::unique_lock<std::mutex>& Lock) {
        if (!connect(pathFromUri(Uri), true)) {
            return std::nullopt;
        }
        const std::shared_ptr<Link> link = m_link;
        if (!link->pending.empty()) {
            return std::nullopt;  // it answers after the evaluation
        }
        Message["session"] = bencode::Value(link->session);
        const std::string id = link->connection.send(std::move(Message));
        if (id.empty()) {
            link->alive = false;
            return std::nullopt;
        }
        const auto query = std::make_shared<Query>();
        link->queries.emplace(id, query);
        m_answered.wait_for(Lock, std::chrono::milliseconds(1500),
                            [&] { return query->answered || !link->alive; });
        link->queries.erase(id);
        if (!query->answered) {
            return std::nullopt;
        }
        return std::move(query->reply);
    }

    // The symbol at (or ending at) a position: [begin, end) in the text.
    static std::pair<std::size_t, std::size_t> symbolAt(std::string_view Text, std::size_t Offset,
                                                        bool Whole) {
        std::size_t begin = std::min(Offset, Text.size());
        std::size_t end = begin;
        while (begin > 0 && isSymbolChar(Text[begin - 1])) {
            --begin;
        }
        while (Whole && end < Text.size() && isSymbolChar(Text[end])) {
            ++end;
        }
        return {begin, end};
    }

    // The call the cursor at Offset is in, as a completions or lookup request
    // takes it.
    static void addCall(bencode::Dict& Message, std::string_view Text, std::size_t Offset) {
        const auto call = forms::callAt(Text, Offset);
        if (!call || call->head.empty()) {
            return;
        }
        Message["extempore/head"] = bencode::Value(call->head);
        Message["extempore/arg"] = bencode::Value(std::int64_t(call->argument));
        bencode::List before;
        for (const auto argument : call->before) {
            before.emplace_back(argument);
        }
        Message["extempore/before"] = bencode::Value(std::move(before));
        if (call->quoted) {
            Message["extempore/quoted"] = bencode::Value(1);
        }
    }

    // What the extempore knows of a name (the info of a lookup), and the name
    // it knows it by: osc:[double,double]* is osc with its type, and sys:load
    // is one name, so the whole of it is asked for first. With a Text and an
    // Offset, the name is where that cursor is.
    struct Known {
        std::string name;
        bencode::Dict info;
        std::string field(const char* Key) const {
            return std::string(bencode::findString(info, Key));
        }
    };
    std::optional<Known> lookup(const std::string& Uri, std::string Name,
                                std::unique_lock<std::mutex>& Lock, std::string_view Text = {},
                                std::size_t Offset = 0) {
        for (int attempt = 0; attempt < 2; ++attempt) {
            bencode::Dict message{{"op", bencode::Value("lookup")}, {"sym", bencode::Value(Name)}};
            if (!Text.empty()) {
                addCall(message, Text, Offset);
            }
            auto reply = ask(Uri, std::move(message), Lock);
            const bencode::Value* info = reply ? bencode::find(*reply, "info") : nullptr;
            if (info && info->isDict()) {
                return Known{std::move(Name), info->dict};
            }
            const auto colon = Name.find(':');
            if (!reply || colon == std::string::npos || colon == 0) {
                break;
            }
            Name.erase(colon);
        }
        return std::nullopt;
    }

    // (name arg ...) for a function, and the name alone for anything else
    static std::string signature(const Known& Of) {
        const std::string args = Of.field("arglists-str");
        if (args.size() > 2) {
            return "(" + Of.name + " " + args.substr(1);
        }
        return args == "()" ? "(" + Of.name + ")" : Of.name;
    }

    // What is shown of a name: how it is called and its type (or for a value
    // an argument can take, its detail), what kind of thing it is, and its
    // documentation.
    static std::string described(const Known& Of) {
        std::string text = "```extempore\n" + signature(Of);
        const std::string type = Of.field("extempore/type");
        if (const std::string& note = type.empty() ? Of.field("extempore/detail") : type;
            !note.empty()) {
            text += "  ; " + note;
        }
        text += "\n```";
        if (const std::string kind = Of.field("extempore/kind"); !kind.empty() && kind != "value") {
            text += "\n\n" + kind;
        }
        if (const std::string doc = Of.field("doc"); !doc.empty()) {
            text += "\n\n" + doc;
        }
        return text;
    }

    static json::Object markdown(const std::string& Text) {
        return json::Object{{"kind", "markdown"}, {"value", json::fixUTF8(Text)}};
    }

    // Completions come in the order they are sent: the values the argument at
    // the cursor can take, then the names bound around the cursor and the
    // buffer's own definitions (which need no extempore), then everything the
    // extempore has defined.
    json::Value completion(const json::Object& Params, std::unique_lock<std::mutex>& Lock) {
        json::Array items;
        bool more = false;
        const auto result = [&] {
            return json::Object{{"isIncomplete", more}, {"items", std::move(items)}};
        };
        const std::string uri = uriOf(Params);
        const auto found = m_documents.find(uri);
        if (found == m_documents.end()) {
            return result();
        }
        // a copy: the document can change while the extempore is asked
        const std::string text = found->second.text;
        const std::size_t cursor = offsetIn(found->second, Params.getObject("position"));
        const auto [begin, end] = symbolAt(text, cursor, false);
        const std::string prefix = text.substr(begin, end - begin);
        const auto call = forms::callAt(text, cursor);
        const bool quoted = call && call->quoted;
        if (prefix.empty() && !call) {
            return result();
        }
        // what is replaced is said outright: editors differ over where a word
        // with a colon or a star in it begins
        const json::Object replaced = range(found->second, begin, end);
        std::vector<std::string> seen;
        const auto add = [&](const std::string& Name, int Kind, const std::string& Insert,
                             const std::string& Detail) -> json::Object* {
            if (std::ranges::find(seen, Name) != seen.end()) {
                return nullptr;
            }
            seen.push_back(Name);
            // an editor sorts by this, which keeps the order they come in
            std::string order = std::to_string(items.size());
            order.insert(0, 6 - std::min<std::size_t>(order.size(), 6), '0');
            json::Object item{
                {"label", json::fixUTF8(Name)},
                {"kind", Kind},
                {"sortText", std::move(order)},
                {"filterText", json::fixUTF8(Name)},
                {"textEdit", json::Object{{"range", json::Object(replaced)},
                                          {"newText", json::fixUTF8(Insert)}}},
            };
            if (!Detail.empty()) {
                item["detail"] = json::fixUTF8(Detail);
            }
            items.push_back(std::move(item));
            return items.back().getAsObject();
        };

        bencode::Dict message{{"op", bencode::Value("completions")},
                              {"prefix", bencode::Value(prefix)}};
        addCall(message, text, cursor);
        const auto reply = ask(uri, std::move(message), Lock);
        const bencode::Value* candidates = reply ? bencode::find(*reply, "completions") : nullptr;
        static const bencode::List none;
        const bencode::List& sent = candidates && candidates->isList() ? candidates->list : none;
        if (const bencode::Value* flag =
                reply ? bencode::find(*reply, "extempore/more") : nullptr) {
            more = flag->isInteger() && flag->integer == 1;
        }
        // a name the extempore has defined is described when it is the one
        // chosen (resolve): its arguments, type and documentation
        const auto describedLater = [&](json::Object& Item, const std::string& Name) {
            Item["data"] = json::Object{{"uri", uri}, {"name", json::fixUTF8(Name)}};
        };
        const auto each = [&](bool Values) {
            for (const auto& candidate : sent) {
                if (!candidate.isDict()) {
                    continue;
                }
                const std::string name(bencode::findString(candidate.dict, "candidate"));
                const auto type = bencode::findString(candidate.dict, "type");
                if ((type == "value") != Values) {
                    continue;
                }
                // 3 function, 14 keyword, 7 class, 20 enum member, 6 variable
                const int kind = type == "function"                            ? 3
                                 : (type == "macro" || type == "special-form") ? 14
                                 : type == "class"                             ? 7
                                 : Values                                      ? 20
                                                                               : 6;
                // a value is a symbol, which needs its quote
                json::Object* item =
                    add(name, kind, Values && !quoted ? "'" + name : name,
                        std::string(bencode::findString(candidate.dict, "extempore/detail")));
                if (!item) {
                    continue;
                }
                if (const auto doc = bencode::findString(candidate.dict, "doc"); !doc.empty()) {
                    (*item)["documentation"] = json::fixUTF8(doc);
                } else if (!Values) {
                    describedLater(*item, name);
                }
            }
        };
        each(true);
        if (!prefix.empty() && !quoted) {
            for (const auto local : forms::localsAt(text, begin)) {
                if (local.starts_with(prefix)) {
                    add(std::string(local), 6, std::string(local), "local");
                }
            }
            for (const auto& defined : forms::definitions(text)) {
                // not the name being typed
                if (!defined.name.starts_with(prefix) || defined.nameOffset == begin) {
                    continue;
                }
                const std::string name(defined.name);
                json::Object* item = add(name, definitionKind(text, defined, 3, 6, 7, 7), name,
                                         std::string(defined.head));
                const bool evaluated = std::ranges::any_of(sent, [&](const auto& Candidate) {
                    return Candidate.isDict() &&
                           bencode::findString(Candidate.dict, "candidate") == defined.name;
                });
                if (item && evaluated) {
                    describedLater(*item, name);
                }
            }
        }
        each(false);
        return result();
    }

    // The completion item which is chosen, with how the name is called and
    // its documentation.
    json::Value resolve(const json::Object& Item, std::unique_lock<std::mutex>& Lock) {
        json::Object item(Item);
        const json::Object* data = Item.getObject("data");
        const auto uri = data ? data->getString("uri") : std::nullopt;
        const auto name = data ? data->getString("name") : std::nullopt;
        if (!uri || !name) {
            return item;
        }
        if (const auto known = lookup(uri->str(), name->str(), Lock)) {
            std::string detail = signature(*known);
            if (const std::string type = known->field("extempore/type"); !type.empty()) {
                detail += "  ; " + type;
            }
            item["detail"] = json::fixUTF8(detail);
            std::string text = known->field("extempore/kind");
            if (const std::string doc = known->field("doc"); !doc.empty()) {
                text += (text.empty() ? "" : "\n\n") + doc;
            }
            if (!text.empty()) {
                item["documentation"] = markdown(text);
            }
        }
        return item;
    }

    json::Value hover(const json::Object& Params, std::unique_lock<std::mutex>& Lock) {
        const std::string uri = uriOf(Params);
        const auto found = m_documents.find(uri);
        if (found == m_documents.end()) {
            return nullptr;
        }
        const std::string text = found->second.text;
        const std::size_t cursor = offsetIn(found->second, Params.getObject("position"));
        const auto [begin, end] = symbolAt(text, cursor, true);
        if (end == begin) {
            return nullptr;
        }
        json::Object where = range(found->second, begin, end);
        const auto known = lookup(uri, text.substr(begin, end - begin), Lock, text, begin);
        if (!known) {
            return nullptr;
        }
        return json::Object{{"contents", markdown(described(*known))}, {"range", std::move(where)}};
    }

    // How the function whose call the cursor is in is called, with the
    // argument the cursor is in marked.
    json::Value signatureHelp(const json::Object& Params, std::unique_lock<std::mutex>& Lock) {
        const std::string uri = uriOf(Params);
        const auto found = m_documents.find(uri);
        if (found == m_documents.end()) {
            return nullptr;
        }
        const std::string text = found->second.text;
        const auto call =
            forms::callAt(text, offsetIn(found->second, Params.getObject("position")));
        if (!call || call->head.empty()) {
            return nullptr;
        }
        const std::size_t argument = call->argument;
        const auto known = lookup(uri, std::string(call->head), Lock);
        if (!known || known->field("arglists-str").empty()) {
            return nullptr;
        }
        const std::string label = signature(*known);
        // each argument's place in the label, which starts "(name "; the one
        // after a dot takes every argument from there on
        json::Array parameters;
        bool rest = false;
        const std::size_t close = label.size() - 1;
        std::size_t i = std::min(known->name.size() + 1, close);
        while (i < close) {
            if (label[i] == ' ') {
                ++i;
                continue;
            }
            const std::size_t start = i;
            for (int depth = 0; i < close && (depth > 0 || label[i] != ' '); ++i) {
                depth += label[i] == '(' ? 1 : label[i] == ')' ? -1 : 0;
            }
            if (label.substr(start, i - start) == ".") {
                rest = true;
                continue;
            }
            const auto unit = [&](std::size_t Offset) {
                return std::int64_t(positionAt(label, Offset, false).character);
            };
            parameters.push_back(json::Object{{"label", json::Array{unit(start), unit(i)}}});
        }
        if (parameters.empty()) {
            rest = false;
        }
        const auto active =
            std::int64_t(rest ? std::min(argument, parameters.size() - 1) : argument);
        json::Object shown{{"label", json::fixUTF8(label)},
                           {"parameters", std::move(parameters)},
                           {"activeParameter", active}};
        std::string about = known->field("extempore/type");
        if (const std::string doc = known->field("doc"); !doc.empty()) {
            about += (about.empty() ? "" : "\n\n") + doc;
        }
        if (!about.empty()) {
            shown["documentation"] = markdown(about);
        }
        return json::Object{{"signatures", json::Array{std::move(shown)}},
                            {"activeSignature", 0},
                            {"activeParameter", active}};
    }

    // Where a name is defined: in this buffer if it is defined here, or else
    // in the file the extempore had it from. The file is read for the place:
    // it may have been edited since it was loaded, and the line the extempore
    // gives is for a file which no longer has the definition.
    json::Value definition(const json::Object& Params, std::unique_lock<std::mutex>& Lock) {
        const std::string uri = uriOf(Params);
        const auto found = m_documents.find(uri);
        if (found == m_documents.end()) {
            return nullptr;
        }
        const std::string text = found->second.text;
        const std::size_t cursor = offsetIn(found->second, Params.getObject("position"));
        const auto [begin, end] = symbolAt(text, cursor, true);
        if (end == begin) {
            return nullptr;
        }
        const std::string name = text.substr(begin, end - begin);
        // the place of Name's definition in Text
        const auto placeIn = [&](std::string_view Text,
                                 std::string_view Name) -> std::optional<json::Object> {
            for (const auto& defined : forms::definitions(Text)) {
                if (defined.name == Name) {
                    return rangeIn(Text, defined.nameOffset,
                                   defined.nameOffset + defined.name.size());
                }
            }
            return std::nullopt;
        };
        const auto location = [](const std::string& Uri, json::Object Range) {
            return json::Object{{"uri", Uri}, {"range", std::move(Range)}};
        };
        for (const std::string_view here :
             {std::string_view(name), std::string_view(name).substr(0, name.find(':'))}) {
            if (auto place = placeIn(text, here)) {
                return location(uri, std::move(*place));
            }
        }
        const auto known = lookup(uri, name, Lock);
        if (!known) {
            return nullptr;
        }
        const std::string file = known->field("file");
        if (file.empty()) {
            return nullptr;
        }
        const bencode::Value* line = bencode::find(known->info, "line");
        const std::int64_t at =
            line && line->isInteger() ? std::max<std::int64_t>(line->integer, 1) : 1;
        json::Object fallback{
            {"start", json::Object{{"line", at - 1}, {"character", 0}}},
            {"end", json::Object{{"line", at - 1}, {"character", 0}}},
        };
        const auto open = std::ranges::find_if(m_documents, [&](const auto& Entry) {
            return sameFile(pathFromUri(Entry.first), file);
        });
        if (open != m_documents.end()) {
            auto place = placeIn(open->second.text, known->name);
            return location(open->first, place ? std::move(*place) : std::move(fallback));
        }
        std::ifstream in(file, std::ios::binary);
        const std::string contents{std::istreambuf_iterator<char>(in),
                                   std::istreambuf_iterator<char>()};
        auto place = placeIn(contents, known->name);
        return location(uriFromPath(file), place ? std::move(*place) : std::move(fallback));
    }

    // --- diagnostics

    // The document's text changed (or was saved).
    void changed(const std::string& Uri, Document& Doc, bool Saved) {
        if (Saved || Doc.hasProblems) {
            Doc.hasProblems = !forms::problems(Doc.text).empty();
        }
        // a failed form which has been edited is no longer that form
        if (!Doc.failed.empty()) {
            std::map<std::string, std::string, std::less<>> still;
            for (const auto& form : forms::topLevel(Doc.text)) {
                const auto key =
                    formKey(std::string_view(Doc.text).substr(form.begin, form.end - form.begin));
                if (const auto found = Doc.failed.find(key); found != Doc.failed.end()) {
                    still.insert(*found);
                }
            }
            Doc.failed = std::move(still);
        }
        publishDiagnostics(Uri);
    }

    void publishDiagnostics(const std::string& Uri) {
        const auto found = m_documents.find(Uri);
        if (found == m_documents.end()) {
            return;
        }
        const Document& doc = found->second;
        json::Array diagnostics;
        const auto add = [&](std::size_t Begin, std::size_t End, const std::string& Message) {
            diagnostics.push_back(json::Object{
                {"range", range(doc, Begin, End)},
                {"severity", 1},
                {"source", "extempore"},
                {"message", json::fixUTF8(Message)},
            });
        };
        if (doc.hasProblems) {
            for (const auto& problem : forms::problems(doc.text)) {
                add(problem.offset, std::min(problem.offset + 1, doc.text.size()),
                    std::string(problem.message));
            }
        }
        if (!doc.failed.empty()) {
            for (const auto& form : forms::topLevel(doc.text)) {
                const auto found_ = doc.failed.find(
                    formKey(std::string_view(doc.text).substr(form.begin, form.end - form.begin)));
                if (found_ != doc.failed.end()) {
                    // on the form's first line, the only place nREPL names
                    add(form.begin, std::min(endOfLine(doc.text, form.begin), form.end),
                        found_->second);
                }
            }
        }
        notify("textDocument/publishDiagnostics",
               json::Object{{"uri", Uri}, {"diagnostics", std::move(diagnostics)}});
    }

    // --- evaluation

    // An eval answers its request itself when it finishes if the client asked
    // for evalResults "response" (true is returned); otherwise the request is
    // answered at once with null, and the result is told with showMessage.
    bool executeCommand(const json::Value& Id, const json::Object& Params) {
        const auto command = Params.getString("command").value_or("");
        const json::Array* arguments = Params.getArray("arguments");
        const json::Object* argument =
            arguments && !arguments->empty() ? arguments->front().getAsObject() : nullptr;
        if (command == "extempore.interrupt") {
            if (m_link && m_link->alive && !m_link->pending.empty()) {
                m_link->connection.send(
                    bencode::Dict{{"op", bencode::Value("interrupt")},
                                  {"session", bencode::Value(m_link->session)}});
            } else {
                showMessage(Info, "nothing is being evaluated");
            }
            return false;
        }
        if (command != "extempore.eval" && command != "extempore.evalBuffer") {
            showMessage(Error, ("extempore: no such command: " + command).str());
            return false;
        }
        const std::string uri(argument ? argument->getString("uri").value_or("") : "");
        const auto found = m_documents.find(uri);
        if (found == m_documents.end()) {
            showMessage(Error,
                        std::string(command) + " takes {uri, range} for a document which is open");
            return false;
        }
        const Document& doc = found->second;
        const std::string path = pathFromUri(uri);
        Pending pending;
        pending.uri = uri;
        if (m_evalResults) {
            pending.request = Id;
        }
        bencode::Dict message;
        if (command == "extempore.evalBuffer") {
            pending.whole = true;
            message = {{"op", bencode::Value("load-file")},
                       {"file", bencode::Value(doc.text)},
                       {"file-path", bencode::Value(path)}};
        } else {
            const json::Object* where = argument->getObject("range");
            const std::size_t begin = offsetIn(doc, where ? where->getObject("start") : nullptr);
            const std::size_t end = offsetIn(doc, where ? where->getObject("end") : nullptr);
            const auto form = forms::at(doc.text, begin);
            if (form) {
                pending.key = formKey(
                    std::string_view(doc.text).substr(form->begin, form->end - form->begin));
            }
            std::string code;
            std::int64_t line = 1;
            if (isSelection(doc.text, begin, end)) {
                code = doc.text.substr(begin, end - begin);
                line = std::int64_t(positionAt(doc.text, begin, m_utf8).line) + 1;
                pending.range = range(doc, begin, end);
            } else if (form) {
                code = doc.text.substr(form->begin, form->end - form->begin);
                line = std::int64_t(form->line);
                pending.range = range(doc, form->begin, form->end);
            } else {
                showMessage(Warning, "there is no form here to evaluate");
                return false;
            }
            message = {{"op", bencode::Value("eval")},
                       {"code", bencode::Value(std::move(code))},
                       {"file", bencode::Value(path)},
                       {"line", bencode::Value(line)}};
        }
        if (!connect(path, false)) {
            return false;
        }
        message["session"] = bencode::Value(m_link->session);
        message["extempore/client"] = bencode::Value(m_target.client);
        const std::string id = m_link->connection.send(std::move(message));
        if (id.empty()) {
            m_link->alive = false;
            showMessage(Error, "extempore went away");
            return false;
        }
        const bool answersLater = pending.request.has_value();
        m_link->pending.emplace(id, std::move(pending));
        return answersLater;
    }

    // Makes sure there is a connection to the extempore for a file at Path.
    // If there is none to be had, a command says so to the user; a question
    // asked on the user's behalf (Quiet) doesn't, and isn't asked again for a
    // few seconds.
    bool connect(const std::string& Path, bool Quiet) {
        const std::uint16_t port = nrepl::client::findPort(m_target.port, Path);
        if (m_link && m_link->alive && m_link->port == port && m_link->host == m_target.host) {
            return true;
        }
        const auto now = std::chrono::steady_clock::now();
        if (Quiet && now - m_lastFailure < std::chrono::seconds(3)) {
            return false;
        }
        if (m_link) {
            m_link->connection.shutdown();  // its reader thread ends
        }
        const auto link = std::make_shared<Link>();
        link->host = m_target.host;
        link->port = port;
        const std::string where = link->host + ":" + std::to_string(port);
        if (const std::string why = link->connection.open(link->host, port); !why.empty()) {
            m_link.reset();
            m_lastFailure = now;
            if (!Quiet) {
                showMessage(Error, "no extempore to talk to: no nREPL server at " + where + " (" +
                                       why + ")");
            }
            return false;
        }
        bencode::Dict clone{{"op", bencode::Value("clone")}};
        if (!m_target.process.empty()) {
            clone["extempore/process"] = bencode::Value(m_target.process);
        }
        bencode::Dict reply;
        if (!link->connection.request(std::move(clone), reply) ||
            bencode::findString(reply, "new-session").empty()) {
            m_link.reset();
            m_lastFailure = now;
            const auto err = bencode::findString(reply, "err");
            if (!Quiet) {
                showMessage(Error, err.empty() ? "the extempore at " + where + " gave no session"
                                               : trimmed(err));
            }
            return false;
        }
        link->session = std::string(bencode::findString(reply, "new-session"));
        link->editorId = link->connection.send(bencode::Dict{
            {"op", bencode::Value("extempore/editor")}, {"name", bencode::Value(m_target.client)}});
        m_link = link;
        std::thread([this, link] { readFrom(link); }).detach();
        return true;
    }

    // The reader thread of one connection: every message extempore sends.
    void readFrom(const std::shared_ptr<Link>& Link_) {
        bencode::Dict message;
        while (Link_->connection.read(message) == Connection::Read::Message) {
            const std::lock_guard<std::mutex> lock(m_mutex);
            const auto id = bencode::findString(message, "id");
            if (!id.empty() && id == Link_->editorId) {
                bufferRequest(Link_, message);
                continue;
            }
            if (const auto query = Link_->queries.find(id); query != Link_->queries.end()) {
                query->second->reply = std::move(message);
                query->second->answered = true;
                m_answered.notify_all();
                continue;
            }
            const auto found = Link_->pending.find(id);
            if (found == Link_->pending.end()) {
                continue;
            }
            Pending& pending = found->second;
            pending.out += bencode::findString(message, "out");
            pending.err += bencode::findString(message, "err");
            if (const bencode::Value* value = bencode::find(message, "value");
                value && value->isString()) {
                pending.values.push_back(value->string);
            }
            if (const bencode::Value* error = bencode::find(message, "extempore/error");
                error && error->isDict()) {
                if (const bencode::Value* line = bencode::find(error->dict, "line");
                    line && line->isInteger()) {
                    pending.errorLine = line->integer;
                }
                pending.message = std::string(bencode::findString(error->dict, "message"));
                pending.kind = std::string(bencode::findString(error->dict, "kind"));
            }
            using nrepl::client::hasStatus;
            pending.failed |= hasStatus(message, "eval-error") || hasStatus(message, "error");
            pending.interrupted |= hasStatus(message, "interrupted");
            if (hasStatus(message, "done")) {
                finished(pending);
                Link_->pending.erase(found);
            }
        }
        const std::lock_guard<std::mutex> lock(m_mutex);
        Link_->alive = false;
        m_answered.notify_all();
        if (!Link_->pending.empty()) {
            bool told = false;
            for (auto& [id, pending] : Link_->pending) {
                if (pending.request) {
                    pending.failed = true;
                    pending.message = "extempore went away before the evaluation finished";
                    answer(pending);
                } else if (!told) {
                    showMessage(Error, "extempore went away before the evaluation finished");
                    told = true;
                }
            }
            Link_->pending.clear();
        }
    }

    // --- buffers: what another client of the extempore asks of them
    // (extempore buffer, through the server's extempore/buffer op)

    // Reads the buffer of the file asked for, or asks the editor to change
    // it, which editAnswered answers. A file which isn't open here is
    // not-open, for the server to try its other editors.
    void bufferRequest(const std::shared_ptr<Link>& Link_, const bencode::Dict& Message) {
        const bencode::Value* number = bencode::find(Message, "extempore/buffer");
        if (!number || !number->isInteger()) {
            return;
        }
        bencode::Dict reply{{"op", bencode::Value("extempore/buffer-reply")},
                            {"extempore/buffer", bencode::Value(number->integer)}};
        const auto answer = [&](const char* Key, bencode::Value Is) {
            reply[Key] = std::move(Is);
            Link_->connection.send(std::move(reply));
        };
        const std::string file(bencode::findString(Message, "file"));
        const auto found = std::ranges::find_if(m_documents, [&](const auto& Entry) {
            return sameFile(pathFromUri(Entry.first), file);
        });
        if (found == m_documents.end()) {
            answer("not-open", 1);
            return;
        }
        const std::string& uri = found->first;
        const Document& doc = found->second;
        const auto action = bencode::findString(Message, "action");
        if (action == "read") {
            answer("text", doc.text);
            return;
        }
        if (action != "edit") {
            answer("err", "extempore/buffer has no action " + std::string(action) + "\n");
            return;
        }
        std::size_t begin = doc.text.size();
        std::size_t end = begin;
        std::string replacement;
        if (const bencode::Value* append = bencode::find(Message, "append")) {
            replacement = appended(doc.text, append->string);
        } else {
            const auto old = bencode::findString(Message, "old");
            begin = old.empty() ? std::string::npos : doc.text.find(old);
            if (begin == std::string::npos) {
                answer("err", "the buffer of " + file + " has no such text to replace\n");
                return;
            }
            if (doc.text.find(old, begin + 1) != std::string::npos) {
                answer("err", "that text is in the buffer of " + file +
                                  " more than once: give more of it\n");
                return;
            }
            end = begin + old.size();
            replacement = std::string(bencode::findString(Message, "new"));
        }
        if (!m_applyEdit) {
            answer("err", "the editor (" + m_target.client +
                              ") takes no edits from its language server\n");
            return;
        }
        // with the version, an editor whose buffer has changed since refuses
        json::Object change{{"range", range(doc, begin, end)},
                            {"newText", json::fixUTF8(replacement)}};
        json::Object edit;
        if (m_versionedEdits) {
            json::Object document{{"uri", uri}, {"version", nullptr}};
            if (doc.version) {
                document["version"] = *doc.version;
            }
            edit["documentChanges"] = json::Array{json::Object{
                {"textDocument", std::move(document)}, {"edits", json::Array{std::move(change)}}}};
        } else {
            json::Object changes;
            changes[uri] = json::Array{std::move(change)};
            edit["changes"] = std::move(changes);
        }
        const std::string id = "extempore/edit/" + std::to_string(++m_editsAsked);
        std::string text = doc.text;
        text.replace(begin, end - begin, replacement);
        m_edits.emplace(
            id, Edit{Link_, number->integer, std::move(text), begin, begin + replacement.size()});
        write(json::Object{
            {"id", id},
            {"method", "workspace/applyEdit"},
            {"params", json::Object{{"label", "extempore buffer"}, {"edit", std::move(edit)}}}});
    }

    // The editor's answer to an edit we asked of it.
    void editAnswered(const json::Value& Id, const json::Object& Response) {
        const auto name = Id.getAsString();
        const auto found = name ? m_edits.find(name->str()) : m_edits.end();
        if (found == m_edits.end()) {
            return;
        }
        const Edit edit = std::move(found->second);
        m_edits.erase(found);
        bencode::Dict reply{{"op", bencode::Value("extempore/buffer-reply")},
                            {"extempore/buffer", bencode::Value(edit.number)}};
        const json::Object* result = Response.getObject("result");
        if (result && result->getBoolean("applied").value_or(false)) {
            reply["text"] = bencode::Value(edit.text);
            reply["begin"] = bencode::Value(std::int64_t(edit.begin));
            reply["end"] = bencode::Value(std::int64_t(edit.end));
        } else {
            const json::Object* error = Response.getObject("error");
            const auto why = result  ? result->getString("failureReason")
                             : error ? error->getString("message")
                                     : std::nullopt;
            reply["err"] = bencode::Value("the editor didn't make the edit" +
                                          (why ? ": " + why->str() : std::string()) + "\n");
        }
        edit.link->connection.send(std::move(reply));
    }

    // An evaluation is done: tell the user, and mark or clear its form.
    void finished(Pending& Eval) {
        if (!trimmed(Eval.out).empty() && !Eval.request) {
            notify("window/logMessage",
                   json::Object{{"type", int(Log)}, {"message", json::fixUTF8(Eval.out)}});
        }
        // err alone is a warning, and the evaluation worked
        const bool failed = Eval.failed;
        const auto found = m_documents.find(Eval.uri);
        Document* doc = found == m_documents.end() ? nullptr : &found->second;
        if (doc && Eval.whole) {
            doc->failed.clear();
            // the error names the line its form starts on
            if (failed && Eval.errorLine > 0) {
                for (const auto& form : forms::topLevel(doc->text)) {
                    if (std::int64_t(form.line) == Eval.errorLine) {
                        Eval.key = formKey(
                            std::string_view(doc->text).substr(form.begin, form.end - form.begin));
                    }
                }
            }
        }
        if (Eval.request) {
            if (failed && Eval.message.empty()) {
                Eval.message = trimmed(Eval.err);
            }
            // the buffer's failing form, for the client to show the error at
            if (doc && Eval.whole && failed && Eval.errorLine > 0) {
                for (const auto& form : forms::topLevel(doc->text)) {
                    if (std::int64_t(form.line) == Eval.errorLine) {
                        Eval.range = range(*doc, form.begin, form.end);
                    }
                }
            }
            answer(Eval);
        }
        if (Eval.interrupted) {
            if (!Eval.request) {
                showMessage(Warning, "interrupted");
            }
        } else if (failed) {
            // the message alone where the server gives one: the report around
            // it says where, which the diagnostic's own place already does
            std::string report = trimmed(Eval.message.empty() ? Eval.err : Eval.message);
            if (report.empty()) {
                report = "the evaluation failed";
            }
            if (!Eval.request) {
                showMessage(Error, firstLine(report));
            }
            if (doc && !Eval.key.empty()) {
                doc->failed[Eval.key] = report;
            }
        } else {
            std::string summary = firstLine(Eval.out);
            for (const auto& value : Eval.values) {
                summary += (summary.empty() ? "=> " : "  => ") + value;
            }
            if (const std::string warned = trimmed(Eval.err); !warned.empty()) {
                summary = firstLine(warned) + (summary.empty() ? "" : "  " + summary);
                if (!Eval.request) {
                    showMessage(Warning, summary);
                }
            } else if (!Eval.request) {
                showMessage(Info, summary.empty() ? "evaluated" : summary);
            }
            if (doc && !Eval.key.empty()) {
                doc->failed.erase(Eval.key);
            }
        }
        if (doc) {
            publishDiagnostics(Eval.uri);
        }
    }

    // The answer to an eval's executeCommand request: what it printed, each
    // form's value, and what went wrong if anything did.
    void answer(const Pending& Eval) {
        if (!Eval.request) {
            return;
        }
        json::Array values;
        for (const auto& value : Eval.values) {
            values.push_back(json::fixUTF8(value));
        }
        json::Object result{
            {"values", std::move(values)},
            {"out", json::fixUTF8(Eval.out)},
            {"interrupted", Eval.interrupted},
        };
        if (Eval.failed && !Eval.interrupted) {
            json::Object error{
                {"message",
                 json::fixUTF8(Eval.message.empty() ? "the evaluation failed" : Eval.message)}};
            if (!Eval.kind.empty()) {
                error["kind"] = Eval.kind;
            }
            if (Eval.errorLine > 0) {
                error["line"] = Eval.errorLine;
            }
            result["error"] = std::move(error);
        } else if (const std::string warned = trimmed(Eval.err); !warned.empty()) {
            result["warnings"] = json::fixUTF8(warned);
        }
        if (Eval.range) {
            result["range"] = json::Object(*Eval.range);
        }
        respond(*Eval.request, std::move(result));
    }

    nrepl::client::Target m_target;
    bool m_utf8 = false;
    bool m_applyEdit = false;       // the editor makes edits we ask for,
    bool m_versionedEdits = false;  // and ones against a version of a document
    bool m_evalResults = false;
    bool m_shutdown = false;
    // Guards everything below; the reader threads take it for each message.
    std::mutex m_mutex;
    std::condition_variable m_answered;  // a Query has its reply
    std::chrono::steady_clock::time_point m_lastFailure{};
    std::mutex m_outMutex;
    std::map<std::string, Document> m_documents;  // by URI
    std::shared_ptr<Link> m_link;
    std::map<std::string, Edit, std::less<>> m_edits;  // by the id of our request
    std::int64_t m_editsAsked = 0;
};

}  // namespace

int run(const nrepl::client::Target& Defaults) {
#ifdef _WIN32
    // no newline translation: the protocol counts bytes
    _setmode(_fileno(stdin), _O_BINARY);
    _setmode(_fileno(stdout), _O_BINARY);
#endif
    return Server(Defaults).run();
}

}  // namespace extemp::lsp
