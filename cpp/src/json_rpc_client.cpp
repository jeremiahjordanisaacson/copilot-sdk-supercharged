/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#include "copilot/json_rpc_client.h"

#include <cstdio>
#include <cstring>
#include <random>
#include <sstream>
#include <stdexcept>
#include <vector>

#ifdef _WIN32
#include <io.h>
#define COPILOT_READ(fd, buf, len)  _read(fd, buf, static_cast<unsigned int>(len))
#define COPILOT_WRITE(fd, buf, len) _write(fd, buf, static_cast<unsigned int>(len))
#else
#include <unistd.h>
#define COPILOT_READ(fd, buf, len)  ::read(fd, buf, len)
#define COPILOT_WRITE(fd, buf, len) ::write(fd, buf, len)
#endif

namespace copilot {

// ============================================================================
// Construction / Destruction
// ============================================================================

JsonRpcClient::JsonRpcClient(int readFd, int writeFd)
    : readFd_(readFd), writeFd_(writeFd) {}

JsonRpcClient::~JsonRpcClient() {
    stop();
}

// ============================================================================
// Lifecycle
// ============================================================================

void JsonRpcClient::start() {
    if (running_.load()) return;
    closed_.store(false);
    running_.store(true);
    readerThread_ = std::thread(&JsonRpcClient::readLoop, this);
}

void JsonRpcClient::beginStop() {
    running_.store(false);
    // Wait for a write in progress; later writes see running_ == false.
    { std::lock_guard<std::mutex> lock(writeMutex_); }
    failPendingRequests("client stopped");
}

void JsonRpcClient::stop() {
    beginStop();

    // The reader thread exits at EOF, which the owner causes by ending the
    // transport (terminating the CLI) before calling stop().
    if (readerThread_.joinable()) {
        if (readerThread_.get_id() == std::this_thread::get_id()) {
            readerThread_.detach(); // stop() called from a handler on the reader thread
        } else {
            readerThread_.join();
        }
    }

    failPendingRequests("client stopped");
}

void JsonRpcClient::failPendingRequests(const std::string& reason) {
    std::lock_guard<std::mutex> lock(pendingMutex_);
    for (auto& [id, pending] : pendingRequests_) {
        try {
            pending->promise.set_exception(
                std::make_exception_ptr(std::runtime_error(reason)));
        } catch (...) {
            // Promise may already be satisfied
        }
    }
    pendingRequests_.clear();
}

// ============================================================================
// Handler Registration
// ============================================================================

void JsonRpcClient::setRequestHandler(const std::string& method, RequestHandler handler) {
    std::lock_guard<std::mutex> lock(handlerMutex_);
    if (handler) {
        requestHandlers_[method] = std::move(handler);
    } else {
        requestHandlers_.erase(method);
    }
}

// ============================================================================
// Request / Notify
// ============================================================================

nlohmann::json JsonRpcClient::request(const std::string& method, const nlohmann::json& params) {
    auto requestId = generateUUID();

    auto pending = std::make_shared<PendingRequest>();
    auto future = pending->promise.get_future();

    {
        std::lock_guard<std::mutex> lock(pendingMutex_);
        // Checked under the lock so a concurrent stop/close either fails this request
        // or makes it throw here; it never waits for a response that cannot arrive.
        if (!running_.load() || closed_.load()) {
            throw std::runtime_error("JSON-RPC connection is closed");
        }
        pendingRequests_[requestId] = pending;
    }

    // Build and send request
    nlohmann::json msg = {
        {"jsonrpc", "2.0"},
        {"id", requestId},
        {"method", method},
        {"params", params}
    };

    try {
        sendMessage(msg);
    } catch (...) {
        std::lock_guard<std::mutex> lock(pendingMutex_);
        pendingRequests_.erase(requestId);
        throw;
    }

    // Wait for response
    nlohmann::json result = future.get();

    // Clean up
    {
        std::lock_guard<std::mutex> lock(pendingMutex_);
        pendingRequests_.erase(requestId);
    }

    return result;
}

void JsonRpcClient::requestFireAndForget(const std::string& method, const nlohmann::json& params) {
    if (!running_.load() || closed_.load()) return;
    nlohmann::json msg = {
        {"jsonrpc", "2.0"},
        {"id", generateUUID()},
        {"method", method},
        {"params", params}
    };
    try {
        // No pending entry: the response is dropped by handleResponse().
        sendMessage(msg);
    } catch (...) {
        // Best-effort send
    }
}

void JsonRpcClient::notify(const std::string& method, const nlohmann::json& params) {
    nlohmann::json msg = {
        {"jsonrpc", "2.0"},
        {"method", method},
        {"params", params}
    };
    sendMessage(msg);
}

// ============================================================================
// Reader Loop
// ============================================================================

/// Read exactly `len` bytes from `fd` into `buf`.
static bool readFull(int fd, char* buf, size_t len) {
    size_t totalRead = 0;
    while (totalRead < len) {
        auto n = COPILOT_READ(fd, buf + totalRead, len - totalRead);
        if (n <= 0) return false;
        totalRead += static_cast<size_t>(n);
    }
    return true;
}

/// Read a line (up to \n) from fd. Returns false on EOF/error.
static bool readLine(int fd, std::string& out) {
    out.clear();
    char ch;
    while (true) {
        auto n = COPILOT_READ(fd, &ch, 1);
        if (n <= 0) return false;
        out += ch;
        if (ch == '\n') return true;
    }
}

void JsonRpcClient::readLoop() {
    while (running_.load()) {
        // Read headers until blank line
        int contentLength = 0;
        bool eof = false;
        while (true) {
            std::string line;
            if (!readLine(readFd_, line)) {
                eof = true;
                break;
            }
            // Blank line = end of headers
            if (line == "\r\n" || line == "\n") {
                break;
            }
            // Parse Content-Length
            int length = 0;
            if (std::sscanf(line.c_str(), "Content-Length: %d", &length) == 1) {
                contentLength = length;
            }
        }
        if (eof) break;

        if (contentLength <= 0) continue;

        // Read the message body
        std::vector<char> body(contentLength);
        if (!readFull(readFd_, body.data(), contentLength)) {
            break; // EOF or error
        }

        // Parse JSON
        try {
            auto msg = nlohmann::json::parse(body.begin(), body.end());
            handleIncoming(msg);
        } catch (const nlohmann::json::exception&) {
            // Malformed JSON, skip
        }
    }

    // The CLI went away (or the client is stopping): nothing can answer the
    // pending requests any more, and new requests must fail instead of waiting.
    closed_.store(true);
    failPendingRequests("JSON-RPC connection closed");
}

// ============================================================================
// Message Dispatch
// ============================================================================

void JsonRpcClient::handleIncoming(const nlohmann::json& msg) {
    // Is it a request/notification from server? (has "method")
    if (msg.contains("method")) {
        handleRequest(msg);
        return;
    }

    // Is it a response to one of our requests? (has "id" and "result" or "error")
    if (msg.contains("id")) {
        handleResponse(msg);
        return;
    }
}

void JsonRpcClient::handleResponse(const nlohmann::json& msg) {
    std::string id;
    if (msg["id"].is_string()) {
        id = msg["id"].get<std::string>();
    } else {
        return; // Non-string IDs not supported
    }

    std::shared_ptr<PendingRequest> pending;
    {
        std::lock_guard<std::mutex> lock(pendingMutex_);
        auto it = pendingRequests_.find(id);
        if (it == pendingRequests_.end()) return;
        pending = it->second;
    }

    if (msg.contains("error") && !msg["error"].is_null()) {
        const auto& err = msg["error"];
        int code = err.contains("code") && err["code"].is_number_integer() ? err["code"].get<int>() : -1;
        std::string message = err.contains("message") && err["message"].is_string()
            ? err["message"].get<std::string>() : std::string("Unknown error");
        nlohmann::json data = err.contains("data") ? err["data"] : nlohmann::json(nullptr);
        try {
            pending->promise.set_exception(
                std::make_exception_ptr(JsonRpcException(code, std::move(message), std::move(data))));
        } catch (...) {}
    } else {
        nlohmann::json result = nullptr;
        if (msg.contains("result")) result = msg["result"];
        try {
            pending->promise.set_value(std::move(result));
        } catch (...) {}
    }
}

void JsonRpcClient::handleRequest(const nlohmann::json& msg) {
    std::string method = msg["method"].get<std::string>();
    nlohmann::json params = msg.contains("params") ? msg["params"] : nlohmann::json::object();
    bool isCall = msg.contains("id") && !msg["id"].is_null();

    RequestHandler handler;
    {
        std::lock_guard<std::mutex> lock(handlerMutex_);
        auto it = requestHandlers_.find(method);
        if (it != requestHandlers_.end()) {
            handler = it->second;
        }
    }

    if (!handler) {
        if (isCall) {
            sendErrorResponse(msg["id"], -32601, "Method not found: " + method);
        }
        return;
    }

    if (!isCall) {
        // Notification: run synchronously on reader thread
        try {
            handler(params);
        } catch (...) {}
        return;
    }

    // Request: run in detached thread to avoid blocking the reader
    nlohmann::json requestId = msg["id"];
    std::thread([this, handler = std::move(handler), params = std::move(params),
                 requestId = std::move(requestId)]() {
        try {
            auto [result, error] = handler(params);
            if (error) {
                sendErrorResponse(requestId, error->code, error->message);
            } else {
                sendResponse(requestId, result);
            }
        } catch (const std::exception& e) {
            sendErrorResponse(requestId, -32603, std::string("Handler error: ") + e.what());
        } catch (...) {
            sendErrorResponse(requestId, -32603, "Unknown handler error");
        }
    }).detach();
}

// ============================================================================
// Message Sending
// ============================================================================

void JsonRpcClient::sendMessage(const nlohmann::json& msg) {
    std::string body = msg.dump();
    std::string header = "Content-Length: " + std::to_string(body.size()) + "\r\n\r\n";

    std::lock_guard<std::mutex> lock(writeMutex_);
    // After beginStop() the owner may close the pipe; never write to it then.
    if (!running_.load()) {
        throw std::runtime_error("JSON-RPC client stopped");
    }
    auto headerWritten = COPILOT_WRITE(writeFd_, header.c_str(), header.size());
    if (headerWritten < 0) {
        throw std::runtime_error("Failed to write message header");
    }
    auto bodyWritten = COPILOT_WRITE(writeFd_, body.c_str(), body.size());
    if (bodyWritten < 0) {
        throw std::runtime_error("Failed to write message body");
    }
}

void JsonRpcClient::sendResponse(const nlohmann::json& id, const nlohmann::json& result) {
    nlohmann::json msg = {
        {"jsonrpc", "2.0"},
        {"id", id},
        {"result", result}
    };
    try {
        sendMessage(msg);
    } catch (...) {
        // Best-effort send
    }
}

void JsonRpcClient::sendErrorResponse(const nlohmann::json& id, int code, const std::string& message) {
    nlohmann::json msg = {
        {"jsonrpc", "2.0"},
        {"id", id},
        {"error", {{"code", code}, {"message", message}}}
    };
    try {
        sendMessage(msg);
    } catch (...) {
        // Best-effort send
    }
}

// ============================================================================
// UUID Generation
// ============================================================================

std::string JsonRpcClient::generateUUID() {
    static std::mutex mtx;
    static std::random_device rd;
    static std::mt19937 gen(rd());
    static std::uniform_int_distribution<uint32_t> dist(0, 0xFFFFFFFF);

    uint32_t a, b, c, d;
    {
        // Requests are sent from several threads (callers and handler threads).
        std::lock_guard<std::mutex> lock(mtx);
        a = dist(gen);
        b = dist(gen);
        c = dist(gen);
        d = dist(gen);
    }

    // Set version 4
    b = (b & 0xFFFF0FFF) | 0x00004000;
    // Set variant
    c = (c & 0x3FFFFFFF) | 0x80000000;

    char buf[37];
    std::snprintf(buf, sizeof(buf),
        "%08x-%04x-%04x-%04x-%04x%08x",
        a,
        (b >> 16) & 0xFFFF,
        b & 0xFFFF,
        (c >> 16) & 0xFFFF,
        c & 0xFFFF,
        d);
    return std::string(buf);
}

} // namespace copilot
