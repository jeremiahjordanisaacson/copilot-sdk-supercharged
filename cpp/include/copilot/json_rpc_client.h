/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#pragma once

#include <atomic>
#include <condition_variable>
#include <exception>
#include <functional>
#include <future>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <stdexcept>
#include <string>
#include <thread>
#include <utility>

#include <nlohmann/json.hpp>

#include "copilot/types.h"

namespace copilot {

/// JSON-RPC 2.0 error
struct JsonRpcError {
    int code = 0;
    std::string message;
    nlohmann::json data;
};

/// Thrown by JsonRpcClient::request() when the server answers with a JSON-RPC error.
/// what() keeps the "JSON-RPC Error <code>: <message>" format; code(), rpcMessage()
/// and data() expose the error object (SDK protocol 4 reports lifecycle failures,
/// such as session.abort or session.create, this way).
class JsonRpcException : public std::runtime_error {
public:
    JsonRpcException(int code, std::string message, nlohmann::json data)
        : std::runtime_error("JSON-RPC Error " + std::to_string(code) + ": " + message),
          code_(code), message_(std::move(message)), data_(std::move(data)) {}

    int code() const noexcept { return code_; }
    const std::string& rpcMessage() const noexcept { return message_; }
    const nlohmann::json& data() const noexcept { return data_; }

    /// Structured Policy Helper failure from `error.data.policyHelperFailure`, if any
    /// (reported when session.create or session.resume fails).
    std::optional<PolicyHelperFailure> policyHelperFailure() const {
        return PolicyHelperFailure::from(data_);
    }

private:
    int code_;
    std::string message_;
    nlohmann::json data_;
};

/// JSON-RPC "method not found" error code.
inline constexpr int kJsonRpcMethodNotFound = -32601;

/// Returns true when an exception thrown by JsonRpcClient::request() reports a
/// JSON-RPC "method not found" error (-32601) or an "Unhandled method" message,
/// i.e. the connected CLI does not implement the requested method.
inline bool isMethodNotFoundError(const std::exception& e) {
    const std::string message = e.what();
    return message.find("JSON-RPC Error " + std::to_string(kJsonRpcMethodNotFound)) != std::string::npos ||
           message.find("Unhandled method") != std::string::npos;
}

/// Handler for incoming server requests.
/// Returns (result_json, error_or_null). If error is non-null, it is sent as an error response.
using RequestHandler = std::function<std::pair<nlohmann::json, std::optional<JsonRpcError>>(
    const nlohmann::json& params)>;

/// Minimal JSON-RPC 2.0 client for Content-Length framed stdio/pipe transport.
///
/// The client reads messages from an input stream (stdout of the subprocess) and
/// writes messages to an output stream (stdin of the subprocess). Messages are
/// framed with Content-Length headers per the LSP base protocol.
///
/// Incoming messages are dispatched:
/// - Responses (messages with "id" and "result"/"error") are matched to pending requests.
/// - Requests/Notifications (messages with "method") are dispatched to registered handlers.
///   Notifications (no "id") run synchronously on the reader thread.
///   Requests (with "id") run in a detached thread and responses are sent back.
class JsonRpcClient {
public:
    /// Construct a client operating on the given file descriptors.
    /// @param readFd  File descriptor to read from (server stdout).
    /// @param writeFd File descriptor to write to (server stdin).
    JsonRpcClient(int readFd, int writeFd);

    ~JsonRpcClient();

    /// Start the background reader thread.
    void start();

    /// Stops sending: marks the client stopped, waits for in-flight writes and fails
    /// pending requests. The reader thread keeps running until stop() joins it, so the
    /// owner can end the transport (for example terminate the CLI) in between.
    void beginStop();

    /// Stop the client and join the reader thread.
    void stop();

    /// Register a handler for incoming requests/notifications with the given method name.
    void setRequestHandler(const std::string& method, RequestHandler handler);

    /// Send a JSON-RPC request and wait for the response.
    /// @return The result field of the response, or throws std::runtime_error on error.
    /// Throws immediately once the client is stopped or the connection has closed.
    nlohmann::json request(const std::string& method, const nlohmann::json& params);

    /// Send a JSON-RPC request without waiting for its response. The response, or any
    /// error, is ignored; transport failures are swallowed. Used for best-effort calls.
    void requestFireAndForget(const std::string& method, const nlohmann::json& params);

    /// Send a JSON-RPC notification (no response expected).
    void notify(const std::string& method, const nlohmann::json& params);

private:
    struct PendingRequest {
        std::promise<nlohmann::json> promise;
    };

    void readLoop();
    void handleIncoming(const nlohmann::json& msg);
    void handleResponse(const nlohmann::json& msg);
    void handleRequest(const nlohmann::json& msg);
    void sendMessage(const nlohmann::json& msg);
    void sendResponse(const nlohmann::json& id, const nlohmann::json& result);
    void sendErrorResponse(const nlohmann::json& id, int code, const std::string& message);
    void failPendingRequests(const std::string& reason);

    static std::string generateUUID();

    int readFd_;
    int writeFd_;
    std::atomic<bool> running_{false};
    // Set when the reader reaches EOF or a read error (the CLI went away).
    std::atomic<bool> closed_{false};
    std::thread readerThread_;

    std::mutex writeMutex_;

    std::mutex pendingMutex_;
    std::map<std::string, std::shared_ptr<PendingRequest>> pendingRequests_;

    std::mutex handlerMutex_;
    std::map<std::string, RequestHandler> requestHandlers_;
};

} // namespace copilot
