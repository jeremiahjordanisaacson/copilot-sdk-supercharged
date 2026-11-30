/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

/*
 * A scripted stand-in for the Copilot CLI used by the unit tests. It speaks JSON-RPC over
 * stdio (Content-Length framing) like `copilot --stdio`, records every message the SDK
 * sends, returns that log from `session.getMetadata` ({"received": [...]}), and runs the
 * steps scripted as JSON in each `session.send` prompt:
 *
 *   {"steps": [
 *     {"emit": {"type": "external_tool.requested", "data": {...}}},      session.event
 *     {"request": {"method": "hostPolicy.preCheck", "params": {...}}},  server request
 *     {"toolAnswerMode": "normal" | "successFalse" | "completedFirst"},
 *     {"progressMode": "error" | "ok"}
 *   ]}
 *
 * Sessions created with model "fake-host-policy-capable" report hostPolicyPreCheck: true
 * from session.permissions.getCapabilities.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "cJSON.h"

#ifdef _WIN32
#include <fcntl.h>
#include <io.h>
#endif

static cJSON *g_received;
static cJSON *g_session_models;
static char g_tool_answer_mode[32] = "normal";
static char g_progress_mode[32] = "error";
static int g_next_event_id = 1;
static int g_next_server_request_id = 1;
static int g_next_session_id = 1;

static const char *string_param(const cJSON *params, const char *key)
{
    const cJSON *item = params ? cJSON_GetObjectItemCaseSensitive(params, key) : NULL;
    return (item && cJSON_IsString(item)) ? item->valuestring : "";
}

static cJSON *read_message(void)
{
    for (;;) {
        long content_length = -1;
        for (;;) {
            char line[512];
            size_t pos = 0;
            int ch = 0;
            while ((ch = fgetc(stdin)) != EOF) {
                if (pos < sizeof(line) - 1) line[pos++] = (char)ch;
                if (ch == '\n') break;
            }
            if (ch == EOF) return NULL;
            line[pos] = '\0';
            if (strcmp(line, "\r\n") == 0 || strcmp(line, "\n") == 0) break;
            long length = 0;
            if (sscanf(line, "Content-Length: %ld", &length) == 1) content_length = length;
        }
        if (content_length < 0) continue;
        char *body = malloc((size_t)content_length + 1);
        if (!body) return NULL;
        if (content_length > 0 && fread(body, 1, (size_t)content_length, stdin) != (size_t)content_length) {
            free(body);
            return NULL;
        }
        body[content_length] = '\0';
        cJSON *message = cJSON_Parse(body);
        free(body);
        if (message) return message;
    }
}

/* Writes and frees a message. */
static void write_message(cJSON *message)
{
    char *body = cJSON_PrintUnformatted(message);
    cJSON_Delete(message);
    if (!body) return;
    fprintf(stdout, "Content-Length: %zu\r\n\r\n", strlen(body));
    fwrite(body, 1, strlen(body), stdout);
    fflush(stdout);
    free(body);
}

/* Sends a response with the given result (consumed). */
static void respond(const cJSON *id, cJSON *result)
{
    cJSON *message = cJSON_CreateObject();
    cJSON_AddStringToObject(message, "jsonrpc", "2.0");
    cJSON_AddItemToObject(message, "id", cJSON_Duplicate(id, 1));
    cJSON_AddItemToObject(message, "result", result);
    write_message(message);
}

static void respond_success(const cJSON *id, int success)
{
    cJSON *result = cJSON_CreateObject();
    cJSON_AddBoolToObject(result, "success", success);
    respond(id, result);
}

static void respond_error(const cJSON *id, int code, const char *text)
{
    cJSON *message = cJSON_CreateObject();
    cJSON_AddStringToObject(message, "jsonrpc", "2.0");
    cJSON_AddItemToObject(message, "id", cJSON_Duplicate(id, 1));
    cJSON *error = cJSON_AddObjectToObject(message, "error");
    cJSON_AddNumberToObject(error, "code", code);
    cJSON_AddStringToObject(error, "message", text);
    write_message(message);
}

/* Sends a session.event notification; event is duplicated and completed with defaults. */
static void emit_event(const char *session_id, const cJSON *event)
{
    cJSON *copy = cJSON_Duplicate(event, 1);
    if (!cJSON_GetObjectItemCaseSensitive(copy, "id")) {
        char id[32];
        snprintf(id, sizeof(id), "evt-%d", g_next_event_id++);
        cJSON_AddStringToObject(copy, "id", id);
    }
    if (!cJSON_GetObjectItemCaseSensitive(copy, "timestamp")) {
        cJSON_AddStringToObject(copy, "timestamp", "2026-11-25T00:00:00.000Z");
    }
    if (!cJSON_GetObjectItemCaseSensitive(copy, "parentId")) cJSON_AddNullToObject(copy, "parentId");
    if (!cJSON_GetObjectItemCaseSensitive(copy, "data")) cJSON_AddObjectToObject(copy, "data");

    cJSON *message = cJSON_CreateObject();
    cJSON_AddStringToObject(message, "jsonrpc", "2.0");
    cJSON_AddStringToObject(message, "method", "session.event");
    cJSON *params = cJSON_AddObjectToObject(message, "params");
    cJSON_AddStringToObject(params, "sessionId", session_id);
    cJSON_AddItemToObject(params, "event", copy);
    write_message(message);
}

static void run_script(const char *session_id, const cJSON *script)
{
    const cJSON *steps = cJSON_GetObjectItemCaseSensitive(script, "steps");
    const cJSON *step = NULL;
    cJSON_ArrayForEach(step, steps) {
        const cJSON *emit = cJSON_GetObjectItemCaseSensitive(step, "emit");
        const cJSON *request = cJSON_GetObjectItemCaseSensitive(step, "request");
        const cJSON *tool_mode = cJSON_GetObjectItemCaseSensitive(step, "toolAnswerMode");
        const cJSON *progress_mode = cJSON_GetObjectItemCaseSensitive(step, "progressMode");
        if (emit) {
            emit_event(session_id, emit);
        } else if (request) {
            char id[32];
            snprintf(id, sizeof(id), "srv-%d", g_next_server_request_id++);
            cJSON *message = cJSON_CreateObject();
            cJSON_AddStringToObject(message, "jsonrpc", "2.0");
            cJSON_AddStringToObject(message, "id", id);
            cJSON_AddStringToObject(message, "method", string_param(request, "method"));
            const cJSON *params = cJSON_GetObjectItemCaseSensitive(request, "params");
            cJSON_AddItemToObject(message, "params", params ? cJSON_Duplicate(params, 1) : cJSON_CreateObject());
            write_message(message);
        } else if (tool_mode && cJSON_IsString(tool_mode)) {
            snprintf(g_tool_answer_mode, sizeof(g_tool_answer_mode), "%s", tool_mode->valuestring);
        } else if (progress_mode && cJSON_IsString(progress_mode)) {
            snprintf(g_progress_mode, sizeof(g_progress_mode), "%s", progress_mode->valuestring);
        }
    }
}

static void handle_request(const char *method, const cJSON *id, const cJSON *params)
{
    if (strcmp(method, "ping") == 0) {
        cJSON *result = cJSON_CreateObject();
        cJSON_AddStringToObject(result, "message", "pong");
        cJSON_AddStringToObject(result, "timestamp", "2026-11-25T00:00:00.000Z");
        cJSON_AddNumberToObject(result, "protocolVersion", 4);
        respond(id, result);
    } else if (strcmp(method, "connect") == 0) {
        cJSON *result = cJSON_CreateObject();
        cJSON_AddTrueToObject(result, "ok");
        cJSON_AddNumberToObject(result, "protocolVersion", 4);
        respond(id, result);
    } else if (strcmp(method, "session.create") == 0 || strcmp(method, "session.resume") == 0) {
        char generated[48];
        const char *session_id = string_param(params, "sessionId");
        if (!session_id[0]) {
            snprintf(generated, sizeof(generated), "fake-session-%d", g_next_session_id++);
            session_id = generated;
        }
        cJSON_DeleteItemFromObjectCaseSensitive(g_session_models, session_id);
        cJSON_AddStringToObject(g_session_models, session_id, string_param(params, "model"));
        cJSON *result = cJSON_CreateObject();
        cJSON_AddStringToObject(result, "sessionId", session_id);
        cJSON_AddStringToObject(result, "workspacePath", "");
        respond(id, result);
    } else if (strcmp(method, "session.send") == 0) {
        cJSON *result = cJSON_CreateObject();
        cJSON_AddStringToObject(result, "messageId", "message-1");
        respond(id, result);
        cJSON *script = cJSON_Parse(string_param(params, "prompt"));
        if (script) {
            run_script(string_param(params, "sessionId"), script);
            cJSON_Delete(script);
        }
    } else if (strcmp(method, "session.getMetadata") == 0) {
        cJSON *result = cJSON_CreateObject();
        cJSON_AddItemToObject(result, "received", cJSON_Duplicate(g_received, 1));
        respond(id, result);
    } else if (strcmp(method, "session.tools.handlePendingToolCall") == 0) {
        if (strcmp(g_tool_answer_mode, "completedFirst") == 0) {
            /* The runtime may publish external_tool.completed before answering the RPC. */
            cJSON *event = cJSON_CreateObject();
            cJSON_AddStringToObject(event, "type", "external_tool.completed");
            cJSON *data = cJSON_AddObjectToObject(event, "data");
            cJSON_AddStringToObject(data, "requestId", string_param(params, "requestId"));
            emit_event(string_param(params, "sessionId"), event);
            cJSON_Delete(event);
        }
        respond_success(id, strcmp(g_tool_answer_mode, "successFalse") != 0);
    } else if (strcmp(method, "session.tools.reportProgress") == 0) {
        if (strcmp(g_progress_mode, "ok") == 0) {
            respond(id, cJSON_CreateObject());
        } else {
            respond_error(id, -32601, "Unhandled method session.tools.reportProgress");
        }
    } else if (strcmp(method, "session.permissions.getCapabilities") == 0) {
        cJSON *result = cJSON_CreateObject();
        cJSON_AddFalseToObject(result, "assistedApproval");
        cJSON_AddFalseToObject(result, "bypassPermissions");
        const char *model = string_param(g_session_models, string_param(params, "sessionId"));
        if (strcmp(model, "fake-host-policy-capable") == 0) cJSON_AddTrueToObject(result, "hostPolicyPreCheck");
        respond(id, result);
    } else if (strcmp(method, "commands.list") == 0) {
        cJSON *result = cJSON_CreateObject();
        cJSON *commands = cJSON_AddArrayToObject(result, "commands");
        cJSON *help = cJSON_CreateObject();
        cJSON_AddStringToObject(help, "name", "help");
        cJSON_AddStringToObject(help, "description", "Show help");
        cJSON_AddStringToObject(help, "kind", "runtime");
        cJSON_AddTrueToObject(help, "allowDuringAgentExecution");
        cJSON_AddItemToArray(commands, help);
        respond(id, result);
    } else if (strcmp(method, "contextBoard.getConsolidationPrompt") == 0) {
        cJSON *result = cJSON_CreateObject();
        cJSON_AddStringToObject(result, "prompt", "Consolidate the board.");
        respond(id, result);
    } else if (strcmp(method, "session.permissions.handlePendingPermissionRequest") == 0 ||
               strcmp(method, "session.ui.handlePendingElicitation") == 0 ||
               strcmp(method, "session.commands.handlePendingCommand") == 0 ||
               strcmp(method, "session.mcp.oauth.handlePendingRequest") == 0 ||
               strcmp(method, "session.permissions.configure") == 0 ||
               strcmp(method, "session.delete") == 0) {
        respond_success(id, 1);
    } else if (strcmp(method, "session.eventLog.registerInterest") == 0 ||
               strcmp(method, "session.detach") == 0 || strcmp(method, "session.destroy") == 0 ||
               strcmp(method, "session.abort") == 0) {
        respond(id, cJSON_CreateObject());
    } else {
        char text[256];
        snprintf(text, sizeof(text), "Unhandled method %s", method);
        respond_error(id, -32601, text);
    }
}

int main(void)
{
#ifdef _WIN32
    _setmode(_fileno(stdin), _O_BINARY);
    _setmode(_fileno(stdout), _O_BINARY);
#endif
    g_received = cJSON_CreateArray();
    g_session_models = cJSON_CreateObject();

    cJSON *message;
    while ((message = read_message()) != NULL) {
        cJSON_AddItemToArray(g_received, cJSON_Duplicate(message, 1));
        /* Responses to our own requests and client notifications are only recorded. */
        const cJSON *method = cJSON_GetObjectItemCaseSensitive(message, "method");
        const cJSON *id = cJSON_GetObjectItemCaseSensitive(message, "id");
        if (method && cJSON_IsString(method) && id) {
            const cJSON *params = cJSON_GetObjectItemCaseSensitive(message, "params");
            handle_request(method->valuestring, id, params);
        }
        cJSON_Delete(message);
    }
    cJSON_Delete(g_received);
    cJSON_Delete(g_session_models);
    return 0;
}
