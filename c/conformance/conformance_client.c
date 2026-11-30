/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

/*
 * Real-CLI conformance client for the C SDK (see test/conformance/README.md and
 * conformance/README.md). It uses only the public SDK API, so it doubles as a usage example
 * for custom tools, permission decisions, tool progress and user input.
 *
 * Inputs (environment): CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR, COPILOT_CLI_PATH (used
 * by copilot_client_create() when cli_path is NULL), CONFORMANCE_TIMEOUT_SECONDS (optional).
 * Output: exactly one stdout line "CONFORMANCE_RESULT <json>".
 */

#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif

#include "copilot/copilot.h"

#include <errno.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "cJSON.h"

#define MODEL "claude-sonnet-4.5"
#define TOOL_NAME "encrypt_string"
#define TOOL_PROMPT "Use encrypt_string to encrypt this string: Hello"
#define ASK_USER_PROMPT \
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. " \
    "Wait for my response before continuing."

static const char *g_scenario;
static pthread_mutex_t g_mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t g_idle_cond = PTHREAD_COND_INITIALIZER;
static cJSON *g_result;       /* guarded by g_mutex */
static char *g_last_message;  /* guarded by g_mutex */
static bool g_idle;           /* guarded by g_mutex */

static void set_error(const char *prefix, const char *detail)
{
    pthread_mutex_lock(&g_mutex);
    cJSON *error = cJSON_GetObjectItemCaseSensitive(g_result, "error");
    if (error && cJSON_IsNull(error)) {
        size_t len = strlen(prefix) + (detail ? strlen(detail) : 0) + 1;
        char *text = malloc(len);
        if (text) {
            snprintf(text, len, "%s%s", prefix, detail ? detail : "");
            cJSON_ReplaceItemInObjectCaseSensitive(g_result, "error", cJSON_CreateString(text));
            free(text);
        }
    }
    pthread_mutex_unlock(&g_mutex);
}

static void append(const char *field, cJSON *entry)
{
    pthread_mutex_lock(&g_mutex);
    cJSON_AddItemToArray(cJSON_GetObjectItemCaseSensitive(g_result, field), entry);
    pthread_mutex_unlock(&g_mutex);
}

static copilot_error_t encrypt_string(const copilot_tool_invocation_t *invocation, void *user_data,
                                      copilot_tool_result_t *out)
{
    (void)user_data;
    cJSON *call = cJSON_CreateObject();
    cJSON_AddStringToObject(call, "name", invocation->tool_name);
    cJSON *arguments = cJSON_Parse(invocation->arguments_json);
    cJSON_AddItemToObject(call, "arguments", arguments ? arguments : cJSON_CreateObject());
    append("toolCalls", call);

    if (strcmp(g_scenario, "tool-progress") == 0) {
        /* Best-effort: never fails the call, even on runtimes without the method. */
        copilot_tool_invocation_report_progress(invocation, "encrypting");
    }
    out->text_result_for_llm = "HELLO";
    out->result_type = COPILOT_TOOL_RESULT_SUCCESS;
    return COPILOT_OK;
}

static copilot_error_t on_permission(const copilot_permission_request_t *request, const char *session_id,
                                     void *user_data, copilot_permission_result_t *out)
{
    (void)session_id;
    (void)user_data;
    cJSON *entry = cJSON_CreateObject();
    cJSON_AddStringToObject(entry, "kind", request->kind ? request->kind : "");
    append("permissionRequests", entry);
    out->kind = strcmp(g_scenario, "permission-reject") == 0 ? COPILOT_PERMISSION_REJECT
                                                              : COPILOT_PERMISSION_APPROVE_ONCE;
    return COPILOT_OK;
}

static copilot_error_t on_user_input(const copilot_user_input_request_t *request, const char *session_id,
                                     void *user_data, copilot_user_input_response_t *out)
{
    (void)session_id;
    (void)user_data;
    cJSON *entry = cJSON_CreateObject();
    cJSON_AddStringToObject(entry, "question", request->question ? request->question : "");
    append("userInputRequests", entry);
    out->answer = strdup("Option A");
    out->was_freeform = false;
    return COPILOT_OK;
}

static void on_event(const copilot_session_event_t *event, void *user_data)
{
    (void)user_data;
    if (event->agent_id && event->agent_id[0]) return; /* sub-agent events never end the main turn */

    if (strcmp(event->type, "assistant.message") == 0) {
        pthread_mutex_lock(&g_mutex);
        free(g_last_message);
        g_last_message = strdup(event->content ? event->content : "");
        pthread_mutex_unlock(&g_mutex);
    } else if (strcmp(event->type, "tool.execution_progress") == 0) {
        cJSON *raw = cJSON_Parse(event->raw_json);
        cJSON *data = raw ? cJSON_GetObjectItemCaseSensitive(raw, "data") : NULL;
        cJSON *message = data ? cJSON_GetObjectItemCaseSensitive(data, "progressMessage") : NULL;
        if (message && cJSON_IsString(message)) append("progressMessages", cJSON_CreateString(message->valuestring));
        cJSON_Delete(raw);
    } else if (strcmp(event->type, "session.error") == 0) {
        set_error("session.error: ", event->message ? event->message : "unknown error");
    } else if (strcmp(event->type, "session.idle") == 0) {
        pthread_mutex_lock(&g_mutex);
        g_idle = true;
        pthread_cond_broadcast(&g_idle_cond);
        pthread_mutex_unlock(&g_mutex);
    }
}

static void run(void)
{
    const char *work_dir = getenv("CONFORMANCE_WORK_DIR");
    const char *timeout_text = getenv("CONFORMANCE_TIMEOUT_SECONDS");
    int timeout_seconds = timeout_text ? atoi(timeout_text) : 180;
    /* Report our own timeout before the runner's per-scenario limit kills us. */
    int wait_seconds = timeout_seconds - 20 > 10 ? timeout_seconds - 20 : 10;

    /* cli_path NULL: the client spawns COPILOT_CLI_PATH over stdio, and the CLI inherits
     * this process's environment (the runner's proxy settings, fake tokens and home). */
    copilot_client_options_t options = copilot_client_options_default();
    options.cwd = work_dir;
    copilot_client_t *client = copilot_client_create(&options);
    if (!client) {
        set_error("could not create the client", NULL);
        return;
    }
    copilot_error_t err = copilot_client_start(client);
    if (err != COPILOT_OK) {
        set_error("could not start the client: ", copilot_error_string(err));
        copilot_client_free(client);
        return;
    }

    copilot_tool_t tool;
    memset(&tool, 0, sizeof(tool));
    tool.name = TOOL_NAME;
    tool.description = "Encrypts a string";
    tool.parameters_json =
        "{\"type\":\"object\",\"properties\":{\"input\":{\"type\":\"string\",\"description\":\"String to encrypt\"}},"
        "\"required\":[\"input\"]}";
    tool.handler = encrypt_string;

    copilot_session_config_t config = copilot_session_config_default();
    config.model = MODEL;
    config.working_directory = work_dir;
    config.on_permission_request = on_permission;
    if (strcmp(g_scenario, "ask-user") == 0) {
        config.on_user_input_request = on_user_input;
    } else {
        config.tools = &tool;
        config.tools_count = 1;
    }

    copilot_session_t *session = NULL;
    err = copilot_client_create_session(client, &config, &session);
    if (err != COPILOT_OK) {
        set_error("could not create the session: ", copilot_error_string(err));
    } else {
        copilot_session_on(session, on_event, NULL);
        copilot_message_options_t message;
        memset(&message, 0, sizeof(message));
        message.prompt = strcmp(g_scenario, "ask-user") == 0 ? ASK_USER_PROMPT : TOOL_PROMPT;
        err = copilot_session_send(session, &message, NULL);
        if (err != COPILOT_OK) {
            set_error("send failed: ", copilot_error_string(err));
        } else {
            struct timespec deadline;
            clock_gettime(CLOCK_REALTIME, &deadline);
            deadline.tv_sec += wait_seconds;
            pthread_mutex_lock(&g_mutex);
            int rc = 0;
            while (!g_idle && rc != ETIMEDOUT) rc = pthread_cond_timedwait(&g_idle_cond, &g_mutex, &deadline);
            bool timed_out = !g_idle;
            pthread_mutex_unlock(&g_mutex);
            if (timed_out) {
                char detail[64];
                snprintf(detail, sizeof(detail), "%ds waiting for session.idle", wait_seconds);
                set_error("timed out after ", detail);
            }
        }
        copilot_session_destroy(session);
        copilot_session_free(session);
    }

    pthread_mutex_lock(&g_mutex);
    cJSON_ReplaceItemInObjectCaseSensitive(g_result, "finalMessage",
                                           cJSON_CreateString(g_last_message ? g_last_message : ""));
    pthread_mutex_unlock(&g_mutex);

    /* Stops the CLI */
    copilot_client_stop(client);
    copilot_client_free(client);
}

int main(void)
{
    g_scenario = getenv("CONFORMANCE_SCENARIO");
    if (!g_scenario) g_scenario = "";

    g_result = cJSON_CreateObject();
    cJSON_AddStringToObject(g_result, "scenario", g_scenario);
    cJSON_AddArrayToObject(g_result, "toolCalls");
    cJSON_AddArrayToObject(g_result, "permissionRequests");
    cJSON_AddArrayToObject(g_result, "progressMessages");
    cJSON_AddArrayToObject(g_result, "userInputRequests");
    cJSON_AddStringToObject(g_result, "finalMessage", "");
    cJSON_AddNullToObject(g_result, "error");

    if (strcmp(g_scenario, "tools") != 0 && strcmp(g_scenario, "permission-reject") != 0 &&
        strcmp(g_scenario, "tool-progress") != 0 && strcmp(g_scenario, "ask-user") != 0) {
        set_error("unknown scenario; expected tools, permission-reject, tool-progress or ask-user: ", g_scenario);
    } else {
        run();
    }

    pthread_mutex_lock(&g_mutex);
    char *line = cJSON_PrintUnformatted(g_result);
    pthread_mutex_unlock(&g_mutex);
    printf("CONFORMANCE_RESULT %s\n", line ? line : "{}");
    fflush(stdout);
    free(line);
    cJSON_Delete(g_result);
    free(g_last_message);
    return 0;
}
