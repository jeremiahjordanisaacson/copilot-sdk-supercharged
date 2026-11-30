/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

/*
 * Unit tests for the SDK protocol 4 event dispatch and the v3.2 features. Each test drives
 * the public API against tests/fake_cli.c, a scripted stand-in for the Copilot CLI that
 * records every JSON-RPC message the SDK sends.
 *
 * Usage: copilot_unit_tests <path-to-copilot_fake_cli>
 */

#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif

#include "copilot/copilot.h"

#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "cJSON.h"

static const char *g_fake_cli_path;
static const char *g_current_test;
static int g_failures;

static void fail_at(int line, const char *what)
{
    g_failures++;
    fprintf(stderr, "  FAILED [%s] line %d: %s\n", g_current_test, line, what);
}

#define CHECK(cond)                                         \
    do {                                                    \
        if (!(cond)) fail_at(__LINE__, "CHECK(" #cond ")"); \
    } while (0)

/* Compares a JSON value with JSON text written with single quotes. */
#define CHECK_JSON(actual, expected) check_json(__LINE__, #actual, (actual), (expected))

static void sleep_ms(int ms)
{
    struct timespec ts;
    ts.tv_sec = ms / 1000;
    ts.tv_nsec = (long)(ms % 1000) * 1000000L;
    nanosleep(&ts, NULL);
}

/* Copies text with every single quote turned into a double quote (readable JSON literals). */
static char *q(const char *text)
{
    char *copy = strdup(text);
    for (char *p = copy; p && *p; p++) {
        if (*p == '\'') *p = '"';
    }
    return copy;
}

static cJSON *parse_q(const char *text)
{
    char *json = q(text);
    cJSON *value = cJSON_Parse(json);
    free(json);
    return value;
}

static void check_json(int line, const char *expr, const cJSON *actual, const char *expected_text)
{
    cJSON *expected = parse_q(expected_text);
    if (!expected) {
        fail_at(line, "invalid expected JSON");
        return;
    }
    if (!actual || !cJSON_Compare(actual, expected, 1)) {
        char *a = actual ? cJSON_PrintUnformatted(actual) : NULL;
        char *e = cJSON_PrintUnformatted(expected);
        char message[2048];
        snprintf(message, sizeof(message), "%s == %s, got %s", expr, e ? e : "?", a ? a : "(missing)");
        fail_at(line, message);
        free(a);
        free(e);
    }
    cJSON_Delete(expected);
}

/* ----------------------------------------------------------------------------
 * Fake CLI helpers
 * ---------------------------------------------------------------------------- */

static copilot_client_t *start_client(void)
{
    copilot_client_options_t options = copilot_client_options_default();
    options.cli_path = g_fake_cli_path;
    copilot_client_t *client = copilot_client_create(&options);
    if (!client || copilot_client_start(client) != COPILOT_OK) {
        fail_at(__LINE__, "could not start the client against the fake CLI");
        copilot_client_free(client);
        return NULL;
    }
    return client;
}

static void stop_client(copilot_client_t *client)
{
    if (!client) return;
    copilot_client_stop(client);
    copilot_client_free(client);
}

static copilot_session_t *create_session(copilot_client_t *client, const copilot_session_config_t *config)
{
    copilot_session_t *session = NULL;
    if (copilot_client_create_session(client, config, &session) != COPILOT_OK) {
        fail_at(__LINE__, "create_session failed");
        return NULL;
    }
    return session;
}

/* Everything the SDK sent to the fake CLI so far (caller deletes). */
static cJSON *received_log(copilot_client_t *client)
{
    char *json = NULL;
    if (copilot_client_get_session_metadata(client, "log", &json) != COPILOT_OK || !json) {
        free(json);
        return cJSON_CreateArray();
    }
    cJSON *root = cJSON_Parse(json);
    free(json);
    cJSON *log = cJSON_DetachItemFromObjectCaseSensitive(root, "received");
    cJSON_Delete(root);
    return log ? log : cJSON_CreateArray();
}

static const char *str_item(const cJSON *obj, const char *key)
{
    const cJSON *item = obj ? cJSON_GetObjectItemCaseSensitive(obj, key) : NULL;
    return (item && cJSON_IsString(item)) ? item->valuestring : "";
}

/* Messages the SDK sent with `method` (and params.requestId == request_id when set);
 * returns how many, and the last one in *last. */
static int count_requests(const cJSON *log, const char *method, const char *request_id, const cJSON **last)
{
    int count = 0;
    const cJSON *message = NULL;
    if (last) *last = NULL;
    cJSON_ArrayForEach(message, log) {
        if (strcmp(str_item(message, "method"), method) != 0) continue;
        const cJSON *params = cJSON_GetObjectItemCaseSensitive(message, "params");
        if (request_id && strcmp(str_item(params, "requestId"), request_id) != 0) continue;
        count++;
        if (last) *last = message;
    }
    return count;
}

/* The SDK's response to the fake CLI's server request (id "srv-N"), or NULL. */
static const cJSON *response_to(const cJSON *log, const char *server_request_id)
{
    const cJSON *message = NULL;
    cJSON_ArrayForEach(message, log) {
        if (!cJSON_GetObjectItemCaseSensitive(message, "method") &&
            strcmp(str_item(message, "id"), server_request_id) == 0) {
            return message;
        }
    }
    return NULL;
}

/* One expected message: an answer (method + requestId) or, with method NULL, the
 * response to server request `id`. */
typedef struct {
    const char *method;
    const char *id;
} expect_t;

static int all_present(const cJSON *log, const expect_t *expects, size_t count)
{
    for (size_t i = 0; i < count; i++) {
        if (expects[i].method ? count_requests(log, expects[i].method, expects[i].id, NULL) == 0
                              : response_to(log, expects[i].id) == NULL) {
            return 0;
        }
    }
    return 1;
}

static cJSON *wait_for(copilot_client_t *client, const expect_t *expects, size_t count)
{
    for (int waited = 0; waited < 10000; waited += 20) {
        cJSON *log = received_log(client);
        if (all_present(log, expects, count)) return log;
        cJSON_Delete(log);
        sleep_ms(20);
    }
    fail_at(__LINE__, "timed out waiting for the expected messages");
    return received_log(client);
}

/* Gives a wrongly dispatched handler time to answer before checking for silence. */
static cJSON *settle(copilot_client_t *client)
{
    sleep_ms(300);
    return received_log(client);
}

static cJSON *emit_step(const char *type, const char *data_q)
{
    cJSON *step = cJSON_CreateObject();
    cJSON *emit = cJSON_AddObjectToObject(step, "emit");
    cJSON_AddStringToObject(emit, "type", type);
    cJSON_AddItemToObject(emit, "data", parse_q(data_q));
    return step;
}

static cJSON *raw_step(const char *step_q)
{
    return parse_q(step_q);
}

/* Sends the steps (consumed) as a scripted prompt. */
static void run_script(copilot_session_t *session, cJSON *steps)
{
    cJSON *script = cJSON_CreateObject();
    cJSON_AddItemToObject(script, "steps", steps);
    char *prompt = cJSON_PrintUnformatted(script);
    cJSON_Delete(script);
    copilot_message_options_t options;
    memset(&options, 0, sizeof(options));
    options.prompt = prompt;
    if (copilot_session_send(session, &options, NULL) != COPILOT_OK) fail_at(__LINE__, "send failed");
    free(prompt);
}

/* The steps (NULL-terminated) as a JSON array. */
static cJSON *steps(cJSON *first, ...)
{
    cJSON *array = cJSON_CreateArray();
    va_list args;
    va_start(args, first);
    for (cJSON *step = first; step; step = va_arg(args, cJSON *)) {
        cJSON_AddItemToArray(array, step);
    }
    va_end(args);
    return array;
}

static const cJSON *params_of(const cJSON *message)
{
    return message ? cJSON_GetObjectItemCaseSensitive(message, "params") : NULL;
}

static const cJSON *path(const cJSON *obj, const char *a, const char *b)
{
    const cJSON *first = obj ? cJSON_GetObjectItemCaseSensitive(obj, a) : NULL;
    return (first && b) ? cJSON_GetObjectItemCaseSensitive(first, b) : first;
}

/* ----------------------------------------------------------------------------
 * Handlers
 * ---------------------------------------------------------------------------- */

static copilot_error_t approve_all(const copilot_permission_request_t *request, const char *session_id,
                                   void *user_data, copilot_permission_result_t *out)
{
    (void)request;
    (void)session_id;
    (void)user_data;
    out->kind = COPILOT_PERMISSION_APPROVE_ONCE;
    return COPILOT_OK;
}

static char g_echo_text[512];

static copilot_error_t echo_tool(const copilot_tool_invocation_t *invocation, void *user_data,
                                 copilot_tool_result_t *out)
{
    (void)user_data;
    cJSON *args = cJSON_Parse(invocation->arguments_json);
    snprintf(g_echo_text, sizeof(g_echo_text), "echo:%s:%s:%s:%s", str_item(args, "text"),
             invocation->request_id ? invocation->request_id : "", invocation->tool_call_id,
             invocation->session_id);
    cJSON_Delete(args);
    out->text_result_for_llm = g_echo_text;
    out->result_type = COPILOT_TOOL_RESULT_SUCCESS;
    return COPILOT_OK;
}

static copilot_error_t reentrant_tool(const copilot_tool_invocation_t *invocation, void *user_data,
                                      copilot_tool_result_t *out)
{
    (void)user_data;
    /* Calls back into the SDK: this fails if handlers run on the reader thread. */
    char *metadata = NULL;
    copilot_error_t err = copilot_session_get_metadata(invocation->session, &metadata);
    out->text_result_for_llm = (err == COPILOT_OK && metadata) ? "reentrant-ok" : "reentrant-bad";
    free(metadata);
    return COPILOT_OK;
}

static copilot_error_t failing_tool(const copilot_tool_invocation_t *invocation, void *user_data,
                                    copilot_tool_result_t *out)
{
    (void)invocation;
    (void)user_data;
    out->error = "boom";
    return COPILOT_ERROR_HANDLER_FAILED;
}

static pthread_mutex_t g_slow_mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t g_slow_cond = PTHREAD_COND_INITIALIZER;
static int g_slow_release;
static int g_slow_started;
static int g_slow_dup_calls;
static int g_slow_cancelled_calls;

static copilot_error_t slow_tool(const copilot_tool_invocation_t *invocation, void *user_data,
                                 copilot_tool_result_t *out)
{
    (void)user_data;
    pthread_mutex_lock(&g_slow_mutex);
    g_slow_started++;
    if (strcmp(invocation->request_id, "req-dup") == 0) g_slow_dup_calls++;
    if (strcmp(invocation->request_id, "req-cancelled") == 0) g_slow_cancelled_calls++;
    pthread_cond_broadcast(&g_slow_cond);
    for (int i = 0; i < 1000 && !g_slow_release; i++) {
        pthread_mutex_unlock(&g_slow_mutex);
        sleep_ms(10);
        pthread_mutex_lock(&g_slow_mutex);
    }
    pthread_mutex_unlock(&g_slow_mutex);
    out->text_result_for_llm = "late";
    return COPILOT_OK;
}

static copilot_error_t progress_tool(const copilot_tool_invocation_t *invocation, void *user_data,
                                     copilot_tool_result_t *out)
{
    (void)user_data;
    copilot_tool_invocation_report_progress(invocation, "working");
    out->text_result_for_llm = "done";
    return COPILOT_OK;
}

static int g_permission_calls;
static int g_permission_requests_complete;

static copilot_error_t permission_by_tool_name(const copilot_permission_request_t *request,
                                               const char *session_id, void *user_data,
                                               copilot_permission_result_t *out)
{
    (void)session_id;
    (void)user_data;
    g_permission_calls++;
    if (request->request_id && request->prompt_request_json && strcmp(request->kind, "custom-tool") == 0) {
        g_permission_requests_complete++;
    }
    cJSON *raw = cJSON_Parse(request->raw_json);
    char mode[64];
    snprintf(mode, sizeof(mode), "%s", str_item(raw, "toolName"));
    cJSON_Delete(raw);
    if (strcmp(mode, "approve") == 0) out->kind = COPILOT_PERMISSION_APPROVED;
    else if (strcmp(mode, "deny") == 0) out->kind = COPILOT_PERMISSION_DENIED_BY_USER;
    else if (strcmp(mode, "deny-rules") == 0) out->kind = COPILOT_PERMISSION_DENIED_BY_RULES;
    else if (strcmp(mode, "deny-no-rule") == 0) out->kind = COPILOT_PERMISSION_DENIED_NO_RULE;
    else if (strcmp(mode, "feedback") == 0) {
        out->kind = COPILOT_PERMISSION_REJECT;
        out->feedback = "not allowed";
    } else if (strcmp(mode, "session") == 0) out->kind = COPILOT_PERMISSION_APPROVE_FOR_SESSION;
    else if (strcmp(mode, "no-result") == 0) out->kind = COPILOT_PERMISSION_NO_RESULT;
    else return COPILOT_ERROR_HANDLER_FAILED;
    return COPILOT_OK;
}

static copilot_elicitation_result_t elicitation_handler(const copilot_elicitation_context_t *context,
                                                        void *user_data)
{
    (void)user_data;
    copilot_elicitation_result_t result;
    memset(&result, 0, sizeof(result));
    if (strcmp(context->message, "boom") == 0) return result; /* no action: cancel */
    result.action = "accept";
    result.content_json = "{\"name\":\"Mona\"}";
    result.meta_json = "{\"echo\":true}";
    return result;
}

static int g_deploy_calls;
static char g_deploy_args[64];

static void deploy_command(const copilot_command_context_t *context, void *user_data)
{
    (void)user_data;
    g_deploy_calls++;
    snprintf(g_deploy_args, sizeof(g_deploy_args), "%s", context->args);
}

static int g_host_policy_calls;
static char g_host_policy_agent_mode[32];

static copilot_error_t host_policy(const copilot_host_policy_pre_check_request_t *request, void *user_data,
                                   copilot_host_policy_pre_check_result_t *out)
{
    (void)user_data;
    g_host_policy_calls++;
    snprintf(g_host_policy_agent_mode, sizeof(g_host_policy_agent_mode), "%s",
             request->agent_mode ? request->agent_mode : "");
    out->decision = COPILOT_HOST_POLICY_APPROVE;
    out->policy_revision = request->policy_revision;
    return COPILOT_OK;
}

static char *mcp_token(const copilot_provider_token_args_t *args, void *user_data)
{
    (void)user_data;
    char *token = malloc(128);
    snprintf(token, 128, "token-for-%s", args->session_id);
    return token;
}

static char g_occurred_at[64];
static char g_agent_id[64];
static int g_custom_events;

static void on_custom_event(const copilot_session_event_t *event, void *user_data)
{
    (void)user_data;
    snprintf(g_occurred_at, sizeof(g_occurred_at), "%s", event->occurred_at ? event->occurred_at : "");
    snprintf(g_agent_id, sizeof(g_agent_id), "%s", event->agent_id ? event->agent_id : "");
    g_custom_events++;
}

/* ----------------------------------------------------------------------------
 * Tests
 * ---------------------------------------------------------------------------- */

static void test_tool_event_is_answered_with_result(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_tool_t tools[3];
    memset(tools, 0, sizeof(tools));
    tools[0].name = "echo";
    tools[0].description = "Echoes its input";
    tools[0].parameters_json = "{\"type\":\"object\"}";
    tools[0].handler = echo_tool;
    tools[1].name = "reentrant";
    tools[1].handler = reentrant_tool;
    tools[2].name = "declared_only";
    copilot_session_config_t config = copilot_session_config_default();
    config.tools = tools;
    config.tools_count = 3;
    config.on_permission_request = approve_all;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }

    run_script(session, steps(emit_step("external_tool.requested",
                                        "{'requestId':'req-1','toolCallId':'call-1','toolName':'echo','arguments':{'text':'hi'}}"),
                              emit_step("external_tool.requested",
                                        "{'requestId':'req-2','toolCallId':'call-2','toolName':'reentrant','arguments':{}}"),
                              NULL));
    const expect_t expects[] = {{"session.tools.handlePendingToolCall", "req-1"},
                                {"session.tools.handlePendingToolCall", "req-2"}};
    cJSON *log = wait_for(client, expects, 2);

    const cJSON *answer = NULL;
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-1", &answer) == 1);
    char expected[256];
    snprintf(expected, sizeof(expected), "{'textResultForLlm':'echo:hi:req-1:call-1:%s','resultType':'success'}",
             copilot_session_get_id(session));
    CHECK_JSON(path(params_of(answer), "result", NULL), expected);
    CHECK(strcmp(str_item(params_of(answer), "sessionId"), copilot_session_get_id(session)) == 0);
    CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(answer), "error"));
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-2", &answer) == 1);
    CHECK_JSON(path(params_of(answer), "result", "textResultForLlm"), "'reentrant-ok'");

    const cJSON *create = NULL;
    CHECK(count_requests(log, "session.create", NULL, &create) == 1);
    const cJSON *definitions = path(params_of(create), "tools", "definitions");
    CHECK_JSON(path(cJSON_GetArrayItem(definitions, 0), "hasHandler", NULL), "true");
    CHECK_JSON(path(cJSON_GetArrayItem(definitions, 2), "hasHandler", NULL), "false");
    CHECK_JSON(path(params_of(create), "permissions", "request"), "true");
    CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(create), "extensionSources"));
    CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(create), "extensionPaths"));
    cJSON_Delete(log);

    copilot_session_destroy(session);
    copilot_session_free(session);
    stop_client(client);
}

static void test_tool_errors_and_ignored_requests(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_tool_t tools[2];
    memset(tools, 0, sizeof(tools));
    tools[0].name = "echo";
    tools[0].handler = echo_tool;
    tools[1].name = "fail";
    tools[1].handler = failing_tool;
    copilot_session_config_t config = copilot_session_config_default();
    config.tools = tools;
    config.tools_count = 2;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }

    run_script(session, steps(emit_step("external_tool.requested",
                                        "{'requestId':'req-unknown','toolCallId':'c','toolName':'unknown_tool','arguments':{}}"),
                              emit_step("external_tool.requested",
                                        "{'requestId':'req-not-owned','toolCallId':'c','toolName':'echo','arguments':{},'hasHandler':false}"),
                              emit_step("external_tool.requested",
                                        "{'requestId':'req-fail','toolCallId':'c','toolName':'fail','arguments':{}}"),
                              /* Protocol 4 CLIs never send the legacy request; it must not be handled. */
                              raw_step("{'request':{'method':'tool.call','params':{'toolName':'echo'}}}"),
                              NULL));
    const expect_t expects[] = {{"session.tools.handlePendingToolCall", "req-fail"}, {NULL, "srv-1"}};
    cJSON_Delete(wait_for(client, expects, 2));
    cJSON *log = settle(client);

    const cJSON *answer = NULL;
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-fail", &answer) == 1);
    CHECK_JSON(path(params_of(answer), "error", NULL), "'boom'");
    CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(answer), "result"));
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-unknown", NULL) == 0);
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-not-owned", NULL) == 0);
    CHECK_JSON(path(response_to(log, "srv-1"), "error", "code"), "-32601");
    cJSON_Delete(log);

    copilot_session_destroy(session);
    copilot_session_free(session);
    stop_client(client);
}

static void test_tool_answer_races(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_tool_t tools[2];
    memset(tools, 0, sizeof(tools));
    tools[0].name = "echo";
    tools[0].handler = echo_tool;
    tools[1].name = "slow";
    tools[1].handler = slow_tool;
    copilot_session_config_t config = copilot_session_config_default();
    config.tools = tools;
    config.tools_count = 2;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }

    /* external_tool.completed arrives before the response to the SDK's own answer. */
    run_script(session, steps(raw_step("{'toolAnswerMode':'completedFirst'}"),
                              emit_step("external_tool.requested",
                                        "{'requestId':'req-completed-first','toolCallId':'c','toolName':'echo','arguments':{}}"),
                              NULL));
    const expect_t first[] = {{"session.tools.handlePendingToolCall", "req-completed-first"}};
    cJSON_Delete(wait_for(client, first, 1));

    /* {"success": false}: another connection answered first. Not an error, no retry. */
    run_script(session, steps(raw_step("{'toolAnswerMode':'successFalse'}"),
                              emit_step("external_tool.requested",
                                        "{'requestId':'req-success-false','toolCallId':'c','toolName':'echo','arguments':{}}"),
                              NULL));
    const expect_t second[] = {{"session.tools.handlePendingToolCall", "req-success-false"}};
    cJSON_Delete(wait_for(client, second, 1));

    /* A duplicate in flight is ignored; a request completed elsewhere while its handler
     * runs is not answered. */
    pthread_mutex_lock(&g_slow_mutex);
    g_slow_release = 0;
    g_slow_started = 0;
    pthread_mutex_unlock(&g_slow_mutex);
    run_script(session, steps(raw_step("{'toolAnswerMode':'normal'}"),
                              emit_step("external_tool.requested",
                                        "{'requestId':'req-dup','toolCallId':'c','toolName':'slow','arguments':{}}"),
                              emit_step("external_tool.requested",
                                        "{'requestId':'req-dup','toolCallId':'c','toolName':'slow','arguments':{}}"),
                              emit_step("external_tool.requested",
                                        "{'requestId':'req-cancelled','toolCallId':'c','toolName':'slow','arguments':{}}"),
                              NULL));
    pthread_mutex_lock(&g_slow_mutex);
    for (int i = 0; i < 1000 && g_slow_started < 2; i++) {
        pthread_mutex_unlock(&g_slow_mutex);
        sleep_ms(10);
        pthread_mutex_lock(&g_slow_mutex);
    }
    pthread_mutex_unlock(&g_slow_mutex);
    run_script(session, steps(emit_step("external_tool.completed", "{'requestId':'req-cancelled'}"), NULL));
    cJSON_Delete(received_log(client)); /* the completed event is dispatched before this returns */
    pthread_mutex_lock(&g_slow_mutex);
    g_slow_release = 1;
    pthread_mutex_unlock(&g_slow_mutex);
    const expect_t third[] = {{"session.tools.handlePendingToolCall", "req-dup"}};
    cJSON_Delete(wait_for(client, third, 1));
    cJSON *log = settle(client);

    const cJSON *answer = NULL;
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-completed-first", &answer) == 1);
    CHECK(cJSON_GetObjectItemCaseSensitive(params_of(answer), "result") != NULL);
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-success-false", &answer) == 1);
    CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(answer), "error"));
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-dup", NULL) == 1);
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-cancelled", NULL) == 0);
    pthread_mutex_lock(&g_slow_mutex);
    CHECK(g_slow_dup_calls == 1);
    CHECK(g_slow_cancelled_calls == 1);
    pthread_mutex_unlock(&g_slow_mutex);
    cJSON_Delete(log);

    copilot_session_destroy(session);
    copilot_session_free(session);
    stop_client(client);
}

static void test_deleted_session_is_disconnected(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_tool_t tools[1];
    memset(tools, 0, sizeof(tools));
    tools[0].name = "slow";
    tools[0].handler = slow_tool;
    copilot_session_config_t config = copilot_session_config_default();
    config.tools = tools;
    config.tools_count = 1;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }

    pthread_mutex_lock(&g_slow_mutex);
    g_slow_release = 0;
    g_slow_started = 0;
    pthread_mutex_unlock(&g_slow_mutex);
    run_script(session, steps(emit_step("external_tool.requested",
                                        "{'requestId':'req-deleted','toolCallId':'c','toolName':'slow','arguments':{}}"),
                              NULL));
    pthread_mutex_lock(&g_slow_mutex);
    for (int i = 0; i < 1000 && g_slow_started < 1; i++) {
        pthread_mutex_unlock(&g_slow_mutex);
        sleep_ms(10);
        pthread_mutex_lock(&g_slow_mutex);
    }
    pthread_mutex_unlock(&g_slow_mutex);

    /* A handler that finishes after the deletion does not answer for the deleted session. */
    CHECK(copilot_client_delete_session(client, copilot_session_get_id(session)) == COPILOT_OK);
    pthread_mutex_lock(&g_slow_mutex);
    g_slow_release = 1;
    pthread_mutex_unlock(&g_slow_mutex);
    cJSON *log = settle(client);
    CHECK(count_requests(log, "session.delete", NULL, NULL) == 1);
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-deleted", NULL) == 0);
    cJSON_Delete(log);

    /* The deleted session's handle outlives the client; freeing it must not touch the client. */
    stop_client(client);
    copilot_session_free(session);
}

static void test_tool_progress(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_tool_t tool;
    memset(&tool, 0, sizeof(tool));
    tool.name = "progress";
    tool.handler = progress_tool;
    copilot_session_config_t config = copilot_session_config_default();
    config.tools = &tool;
    config.tools_count = 1;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }

    /* The fake CLI answers session.tools.reportProgress with -32601, like CLI 1.0.113. */
    run_script(session, steps(emit_step("external_tool.requested",
                                        "{'requestId':'req-progress','toolCallId':'c','toolName':'progress','arguments':{}}"),
                              NULL));
    const expect_t expects[] = {{"session.tools.handlePendingToolCall", "req-progress"}};
    cJSON_Delete(wait_for(client, expects, 1));

    /* Reporting for a request whose handler returned, or without an SDK invocation, sends nothing. */
    copilot_tool_invocation_t after_return;
    memset(&after_return, 0, sizeof(after_return));
    after_return.session = session;
    after_return.request_id = "req-progress";
    copilot_tool_invocation_report_progress(&after_return, "after-return");
    copilot_tool_invocation_t detached;
    memset(&detached, 0, sizeof(detached));
    detached.request_id = "req-progress";
    copilot_tool_invocation_report_progress(&detached, "not-dispatched-by-the-sdk");
    cJSON *log = received_log(client);

    const cJSON *report = NULL;
    CHECK(count_requests(log, "session.tools.reportProgress", NULL, &report) == 1);
    char expected[256];
    snprintf(expected, sizeof(expected), "{'sessionId':'%s','requestId':'req-progress','message':'working'}",
             copilot_session_get_id(session));
    CHECK_JSON(params_of(report), expected);
    const cJSON *answer = NULL;
    CHECK(count_requests(log, "session.tools.handlePendingToolCall", "req-progress", &answer) == 1);
    CHECK_JSON(path(params_of(answer), "result", "textResultForLlm"), "'done'");
    CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(answer), "error"));
    cJSON_Delete(log);

    copilot_session_destroy(session);
    copilot_session_free(session);
    stop_client(client);
}

static cJSON *permission_step(const char *request_id, const char *tool_name, int resolved_by_hook)
{
    char data[512];
    snprintf(data, sizeof(data),
             "{'requestId':'%s','permissionRequest':{'kind':'custom-tool','toolCallId':'call-1','toolName':'%s'},"
             "'promptRequest':{'kind':'custom-tool','toolName':'%s'}%s}",
             request_id, tool_name, tool_name, resolved_by_hook ? ",'resolvedByHook':true" : "");
    return emit_step("permission.requested", data);
}

static void test_permission_events(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_session_config_t config = copilot_session_config_default();
    config.on_permission_request = permission_by_tool_name;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }
    g_permission_calls = 0;
    g_permission_requests_complete = 0;

    run_script(session, steps(permission_step("perm-approve", "approve", 0),
                              permission_step("perm-deny", "deny", 0),
                              permission_step("perm-deny-rules", "deny-rules", 0),
                              permission_step("perm-deny-no-rule", "deny-no-rule", 0),
                              permission_step("perm-feedback", "feedback", 0),
                              permission_step("perm-session", "session", 0),
                              permission_step("perm-no-result", "no-result", 0),
                              permission_step("perm-throw", "throw", 0),
                              permission_step("perm-hook", "approve", 1),
                              NULL));
    const char *method = "session.permissions.handlePendingPermissionRequest";
    const expect_t expects[] = {{method, "perm-approve"}, {method, "perm-deny"}, {method, "perm-deny-rules"},
                                {method, "perm-deny-no-rule"}, {method, "perm-feedback"},
                                {method, "perm-session"}, {method, "perm-throw"}};
    cJSON_Delete(wait_for(client, expects, sizeof(expects) / sizeof(expects[0])));
    cJSON *log = settle(client);

    const cJSON *answer = NULL;
    count_requests(log, method, "perm-approve", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'kind':'approve-once'}");
    CHECK(strcmp(str_item(params_of(answer), "sessionId"), copilot_session_get_id(session)) == 0);
    count_requests(log, method, "perm-deny", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'kind':'reject'}");
    count_requests(log, method, "perm-deny-rules", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'kind':'reject'}");
    count_requests(log, method, "perm-deny-no-rule", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'kind':'reject'}");
    count_requests(log, method, "perm-feedback", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'kind':'reject','feedback':'not allowed'}");
    count_requests(log, method, "perm-session", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'kind':'approve-for-session'}");
    count_requests(log, method, "perm-throw", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'kind':'user-not-available'}");
    CHECK(count_requests(log, method, "perm-no-result", NULL) == 0);
    CHECK(count_requests(log, method, "perm-hook", NULL) == 0);
    CHECK(g_permission_calls == 8); /* resolvedByHook never reaches the handler */
    CHECK(g_permission_requests_complete == 8);
    cJSON_Delete(log);

    copilot_session_destroy(session);
    copilot_session_free(session);
    stop_client(client);
}

static void test_elicitation_and_command_events(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_command_definition_t commands[2];
    memset(commands, 0, sizeof(commands));
    commands[0].name = "deploy";
    commands[0].description = "Deploy it";
    commands[0].handler = deploy_command;
    commands[1].name = "describe";
    commands[1].handler = deploy_command;
    copilot_session_config_t config = copilot_session_config_default();
    config.on_elicitation_request = elicitation_handler;
    config.commands = commands;
    config.commands_count = 2;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }
    g_deploy_calls = 0;

    run_script(session, steps(emit_step("elicitation.requested",
                                        "{'requestId':'elic-1','message':'Your name?','requestedSchema':{'type':'object'},'mode':'form','_meta':{'trace':'t1'}}"),
                              emit_step("elicitation.requested", "{'requestId':'elic-2','message':'boom'}"),
                              emit_step("command.execute",
                                        "{'requestId':'cmd-1','command':'/deploy prod','commandName':'deploy','args':'prod'}"),
                              emit_step("command.execute",
                                        "{'requestId':'cmd-2','command':'/unknown','commandName':'unknown','args':''}"),
                              NULL));
    const expect_t expects[] = {{"session.ui.handlePendingElicitation", "elic-1"},
                                {"session.ui.handlePendingElicitation", "elic-2"},
                                {"session.commands.handlePendingCommand", "cmd-1"},
                                {"session.commands.handlePendingCommand", "cmd-2"}};
    cJSON *log = wait_for(client, expects, 4);

    const cJSON *answer = NULL;
    count_requests(log, "session.ui.handlePendingElicitation", "elic-1", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'action':'accept','content':{'name':'Mona'},'_meta':{'echo':true}}");
    count_requests(log, "session.ui.handlePendingElicitation", "elic-2", &answer);
    CHECK_JSON(path(params_of(answer), "result", NULL), "{'action':'cancel'}");
    count_requests(log, "session.commands.handlePendingCommand", "cmd-1", &answer);
    char expected[256];
    snprintf(expected, sizeof(expected), "{'sessionId':'%s','requestId':'cmd-1'}", copilot_session_get_id(session));
    CHECK_JSON(params_of(answer), expected);
    count_requests(log, "session.commands.handlePendingCommand", "cmd-2", &answer);
    CHECK_JSON(path(params_of(answer), "error", NULL), "'Unknown command: unknown'");
    CHECK(g_deploy_calls == 1);
    CHECK(strcmp(g_deploy_args, "prod") == 0);

    const cJSON *create = NULL;
    count_requests(log, "session.create", NULL, &create);
    CHECK_JSON(path(params_of(create), "interaction", "requestElicitation"), "true");
    CHECK_JSON(path(params_of(create), "interaction", "commands"),
               "[{'name':'deploy','description':'Deploy it'},{'name':'describe','description':''}]");
    cJSON_Delete(log);

    copilot_session_destroy(session);
    copilot_session_free(session);
    stop_client(client);
}

static void test_create_and_resume_payloads(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;

    const char *all_tools[] = {"*", NULL};
    const char *args[] = {"server.js", NULL};
    copilot_mcp_server_config_t servers[3];
    memset(servers, 0, sizeof(servers));
    servers[0].name = "local";
    servers[0].type = COPILOT_MCP_SERVER_STDIO;
    servers[0].command = "node";
    servers[0].args = args;
    servers[0].tools = all_tools;
    servers[0].defer_tools = COPILOT_TOOL_DEFER_NEVER;
    servers[1].name = "remote";
    servers[1].type = COPILOT_MCP_SERVER_HTTP;
    servers[1].url = "https://example.com/mcp";
    servers[1].defer_tools = COPILOT_TOOL_DEFER_AUTO;
    servers[2].name = "plain";
    servers[2].command = "plain";

    copilot_extension_sources_t create_sources;
    memset(&create_sources, 0, sizeof(create_sources));
    create_sources.plugins = false;
    create_sources.has_plugins = true;
    const char *no_paths[] = {NULL};

    copilot_session_config_t config = copilot_session_config_default();
    config.mcp_servers = servers;
    config.mcp_servers_count = 3;
    config.extension_sources = &create_sources;
    config.extension_paths = no_paths;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }

    copilot_extension_sources_t resume_sources;
    memset(&resume_sources, 0, sizeof(resume_sources));
    resume_sources.user = true;
    resume_sources.has_user = true;
    resume_sources.project = false;
    resume_sources.has_project = true;
    const char *paths[] = {"./ext/extension.mjs", NULL};
    copilot_session_config_t resume = copilot_session_config_default();
    resume.extension_sources = &resume_sources;
    resume.extension_paths = paths;
    copilot_session_t *resumed = NULL;
    CHECK(copilot_client_resume_session(client, copilot_session_get_id(session), &resume, &resumed) == COPILOT_OK);
    copilot_session_t *plain_resume = NULL;
    CHECK(copilot_client_resume_session(client, copilot_session_get_id(session), NULL, &plain_resume) == COPILOT_OK);

    cJSON *log = received_log(client);
    const cJSON *create = NULL;
    CHECK(count_requests(log, "session.create", NULL, &create) == 1);
    CHECK_JSON(path(params_of(create), "extensionSources", NULL), "{'plugins':false}");
    CHECK_JSON(path(params_of(create), "extensionPaths", NULL), "[]");
    const cJSON *mcp_servers = path(params_of(create), "mcp", "servers");
    CHECK_JSON(path(mcp_servers, "local", NULL), "{'command':'node','args':['server.js'],'tools':['*'],'deferTools':'never'}");
    CHECK_JSON(path(mcp_servers, "remote", NULL), "{'type':'http','url':'https://example.com/mcp','deferTools':'auto'}");
    CHECK_JSON(path(mcp_servers, "plain", NULL), "{'command':'plain'}");

    int resumes = 0;
    const cJSON *message = NULL;
    cJSON_ArrayForEach(message, log) {
        if (strcmp(str_item(message, "method"), "session.resume") != 0) continue;
        if (resumes == 0) {
            CHECK_JSON(path(params_of(message), "extensionSources", NULL), "{'user':true,'project':false}");
            CHECK_JSON(path(params_of(message), "extensionPaths", NULL), "['./ext/extension.mjs']");
        } else {
            CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(message), "extensionSources"));
            CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(message), "extensionPaths"));
        }
        resumes++;
    }
    CHECK(resumes == 2);
    cJSON_Delete(log);

    stop_client(client);
}

static void test_host_policy_pre_check(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    g_host_policy_calls = 0;

    copilot_host_policy_pre_check_options_t options;
    memset(&options, 0, sizeof(options));
    options.policy_revision = 7;
    options.on_request = host_policy;

    copilot_session_config_t capable = copilot_session_config_default();
    capable.model = "fake-host-policy-capable";
    capable.host_policy_pre_check = &options;
    copilot_session_t *session = create_session(client, &capable);
    copilot_session_config_t unsupported = copilot_session_config_default();
    unsupported.host_policy_pre_check = &options;
    copilot_session_t *unsupported_session = create_session(client, &unsupported);
    copilot_session_t *plain_session = create_session(client, NULL);
    if (!session || !unsupported_session || !plain_session) {
        stop_client(client);
        return;
    }

    char owned[512], unknown[512], no_handler[512];
    const char *shape = "{'request':{'method':'hostPolicy.preCheck','params':{'sessionId':'%s','requestId':'%s',"
                        "'permissionRequest':{'kind':'read'},'promptRequest':{'kind':'read'},"
                        "'agentMode':'autopilot','policyRevision':7}}}";
    snprintf(owned, sizeof(owned), shape, copilot_session_get_id(session), "hp-1");
    snprintf(unknown, sizeof(unknown), shape, "unknown-session", "hp-2");
    snprintf(no_handler, sizeof(no_handler), shape, copilot_session_get_id(plain_session), "hp-3");
    run_script(session, steps(raw_step(owned), raw_step(unknown), raw_step(no_handler), NULL));
    const expect_t expects[] = {{NULL, "srv-1"}, {NULL, "srv-2"}, {NULL, "srv-3"}};
    cJSON *log = wait_for(client, expects, 3);

    CHECK_JSON(path(response_to(log, "srv-1"), "result", NULL), "{'decision':'approve','policyRevision':7}");
    const char *unavailable = "{'code':-32600,'message':'Host policy pre-check owner is unavailable'}";
    CHECK_JSON(path(response_to(log, "srv-2"), "error", NULL), unavailable);
    CHECK_JSON(path(response_to(log, "srv-3"), "error", NULL), unavailable);
    CHECK(g_host_policy_calls == 1);
    CHECK(strcmp(g_host_policy_agent_mode, "autopilot") == 0);

    /* getCapabilities for both sessions with the option; configure only after the
     * capable one reported hostPolicyPreCheck: true. */
    int capability_checks = 0, configures = 0, capabilities_index = -1, configure_index = -1, index = 0;
    const cJSON *message = NULL;
    cJSON_ArrayForEach(message, log) {
        const char *method = str_item(message, "method");
        if (strcmp(method, "session.permissions.getCapabilities") == 0) {
            capability_checks++;
            if (capabilities_index < 0) capabilities_index = index;
        } else if (strcmp(method, "session.permissions.configure") == 0) {
            configures++;
            configure_index = index;
            char expected[256];
            snprintf(expected, sizeof(expected),
                     "{'sessionId':'%s','hostPolicyPreCheck':{'enabled':true,'policyRevision':7}}",
                     copilot_session_get_id(session));
            CHECK_JSON(params_of(message), expected);
        } else if (strcmp(method, "session.create") == 0) {
            char *payload = cJSON_PrintUnformatted(params_of(message));
            CHECK(payload && !strstr(payload, "hostPolicyPreCheck") && !strstr(payload, "policyRevision"));
            free(payload);
        }
        index++;
    }
    CHECK(capability_checks == 2);
    CHECK(configures == 1);
    CHECK(capabilities_index >= 0 && capabilities_index < configure_index);
    cJSON_Delete(log);

    stop_client(client);
}

static void test_command_catalog_and_context_board(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;

    copilot_runtime_command_catalog_request_t request;
    memset(&request, 0, sizeof(request));
    request.include_unavailable = true;
    request.has_include_unavailable = true;
    char *catalog = NULL;
    CHECK(copilot_client_list_commands(client, &request, &catalog) == COPILOT_OK);
    cJSON *parsed = catalog ? cJSON_Parse(catalog) : NULL;
    CHECK_JSON(path(cJSON_GetArrayItem(path(parsed, "commands", NULL), 0), "name", NULL), "'help'");
    cJSON_Delete(parsed);
    free(catalog);
    catalog = NULL;
    CHECK(copilot_client_list_commands(client, NULL, &catalog) == COPILOT_OK);
    free(catalog);
    char *prompt = NULL;
    CHECK(copilot_client_get_context_board_consolidation_prompt(client, &prompt) == COPILOT_OK);
    CHECK(prompt && strcmp(prompt, "Consolidate the board.") == 0);
    free(prompt);

    cJSON *log = received_log(client);
    int lists = 0;
    const cJSON *message = NULL;
    cJSON_ArrayForEach(message, log) {
        if (strcmp(str_item(message, "method"), "commands.list") == 0) {
            CHECK_JSON(params_of(message), lists == 0 ? "{'includeUnavailable':true}" : "{}");
            lists++;
        }
    }
    CHECK(lists == 2);
    const cJSON *board = NULL;
    CHECK(count_requests(log, "contextBoard.getConsolidationPrompt", NULL, &board) == 1);
    CHECK_JSON(params_of(board), "{}");
    cJSON_Delete(log);

    stop_client(client);
}

static void test_mcp_oauth_event(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_session_config_t config = copilot_session_config_default();
    config.on_mcp_auth_request = mcp_token;
    copilot_session_t *session = create_session(client, &config);
    if (!session) {
        stop_client(client);
        return;
    }

    run_script(session, steps(emit_step("mcp.oauth_required",
                                        "{'requestId':'oauth-1','serverName':'server','serverUrl':'https://example.com'}"),
                              NULL));
    const expect_t expects[] = {{"session.mcp.oauth.handlePendingRequest", "oauth-1"}};
    cJSON *log = wait_for(client, expects, 1);

    char expected[256];
    const cJSON *answer = NULL;
    count_requests(log, "session.mcp.oauth.handlePendingRequest", "oauth-1", &answer);
    snprintf(expected, sizeof(expected), "{'kind':'token','accessToken':'token-for-%s'}", copilot_session_get_id(session));
    CHECK_JSON(path(params_of(answer), "result", NULL), expected);
    const cJSON *interest = NULL;
    CHECK(count_requests(log, "session.eventLog.registerInterest", NULL, &interest) == 1);
    snprintf(expected, sizeof(expected), "{'sessionId':'%s','eventType':'mcp.oauth_required'}",
             copilot_session_get_id(session));
    CHECK_JSON(params_of(interest), expected);
    const cJSON *create = NULL;
    count_requests(log, "session.create", NULL, &create);
    CHECK(!cJSON_GetObjectItemCaseSensitive(params_of(create), "mcpAuthHandler"));
    cJSON_Delete(log);

    stop_client(client);
}

static void test_event_envelope_fields(void)
{
    copilot_client_t *client = start_client();
    if (!client) return;
    copilot_session_t *session = create_session(client, NULL);
    if (!session) {
        stop_client(client);
        return;
    }
    g_custom_events = 0;
    copilot_session_on_type(session, "custom.event", on_custom_event, NULL);
    run_script(session, steps(raw_step("{'emit':{'type':'custom.event','occurredAt':'2026-11-25T09:59:59.000Z',"
                                       "'agentId':'agent-7','data':{}}}"),
                              NULL));
    cJSON_Delete(received_log(client)); /* the event is dispatched before this returns */
    CHECK(g_custom_events == 1);
    CHECK(strcmp(g_occurred_at, "2026-11-25T09:59:59.000Z") == 0);
    CHECK(strcmp(g_agent_id, "agent-7") == 0);

    stop_client(client);
}

typedef struct {
    const char *name;
    void (*run)(void);
} test_case_t;

static void *watchdog(void *arg)
{
    (void)arg;
    sleep_ms(120000);
    fprintf(stderr, "watchdog: the unit tests did not finish within 120 seconds\n");
    _Exit(3);
    return NULL;
}

int main(int argc, char **argv)
{
    if (argc < 2) {
        fprintf(stderr, "usage: copilot_unit_tests <path-to-copilot_fake_cli>\n");
        return 2;
    }
    g_fake_cli_path = argv[1];

    /* A dispatch deadlock would otherwise hang the test run forever. */
    pthread_t watchdog_thread;
    if (pthread_create(&watchdog_thread, NULL, watchdog, NULL) == 0) pthread_detach(watchdog_thread);

    const test_case_t tests[] = {
        {"tool event is answered with the handler result", test_tool_event_is_answered_with_result},
        {"tool errors, unknown tools and the legacy request", test_tool_errors_and_ignored_requests},
        {"tool answer races (completed first, success false, duplicate, cancelled)", test_tool_answer_races},
        {"deleted session is disconnected", test_deleted_session_is_disconnected},
        {"tool progress reporting", test_tool_progress},
        {"permission events map legacy kinds", test_permission_events},
        {"elicitation and command events", test_elicitation_and_command_events},
        {"create and resume payloads (extensions, deferTools)", test_create_and_resume_payloads},
        {"host policy pre-check", test_host_policy_pre_check},
        {"command catalog and context board", test_command_catalog_and_context_board},
        {"MCP OAuth event", test_mcp_oauth_event},
        {"event occurredAt and agentId", test_event_envelope_fields},
    };
    const size_t count = sizeof(tests) / sizeof(tests[0]);

    size_t failed_tests = 0;
    for (size_t i = 0; i < count; i++) {
        g_current_test = tests[i].name;
        const int before = g_failures;
        tests[i].run();
        const int passed = g_failures == before;
        if (!passed) failed_tests++;
        printf("%s %s\n", passed ? "[PASS]" : "[FAIL]", tests[i].name);
        fflush(stdout);
    }
    printf("%zu/%zu tests passed\n", count - failed_tests, count);
    return failed_tests == 0 ? 0 : 1;
}
