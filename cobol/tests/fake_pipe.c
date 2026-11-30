/* -------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 * -------------------------------------------------------------------------------------
 *
 * Scripted stand-in for src/copilot_pipe.c used by the unit tests. It implements the same
 * copilot_pipe_* functions without a CLI process: messages fed by the test are returned by
 * copilot_pipe_read in order, every written message is recorded, and a request whose method
 * has a canned response gets that response queued (with its id) as soon as it is written.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAX_MESSAGES 256
#define MAX_RESPONDERS 64

typedef struct {
    char *method;
    char *body; /* result JSON, or error message when is_error */
    int is_error;
    int error_code;
    char *before; /* optional message queued once before the next response */
    char *after;  /* optional message queued once after the next response */
} responder;

static char *g_inbound[MAX_MESSAGES];
static int g_in_head = 0, g_in_count = 0;
static char *g_written[MAX_MESSAGES];
static int g_written_count = 0;
static responder g_responders[MAX_RESPONDERS];
static int g_responder_count = 0;
static int g_running = 0;

static int trimmed(const char *text, int len) {
    while (len > 0 && (text[len - 1] == ' ' || text[len - 1] == '\0')) len--;
    return len;
}

static char *copy_text(const char *text, int len) {
    char *copy = (char *)malloc((size_t)len + 1);
    memcpy(copy, text, (size_t)len);
    copy[len] = '\0';
    return copy;
}

static void queue_inbound(char *message) {
    if (g_in_count >= MAX_MESSAGES) {
        free(message);
        return;
    }
    g_inbound[(g_in_head + g_in_count) % MAX_MESSAGES] = message;
    g_in_count++;
}

static void copy_out(const char *text, char *out, int cap) {
    int n = (int)strlen(text);
    if (n > cap) n = cap;
    memset(out, ' ', (size_t)cap);
    memcpy(out, text, (size_t)n);
}

/* Text of a string member ("key":"value") of a message, or NULL. */
static char *string_member(const char *message, const char *key) {
    char pattern[64];
    snprintf(pattern, sizeof pattern, "\"%s\":\"", key);
    const char *start = strstr(message, pattern);
    if (start == NULL) return NULL;
    start += strlen(pattern);
    const char *end = strchr(start, '"');
    if (end == NULL) return NULL;
    return copy_text(start, (int)(end - start));
}

/* The raw id of a request written as {"jsonrpc":"2.0","id":N,...}, or NULL. */
static char *request_id(const char *message) {
    const char *prefix = "{\"jsonrpc\":\"2.0\",\"id\":";
    if (strncmp(message, prefix, strlen(prefix)) != 0) return NULL;
    const char *start = message + strlen(prefix);
    const char *end = start;
    while (*end != '\0' && *end != ',' && *end != '}') end++;
    return copy_text(start, (int)(end - start));
}

static void respond(const char *message) {
    char *method = string_member(message, "method");
    char *id = request_id(message);
    if (method == NULL || id == NULL) {
        free(method);
        free(id);
        return;
    }
    for (int i = 0; i < g_responder_count; i++) {
        responder *r = &g_responders[i];
        if (strcmp(r->method, method) != 0) continue;
        if (r->before != NULL) {
            queue_inbound(r->before);
            r->before = NULL;
        }
        size_t size = strlen(r->body) + strlen(id) + 128;
        char *reply = (char *)malloc(size);
        if (r->is_error) {
            snprintf(reply, size, "{\"jsonrpc\":\"2.0\",\"id\":%s,\"error\":{\"code\":%d,\"message\":\"%s\"}}",
                     id, r->error_code, r->body);
        } else {
            snprintf(reply, size, "{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":%s}", id, r->body);
        }
        queue_inbound(reply);
        if (r->after != NULL) {
            queue_inbound(r->after);
            r->after = NULL;
        }
        break;
    }
    free(method);
    free(id);
}

static responder *find_responder(const char *method) {
    for (int i = 0; i < g_responder_count; i++) {
        if (strcmp(g_responders[i].method, method) == 0) return &g_responders[i];
    }
    if (g_responder_count >= MAX_RESPONDERS) return NULL;
    responder *r = &g_responders[g_responder_count++];
    memset(r, 0, sizeof *r);
    r->method = copy_text(method, (int)strlen(method));
    r->body = copy_text("{}", 2);
    return r;
}

int copilot_pipe_start(const char *path, int path_len, const char *cwd, int cwd_len,
                       const char *log_level, int log_len) {
    (void)path;
    (void)path_len;
    (void)cwd;
    (void)cwd_len;
    (void)log_level;
    (void)log_len;
    g_running = 1;
    return 0;
}

int copilot_pipe_write(const char *body, int len) {
    if (!g_running) return -1;
    len = trimmed(body, len);
    char *message = copy_text(body, len);
    if (g_written_count < MAX_MESSAGES) {
        g_written[g_written_count++] = copy_text(message, len);
    }
    respond(message);
    free(message);
    return 0;
}

/* Fed messages in order; an empty queue reads as a timeout, or as the end of the CLI's
 * output when waiting without a limit, so a test never blocks. */
int copilot_pipe_read(char *out, int cap, int *len, int timeout_ms) {
    *len = 0;
    if (!g_running) return -1;
    if (g_in_count == 0) return timeout_ms >= 0 ? 1 : -1;
    char *message = g_inbound[g_in_head];
    g_in_head = (g_in_head + 1) % MAX_MESSAGES;
    g_in_count--;
    copy_out(message, out, cap);
    *len = (int)strlen(message);
    free(message);
    return 0;
}

int copilot_pipe_stop(void) {
    g_running = 0;
    return 0;
}

int copilot_pipe_error(char *out, int cap) {
    copy_out("fake pipe", out, cap);
    return 9;
}

/* Test controls -------------------------------------------------------------------- */

int fake_pipe_reset(void) {
    while (g_in_count > 0) {
        free(g_inbound[g_in_head]);
        g_in_head = (g_in_head + 1) % MAX_MESSAGES;
        g_in_count--;
    }
    g_in_head = 0;
    for (int i = 0; i < g_written_count; i++) free(g_written[i]);
    g_written_count = 0;
    for (int i = 0; i < g_responder_count; i++) {
        free(g_responders[i].method);
        free(g_responders[i].body);
        free(g_responders[i].before);
        free(g_responders[i].after);
    }
    g_responder_count = 0;
    return 0;
}

/* Queue an inbound message (trailing spaces dropped). */
int fake_pipe_feed(const char *message, int len) {
    queue_inbound(copy_text(message, trimmed(message, len)));
    return 0;
}

/* Answer every later request for method with {"result": result}. */
int fake_pipe_respond(const char *method, int method_len, const char *result, int result_len) {
    char *name = copy_text(method, trimmed(method, method_len));
    responder *r = find_responder(name);
    free(name);
    if (r == NULL) return -1;
    free(r->body);
    r->body = copy_text(result, trimmed(result, result_len));
    r->is_error = 0;
    return 0;
}

/* Answer every later request for method with a JSON-RPC error. */
int fake_pipe_respond_error(const char *method, int method_len, int code, const char *message,
                            int message_len) {
    char *name = copy_text(method, trimmed(method, method_len));
    responder *r = find_responder(name);
    free(name);
    if (r == NULL) return -1;
    free(r->body);
    r->body = copy_text(message, trimmed(message, message_len));
    r->is_error = 1;
    r->error_code = code;
    return 0;
}

/* Queue message once, just before the next response to method. */
int fake_pipe_before_response(const char *method, int method_len, const char *message, int len) {
    char *name = copy_text(method, trimmed(method, method_len));
    responder *r = find_responder(name);
    free(name);
    if (r == NULL) return -1;
    free(r->before);
    r->before = copy_text(message, trimmed(message, len));
    return 0;
}

/* Queue message once, just after the next response to method. */
int fake_pipe_after_response(const char *method, int method_len, const char *message, int len) {
    char *name = copy_text(method, trimmed(method, method_len));
    responder *r = find_responder(name);
    free(name);
    if (r == NULL) return -1;
    free(r->after);
    r->after = copy_text(message, trimmed(message, len));
    return 0;
}

/* Number of written messages that contain needle (all of them for a blank needle). */
int fake_pipe_count_written(const char *needle, int len) {
    char *text = copy_text(needle, trimmed(needle, len));
    int count = 0;
    for (int i = 0; i < g_written_count; i++) {
        if (text[0] == '\0' || strstr(g_written[i], text) != NULL) count++;
    }
    free(text);
    return count;
}

/* Copy the last written message that contains needle into out (spaces when none).
 * Returns its length. */
int fake_pipe_last_written(const char *needle, int len, char *out, int cap) {
    char *text = copy_text(needle, trimmed(needle, len));
    int found = -1;
    for (int i = g_written_count - 1; i >= 0 && found < 0; i--) {
        if (text[0] == '\0' || strstr(g_written[i], text) != NULL) found = i;
    }
    free(text);
    if (found < 0) {
        memset(out, ' ', (size_t)cap);
        return 0;
    }
    copy_out(g_written[found], out, cap);
    return (int)strlen(g_written[found]);
}

/* Number of fed messages not read yet. */
int fake_pipe_pending(void) {
    return g_in_count;
}
