/* -------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 * -------------------------------------------------------------------------------------
 *
 * Pipe transport for the COBOL SDK, CALLed from COPILOT-CLIENT.cob. It spawns one Copilot
 * CLI child process (stdin and stdout connected to pipes; stderr and the environment are
 * inherited) and exchanges Content-Length framed JSON-RPC messages with it. COBOL passes
 * alphanumeric items BY REFERENCE with their lengths BY VALUE; received messages are copied
 * into the caller's item and padded with spaces. POSIX uses fork/exec; Windows uses
 * CreateProcessW.
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#include <windows.h>
#else
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#endif

#define MAX_MESSAGE (64 * 1024 * 1024)

static char g_error[512];
static char *g_buffer = NULL;
static size_t g_length = 0;
static size_t g_capacity = 0;
static int g_running = 0;

#ifdef _WIN32
static HANDLE g_process = NULL;
static HANDLE g_stdin = NULL;
static HANDLE g_stdout = NULL;
#else
static pid_t g_pid = -1;
static int g_stdin = -1;
static int g_stdout = -1;
#endif

static void set_error(const char *what, long code) {
    snprintf(g_error, sizeof g_error, "%s (error %ld)", what, code);
}

/* Length of a COBOL item without its trailing spaces. */
static int trimmed_length(const char *text, int len) {
    while (len > 0 && (text[len - 1] == ' ' || text[len - 1] == '\0')) len--;
    return len;
}

static char *copy_text(const char *text, int len) {
    char *copy = (char *)malloc((size_t)len + 1);
    if (copy == NULL) return NULL;
    memcpy(copy, text, (size_t)len);
    copy[len] = '\0';
    return copy;
}

#ifdef _WIN32

static wchar_t *to_wide(const char *text) {
    int n = MultiByteToWideChar(CP_UTF8, 0, text, -1, NULL, 0);
    wchar_t *wide = (wchar_t *)calloc((size_t)(n > 0 ? n : 1), sizeof(wchar_t));
    if (wide != NULL && n > 0) MultiByteToWideChar(CP_UTF8, 0, text, -1, wide, n);
    return wide;
}

typedef struct {
    wchar_t *text;
    size_t len;
    size_t cap;
} wbuf;

static int wbuf_put(wbuf *b, wchar_t c, size_t count) {
    if (b->len + count + 1 > b->cap) {
        size_t cap = b->cap ? b->cap : 256;
        while (b->len + count + 1 > cap) cap *= 2;
        wchar_t *grown = (wchar_t *)realloc(b->text, cap * sizeof(wchar_t));
        if (grown == NULL) return -1;
        b->text = grown;
        b->cap = cap;
    }
    for (size_t i = 0; i < count; i++) b->text[b->len++] = c;
    b->text[b->len] = L'\0';
    return 0;
}

/* Appends one argument quoted the way CommandLineToArgvW and the C runtime parse it. */
static int append_quoted(wbuf *b, const char *arg_utf8) {
    wchar_t *arg = to_wide(arg_utf8);
    int rc = 0;
    if (arg == NULL) return -1;
    if (b->len > 0 && wbuf_put(b, L' ', 1) != 0) rc = -1;
    if (rc == 0 && *arg != L'\0' && wcspbrk(arg, L" \t\n\v\"") == NULL) {
        for (const wchar_t *p = arg; *p && rc == 0; p++) rc = wbuf_put(b, *p, 1);
        free(arg);
        return rc;
    }
    if (rc == 0) rc = wbuf_put(b, L'"', 1);
    for (const wchar_t *p = arg; rc == 0; p++) {
        size_t backslashes = 0;
        while (*p == L'\\') {
            p++;
            backslashes++;
        }
        if (*p == L'\0') {
            rc = wbuf_put(b, L'\\', backslashes * 2);
            break;
        }
        if (*p == L'"') {
            rc = wbuf_put(b, L'\\', backslashes * 2 + 1);
        } else if (backslashes > 0) {
            rc = wbuf_put(b, L'\\', backslashes);
        }
        if (rc == 0) rc = wbuf_put(b, *p, 1);
    }
    if (rc == 0) rc = wbuf_put(b, L'"', 1);
    free(arg);
    return rc;
}

static int spawn_child(char **argv, const char *dir) {
    wbuf cmd = {0};
    for (int i = 0; argv[i] != NULL; i++) {
        if (append_quoted(&cmd, argv[i]) != 0) {
            free(cmd.text);
            set_error("Out of memory building the command line", 0);
            return -1;
        }
    }
    wchar_t *wdir = dir != NULL ? to_wide(dir) : NULL;

    SECURITY_ATTRIBUTES sa;
    sa.nLength = sizeof sa;
    sa.lpSecurityDescriptor = NULL;
    sa.bInheritHandle = TRUE;
    HANDLE in_read = NULL, in_write = NULL, out_read = NULL, out_write = NULL;
    if (!CreatePipe(&in_read, &in_write, &sa, 0) || !CreatePipe(&out_read, &out_write, &sa, 0)) {
        set_error("Could not create the CLI pipes", (long)GetLastError());
        if (in_read) CloseHandle(in_read);
        if (in_write) CloseHandle(in_write);
        free(cmd.text);
        free(wdir);
        return -1;
    }
    SetHandleInformation(in_write, HANDLE_FLAG_INHERIT, 0);
    SetHandleInformation(out_read, HANDLE_FLAG_INHERIT, 0);

    STARTUPINFOW si;
    PROCESS_INFORMATION pi;
    memset(&si, 0, sizeof si);
    memset(&pi, 0, sizeof pi);
    si.cb = sizeof si;
    si.dwFlags = STARTF_USESTDHANDLES;
    si.hStdInput = in_read;
    si.hStdOutput = out_write;
    si.hStdError = GetStdHandle(STD_ERROR_HANDLE);
    BOOL ok = CreateProcessW(NULL, cmd.text, NULL, NULL, TRUE, CREATE_NO_WINDOW, NULL, wdir, &si, &pi);
    DWORD spawn_error = ok ? 0 : GetLastError();
    CloseHandle(in_read);
    CloseHandle(out_write);
    free(cmd.text);
    free(wdir);
    if (!ok) {
        CloseHandle(in_write);
        CloseHandle(out_read);
        set_error("Could not start the Copilot CLI", (long)spawn_error);
        return -1;
    }
    CloseHandle(pi.hThread);
    g_process = pi.hProcess;
    g_stdin = in_write;
    g_stdout = out_read;
    return 0;
}

static int write_all(const char *buf, size_t len) {
    while (len > 0) {
        DWORD written = 0;
        if (!WriteFile(g_stdin, buf, (DWORD)len, &written, NULL)) return -1;
        buf += written;
        len -= written;
    }
    return 0;
}

/* Reads available bytes into the buffer: 1 when some arrived, 0 on timeout, -1 at end. */
static int read_some(int timeout_ms) {
    ULONGLONG start = GetTickCount64();
    for (;;) {
        DWORD available = 0;
        if (!PeekNamedPipe(g_stdout, NULL, 0, NULL, &available, NULL)) return -1;
        if (available > 0) {
            if (g_length + available > g_capacity) {
                size_t cap = g_capacity ? g_capacity : 65536;
                while (g_length + available > cap) cap *= 2;
                char *grown = (char *)realloc(g_buffer, cap);
                if (grown == NULL) return -1;
                g_buffer = grown;
                g_capacity = cap;
            }
            DWORD got = 0;
            if (!ReadFile(g_stdout, g_buffer + g_length, available, &got, NULL) || got == 0) return -1;
            g_length += got;
            return 1;
        }
        if (timeout_ms >= 0 && GetTickCount64() - start >= (ULONGLONG)timeout_ms) return 0;
        Sleep(2);
    }
}

static void stop_child(void) {
    if (g_stdin != NULL) CloseHandle(g_stdin);
    g_stdin = NULL;
    if (g_process != NULL) {
        if (WaitForSingleObject(g_process, 5000) != WAIT_OBJECT_0) {
            TerminateProcess(g_process, 1);
            WaitForSingleObject(g_process, 5000);
        }
        CloseHandle(g_process);
    }
    g_process = NULL;
    if (g_stdout != NULL) CloseHandle(g_stdout);
    g_stdout = NULL;
}

#else

/* Moves a descriptor above the standard ones so dup2 onto 0 and 1 cannot clobber it. */
static int move_high(int fd) {
    if (fd > 2) return fd;
    int moved = fcntl(fd, F_DUPFD, 3);
    close(fd);
    return moved;
}

static void set_cloexec(int fd) {
    int flags = fcntl(fd, F_GETFD);
    if (flags >= 0) fcntl(fd, F_SETFD, flags | FD_CLOEXEC);
}

static int spawn_child(char **argv, const char *dir) {
    /* A write to a CLI that already exited must fail with EPIPE, not kill the program. */
    struct sigaction current;
    if (sigaction(SIGPIPE, NULL, &current) == 0 && current.sa_handler == SIG_DFL) {
        signal(SIGPIPE, SIG_IGN);
    }
    int in_pipe[2] = {-1, -1}, out_pipe[2] = {-1, -1}, err_pipe[2] = {-1, -1};
    if (pipe(in_pipe) != 0 || pipe(out_pipe) != 0 || pipe(err_pipe) != 0) {
        set_error("Could not create the CLI pipes", (long)errno);
        for (int i = 0; i < 2; i++) {
            if (in_pipe[i] >= 0) close(in_pipe[i]);
            if (out_pipe[i] >= 0) close(out_pipe[i]);
            if (err_pipe[i] >= 0) close(err_pipe[i]);
        }
        return -1;
    }
    for (int i = 0; i < 2; i++) {
        in_pipe[i] = move_high(in_pipe[i]);
        out_pipe[i] = move_high(out_pipe[i]);
        err_pipe[i] = move_high(err_pipe[i]);
    }
    set_cloexec(in_pipe[1]);
    set_cloexec(out_pipe[0]);
    set_cloexec(err_pipe[0]);
    set_cloexec(err_pipe[1]);

    pid_t pid = fork();
    if (pid == 0) {
        int failure[2] = {0, 0};
        dup2(in_pipe[0], 0);
        dup2(out_pipe[1], 1);
        close(in_pipe[0]);
        close(in_pipe[1]);
        close(out_pipe[0]);
        close(out_pipe[1]);
        close(err_pipe[0]);
        if (dir != NULL && chdir(dir) != 0) {
            failure[0] = 1;
            failure[1] = errno;
        } else {
            execvp(argv[0], argv);
            failure[0] = 2;
            failure[1] = errno;
        }
        if (write(err_pipe[1], failure, sizeof failure) < 0) {
            /* Nothing else can be reported from the child. */
        }
        _exit(127);
    }
    int fork_errno = errno;
    close(in_pipe[0]);
    close(out_pipe[1]);
    close(err_pipe[1]);
    if (pid < 0) {
        close(in_pipe[1]);
        close(out_pipe[0]);
        close(err_pipe[0]);
        set_error("Could not fork the Copilot CLI process", (long)fork_errno);
        return -1;
    }
    int failure[2] = {0, 0};
    ssize_t got;
    do {
        got = read(err_pipe[0], failure, sizeof failure);
    } while (got < 0 && errno == EINTR);
    close(err_pipe[0]);
    if (got == (ssize_t)sizeof failure) {
        waitpid(pid, NULL, 0);
        close(in_pipe[1]);
        close(out_pipe[0]);
        set_error(failure[0] == 1 ? "Could not enter the CLI working directory"
                                  : "Could not start the Copilot CLI",
                  (long)failure[1]);
        return -1;
    }
    g_pid = pid;
    g_stdin = in_pipe[1];
    g_stdout = out_pipe[0];
    return 0;
}

static int write_all(const char *buf, size_t len) {
    while (len > 0) {
        ssize_t written = write(g_stdin, buf, len);
        if (written < 0) {
            if (errno == EINTR) continue;
            return -1;
        }
        buf += written;
        len -= (size_t)written;
    }
    return 0;
}

/* Reads available bytes into the buffer: 1 when some arrived, 0 on timeout, -1 at end. */
static int read_some(int timeout_ms) {
    struct pollfd pfd;
    pfd.fd = g_stdout;
    pfd.events = POLLIN;
    pfd.revents = 0;
    int ready;
    do {
        ready = poll(&pfd, 1, timeout_ms < 0 ? -1 : timeout_ms);
    } while (ready < 0 && errno == EINTR);
    if (ready == 0) return 0;
    if (ready < 0) return -1;
    if (g_length + 65536 > g_capacity) {
        size_t cap = g_capacity ? g_capacity * 2 : 131072;
        char *grown = (char *)realloc(g_buffer, cap);
        if (grown == NULL) return -1;
        g_buffer = grown;
        g_capacity = cap;
    }
    ssize_t got;
    do {
        got = read(g_stdout, g_buffer + g_length, 65536);
    } while (got < 0 && errno == EINTR);
    if (got <= 0) return -1;
    g_length += (size_t)got;
    return 1;
}

static int wait_exit(int timeout_ms) {
    struct timespec pause = {0, 10 * 1000 * 1000};
    for (int waited = 0;; waited += 10) {
        pid_t done = waitpid(g_pid, NULL, WNOHANG);
        if (done == g_pid || (done < 0 && errno != EINTR)) return 1;
        if (waited >= timeout_ms) return 0;
        nanosleep(&pause, NULL);
    }
}

static void stop_child(void) {
    if (g_stdin >= 0) close(g_stdin);
    g_stdin = -1;
    if (g_pid > 0 && !wait_exit(5000)) {
        kill(g_pid, SIGTERM);
        if (!wait_exit(2000)) {
            kill(g_pid, SIGKILL);
            waitpid(g_pid, NULL, 0);
        }
    }
    g_pid = -1;
    if (g_stdout >= 0) close(g_stdout);
    g_stdout = -1;
}

#endif

/* Start the CLI: path (a .js entry point runs with node) with --headless --no-auto-update
 * --stdio and --log-level when log_level is not blank, in cwd when it is not blank.
 * Returns 0, or -1 with the reason available from copilot_pipe_error. */
int copilot_pipe_start(const char *path, int path_len, const char *cwd, int cwd_len,
                       const char *log_level, int log_len) {
    if (g_running) return 0;
    g_error[0] = '\0';
    path_len = trimmed_length(path, path_len);
    cwd_len = trimmed_length(cwd, cwd_len);
    log_len = trimmed_length(log_level, log_len);
    if (path_len == 0) {
        set_error("No Copilot CLI path", 0);
        return -1;
    }
    char *exe = copy_text(path, path_len);
    char *dir = cwd_len > 0 ? copy_text(cwd, cwd_len) : NULL;
    char *level = log_len > 0 ? copy_text(log_level, log_len) : NULL;
    char *argv[10];
    int argc = 0;
    char node[] = "node", headless[] = "--headless", no_update[] = "--no-auto-update";
    char stdio_flag[] = "--stdio", log_flag[] = "--log-level";
    if (path_len > 3 && strcmp(exe + path_len - 3, ".js") == 0) argv[argc++] = node;
    argv[argc++] = exe;
    argv[argc++] = headless;
    argv[argc++] = no_update;
    argv[argc++] = stdio_flag;
    if (level != NULL) {
        argv[argc++] = log_flag;
        argv[argc++] = level;
    }
    argv[argc] = NULL;
    int rc = spawn_child(argv, dir);
    free(exe);
    free(dir);
    free(level);
    if (rc != 0) return -1;
    g_length = 0;
    g_running = 1;
    return 0;
}

/* Write one message body with its Content-Length header. Returns 0 or -1. */
int copilot_pipe_write(const char *body, int len) {
    char header[64];
    if (!g_running) return -1;
    len = trimmed_length(body, len);
    int n = snprintf(header, sizeof header, "Content-Length: %d\r\n\r\n", len);
    if (write_all(header, (size_t)n) != 0 || write_all(body, (size_t)len) != 0) return -1;
    return 0;
}

/* Read the next message body into out (padded with spaces; a longer message is truncated)
 * and its full length into *len, waiting at most timeout_ms (negative waits without limit).
 * Returns 0, 1 on timeout, or -1 when the CLI closed its output. */
int copilot_pipe_read(char *out, int cap, int *len, int timeout_ms) {
    *len = 0;
    if (!g_running) return -1;
#ifdef _WIN32
    ULONGLONG start = GetTickCount64();
#else
    struct timespec started;
    clock_gettime(CLOCK_MONOTONIC, &started);
#endif
    for (;;) {
        char *end = NULL;
        for (size_t i = 0; i + 3 < g_length; i++) {
            if (memcmp(g_buffer + i, "\r\n\r\n", 4) == 0) {
                end = g_buffer + i;
                break;
            }
        }
        if (end != NULL) {
            long body_length = -1;
            for (char *p = g_buffer; p < end; p++) {
                if ((p == g_buffer || p[-1] == '\n') && end - p > 15 &&
                    (strncmp(p, "Content-Length:", 15) == 0 || strncmp(p, "content-length:", 15) == 0)) {
                    body_length = strtol(p + 15, NULL, 10);
                }
            }
            if (body_length < 0 || body_length > MAX_MESSAGE) return -1;
            size_t header_size = (size_t)(end - g_buffer) + 4;
            if (g_length >= header_size + (size_t)body_length) {
                int copy = body_length < cap ? (int)body_length : cap;
                memset(out, ' ', (size_t)cap);
                memcpy(out, g_buffer + header_size, (size_t)copy);
                *len = (int)body_length;
                size_t used = header_size + (size_t)body_length;
                memmove(g_buffer, g_buffer + used, g_length - used);
                g_length -= used;
                return 0;
            }
        }
        int wait_ms = -1;
        if (timeout_ms >= 0) {
#ifdef _WIN32
            long elapsed = (long)(GetTickCount64() - start);
#else
            struct timespec now;
            clock_gettime(CLOCK_MONOTONIC, &now);
            long elapsed = (long)((now.tv_sec - started.tv_sec) * 1000 + (now.tv_nsec - started.tv_nsec) / 1000000);
#endif
            wait_ms = timeout_ms - (int)elapsed;
            if (wait_ms <= 0) return 1;
        }
        int got = read_some(wait_ms);
        if (got == 0) return 1;
        if (got < 0) return -1;
    }
}

/* Close the CLI's input (it exits at end of input), wait up to five seconds, then terminate
 * it. Returns 0. */
int copilot_pipe_stop(void) {
    if (!g_running) return 0;
    stop_child();
    g_running = 0;
    g_length = 0;
    return 0;
}

/* Copy the last error message into out, padded with spaces. Returns its length. */
int copilot_pipe_error(char *out, int cap) {
    int n = (int)strlen(g_error);
    if (n > cap) n = cap;
    memset(out, ' ', (size_t)cap);
    memcpy(out, g_error, (size_t)n);
    return n;
}
