/* -------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 * -------------------------------------------------------------------------------------
 *
 * Process helpers for the Fortran SDK, called through ISO_C_BINDING (module copilot_process).
 * Spawns the Copilot CLI with its stdin and stdout connected to pipes (stderr and the
 * environment are inherited), writes and reads raw bytes with an optional timeout, and
 * stops the process. POSIX uses fork/exec; Windows uses CreateProcessW.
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

typedef struct copilot_process {
#ifdef _WIN32
    HANDLE process;
    HANDLE stdin_write;
    HANDLE stdout_read;
#else
    pid_t pid;
    int stdin_fd;
    int stdout_fd;
#endif
} copilot_process;

static void set_error(char *errbuf, int errlen, const char *what, long code) {
    if (errbuf == NULL || errlen <= 0) return;
    memset(errbuf, ' ', (size_t)errlen);
    char text[512];
    int n = snprintf(text, sizeof text, "%s (error %ld)", what, code);
    if (n < 0) return;
    if (n > errlen) n = errlen;
    memcpy(errbuf, text, (size_t)n);
}

/* Copies the NUL-separated argument list into one block and returns argv pointing into it. */
static char **split_args(const char *args, int args_len, char **block_out) {
    int argc = 0;
    for (int i = 0; i < args_len; i++) {
        if (args[i] == '\0') argc++;
    }
    if (argc == 0) return NULL;
    char *block = (char *)malloc((size_t)args_len + 1);
    char **argv = (char **)calloc((size_t)argc + 1, sizeof(char *));
    if (block == NULL || argv == NULL) {
        free(block);
        free(argv);
        return NULL;
    }
    memcpy(block, args, (size_t)args_len);
    block[args_len] = '\0';
    int k = 0;
    int start = 0;
    for (int i = 0; i < args_len; i++) {
        if (block[i] == '\0') {
            argv[k++] = block + start;
            start = i + 1;
        }
    }
    argv[argc] = NULL;
    *block_out = block;
    return argv;
}

#ifdef _WIN32

static wchar_t *to_wide(const char *text, int len) {
    int n = MultiByteToWideChar(CP_UTF8, 0, text, len, NULL, 0);
    wchar_t *wide = (wchar_t *)calloc((size_t)n + 1, sizeof(wchar_t));
    if (wide == NULL) return NULL;
    if (n > 0) MultiByteToWideChar(CP_UTF8, 0, text, len, wide, n);
    wide[n] = L'\0';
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
static int append_quoted(wbuf *b, const wchar_t *arg) {
    if (b->len > 0 && wbuf_put(b, L' ', 1) != 0) return -1;
    if (*arg != L'\0' && wcspbrk(arg, L" \t\n\v\"") == NULL) {
        for (const wchar_t *p = arg; *p; p++) {
            if (wbuf_put(b, *p, 1) != 0) return -1;
        }
        return 0;
    }
    if (wbuf_put(b, L'"', 1) != 0) return -1;
    for (const wchar_t *p = arg;; p++) {
        size_t backslashes = 0;
        while (*p == L'\\') {
            p++;
            backslashes++;
        }
        if (*p == L'\0') {
            if (wbuf_put(b, L'\\', backslashes * 2) != 0) return -1;
            break;
        }
        if (*p == L'"') {
            if (wbuf_put(b, L'\\', backslashes * 2 + 1) != 0) return -1;
        } else if (backslashes > 0) {
            if (wbuf_put(b, L'\\', backslashes) != 0) return -1;
        }
        if (wbuf_put(b, *p, 1) != 0) return -1;
    }
    return wbuf_put(b, L'"', 1);
}

intptr_t copilot_process_spawn(const char *args, int args_len, const char *cwd, int cwd_len,
                               char *errbuf, int errlen) {
    char *block = NULL;
    char **argv = split_args(args, args_len, &block);
    if (argv == NULL) {
        set_error(errbuf, errlen, "No command to start", 0);
        return 0;
    }
    wbuf cmd = {0};
    for (int i = 0; argv[i] != NULL; i++) {
        wchar_t *wide = to_wide(argv[i], -1);
        int failed = wide == NULL || append_quoted(&cmd, wide) != 0;
        free(wide);
        if (failed) {
            free(cmd.text);
            free(argv);
            free(block);
            set_error(errbuf, errlen, "Out of memory building the command line", 0);
            return 0;
        }
    }
    free(argv);
    free(block);

    wchar_t *wcwd = NULL;
    if (cwd != NULL && cwd_len > 0) wcwd = to_wide(cwd, cwd_len);

    SECURITY_ATTRIBUTES sa;
    sa.nLength = sizeof sa;
    sa.lpSecurityDescriptor = NULL;
    sa.bInheritHandle = TRUE;
    HANDLE in_read = NULL, in_write = NULL, out_read = NULL, out_write = NULL;
    if (!CreatePipe(&in_read, &in_write, &sa, 0) || !CreatePipe(&out_read, &out_write, &sa, 0)) {
        set_error(errbuf, errlen, "Could not create the CLI pipes", (long)GetLastError());
        if (in_read) CloseHandle(in_read);
        if (in_write) CloseHandle(in_write);
        free(cmd.text);
        free(wcwd);
        return 0;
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
    BOOL ok = CreateProcessW(NULL, cmd.text, NULL, NULL, TRUE, CREATE_NO_WINDOW, NULL, wcwd, &si, &pi);
    DWORD spawn_error = ok ? 0 : GetLastError();
    CloseHandle(in_read);
    CloseHandle(out_write);
    free(cmd.text);
    free(wcwd);
    if (!ok) {
        CloseHandle(in_write);
        CloseHandle(out_read);
        set_error(errbuf, errlen, "Could not start the Copilot CLI", (long)spawn_error);
        return 0;
    }
    CloseHandle(pi.hThread);

    copilot_process *p = (copilot_process *)calloc(1, sizeof *p);
    if (p == NULL) {
        TerminateProcess(pi.hProcess, 1);
        CloseHandle(pi.hProcess);
        CloseHandle(in_write);
        CloseHandle(out_read);
        set_error(errbuf, errlen, "Out of memory", 0);
        return 0;
    }
    p->process = pi.hProcess;
    p->stdin_write = in_write;
    p->stdout_read = out_read;
    return (intptr_t)p;
}

int copilot_process_write(intptr_t handle, const char *buf, int len) {
    copilot_process *p = (copilot_process *)handle;
    if (p == NULL || p->stdin_write == NULL) return -1;
    while (len > 0) {
        DWORD written = 0;
        if (!WriteFile(p->stdin_write, buf, (DWORD)len, &written, NULL)) return -1;
        buf += written;
        len -= (int)written;
    }
    return 0;
}

int copilot_process_read(intptr_t handle, char *buf, int cap, int timeout_ms) {
    copilot_process *p = (copilot_process *)handle;
    if (p == NULL || p->stdout_read == NULL || cap <= 0) return -1;
    ULONGLONG start = GetTickCount64();
    for (;;) {
        DWORD available = 0;
        if (!PeekNamedPipe(p->stdout_read, NULL, 0, NULL, &available, NULL)) return -1;
        if (available > 0) {
            DWORD got = 0;
            DWORD want = available < (DWORD)cap ? available : (DWORD)cap;
            if (!ReadFile(p->stdout_read, buf, want, &got, NULL) || got == 0) return -1;
            return (int)got;
        }
        if (timeout_ms >= 0 && GetTickCount64() - start >= (ULONGLONG)timeout_ms) return 0;
        Sleep(2);
    }
}

void copilot_process_close(intptr_t handle, int timeout_ms) {
    copilot_process *p = (copilot_process *)handle;
    if (p == NULL) return;
    if (p->stdin_write != NULL) CloseHandle(p->stdin_write);
    if (WaitForSingleObject(p->process, timeout_ms < 0 ? INFINITE : (DWORD)timeout_ms) != WAIT_OBJECT_0) {
        TerminateProcess(p->process, 1);
        WaitForSingleObject(p->process, 5000);
    }
    if (p->stdout_read != NULL) CloseHandle(p->stdout_read);
    CloseHandle(p->process);
    free(p);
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

intptr_t copilot_process_spawn(const char *args, int args_len, const char *cwd, int cwd_len,
                               char *errbuf, int errlen) {
    char *block = NULL;
    char **argv = split_args(args, args_len, &block);
    if (argv == NULL) {
        set_error(errbuf, errlen, "No command to start", 0);
        return 0;
    }
    char *dir = NULL;
    if (cwd != NULL && cwd_len > 0) {
        dir = (char *)malloc((size_t)cwd_len + 1);
        if (dir != NULL) {
            memcpy(dir, cwd, (size_t)cwd_len);
            dir[cwd_len] = '\0';
        }
    }

    /* A write to a CLI that already exited must fail with EPIPE, not kill the host. */
    struct sigaction current;
    if (sigaction(SIGPIPE, NULL, &current) == 0 && current.sa_handler == SIG_DFL) {
        signal(SIGPIPE, SIG_IGN);
    }

    int in_pipe[2] = {-1, -1}, out_pipe[2] = {-1, -1}, err_pipe[2] = {-1, -1};
    if (pipe(in_pipe) != 0 || pipe(out_pipe) != 0 || pipe(err_pipe) != 0) {
        set_error(errbuf, errlen, "Could not create the CLI pipes", (long)errno);
        for (int i = 0; i < 2; i++) {
            if (in_pipe[i] >= 0) close(in_pipe[i]);
            if (out_pipe[i] >= 0) close(out_pipe[i]);
            if (err_pipe[i] >= 0) close(err_pipe[i]);
        }
        free(dir);
        free(argv);
        free(block);
        return 0;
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
    free(dir);
    free(argv);
    free(block);
    if (pid < 0) {
        close(in_pipe[1]);
        close(out_pipe[0]);
        close(err_pipe[0]);
        set_error(errbuf, errlen, "Could not fork the Copilot CLI process", (long)fork_errno);
        return 0;
    }

    int failure[2] = {0, 0};
    ssize_t got;
    do {
        got = read(err_pipe[0], failure, sizeof failure);
    } while (got < 0 && errno == EINTR);
    close(err_pipe[0]);
    if (got == (ssize_t)sizeof failure) {
        int status;
        waitpid(pid, &status, 0);
        close(in_pipe[1]);
        close(out_pipe[0]);
        set_error(errbuf, errlen,
                  failure[0] == 1 ? "Could not enter the CLI working directory"
                                  : "Could not start the Copilot CLI",
                  (long)failure[1]);
        return 0;
    }

    copilot_process *p = (copilot_process *)calloc(1, sizeof *p);
    if (p == NULL) {
        kill(pid, SIGKILL);
        waitpid(pid, NULL, 0);
        close(in_pipe[1]);
        close(out_pipe[0]);
        set_error(errbuf, errlen, "Out of memory", 0);
        return 0;
    }
    p->pid = pid;
    p->stdin_fd = in_pipe[1];
    p->stdout_fd = out_pipe[0];
    return (intptr_t)p;
}

int copilot_process_write(intptr_t handle, const char *buf, int len) {
    copilot_process *p = (copilot_process *)handle;
    if (p == NULL || p->stdin_fd < 0) return -1;
    while (len > 0) {
        ssize_t written = write(p->stdin_fd, buf, (size_t)len);
        if (written < 0) {
            if (errno == EINTR) continue;
            return -1;
        }
        buf += written;
        len -= (int)written;
    }
    return 0;
}

int copilot_process_read(intptr_t handle, char *buf, int cap, int timeout_ms) {
    copilot_process *p = (copilot_process *)handle;
    if (p == NULL || p->stdout_fd < 0 || cap <= 0) return -1;
    struct pollfd pfd;
    pfd.fd = p->stdout_fd;
    pfd.events = POLLIN;
    pfd.revents = 0;
    int ready;
    do {
        ready = poll(&pfd, 1, timeout_ms < 0 ? -1 : timeout_ms);
    } while (ready < 0 && errno == EINTR);
    if (ready == 0) return 0;
    if (ready < 0) return -1;
    ssize_t got;
    do {
        got = read(p->stdout_fd, buf, (size_t)cap);
    } while (got < 0 && errno == EINTR);
    return got > 0 ? (int)got : -1;
}

static int wait_exit(pid_t pid, int timeout_ms) {
    struct timespec pause = {0, 10 * 1000 * 1000};
    for (int waited = 0;; waited += 10) {
        int status;
        pid_t done = waitpid(pid, &status, WNOHANG);
        if (done == pid || (done < 0 && errno != EINTR)) return 1;
        if (timeout_ms >= 0 && waited >= timeout_ms) return 0;
        nanosleep(&pause, NULL);
    }
}

void copilot_process_close(intptr_t handle, int timeout_ms) {
    copilot_process *p = (copilot_process *)handle;
    if (p == NULL) return;
    if (p->stdin_fd >= 0) close(p->stdin_fd);
    if (!wait_exit(p->pid, timeout_ms)) {
        kill(p->pid, SIGTERM);
        if (!wait_exit(p->pid, 2000)) {
            kill(p->pid, SIGKILL);
            waitpid(p->pid, NULL, 0);
        }
    }
    if (p->stdout_fd >= 0) close(p->stdout_fd);
    free(p);
}

#endif
