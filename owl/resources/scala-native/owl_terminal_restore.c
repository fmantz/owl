// Created by Claude Code
// Checked by Florian Mantz
// note: not completely understood, but does not seem to make any harm
//
// The signal handlers of owl: the last way back to a usable terminal, for the deaths that skip the `finally` of
// TerminalSession.run: a runtime that calls exit, e.g. when the heap is full, and the crash signals; and the handlers of
// SIGWINCH, SIGTSTP, SIGCONT and the signals that ask to end the process. This is C because a handler can run in the
// middle of a garbage collection: Scala code would then stop at the collector's safepoint, and owl would hang with the
// terminal still raw. The handlers that don't end the process only set flags, which Scala reads.

// Scala Native compiles C as plain C11, which hides struct sigaction
#define _XOPEN_SOURCE 700

#include <errno.h>
#include <signal.h>
#include <stdatomic.h>
#include <stddef.h>
#include <stdlib.h>
#include <termios.h>
#include <unistd.h>

// Copies, not pointers to the heap: printing the stack trace of a fault overruns the runtime's signal stack, a malloc
// block, and overwrites what lies below it.
static struct termios saved;
static int have_saved;
// Resets attributes, shows the cursor, ends bracketed paste and leaves the alternate screen.
static const char restore_sequence[] = "\033[0m\033[?25h\033[?2004l\033[?1049l";
// Enters the alternate screen, hides the cursor and starts bracketed paste, as the terminal session does.
static const char enter_sequence[] = "\033[?1049h\033[?25l\033[?2004h";
static atomic_int armed;
static struct sigaction runtime_segv;

static atomic_int resize_received;
static atomic_int termination_received;
static atomic_int resume_received;
// True from a SIGTSTP until the SIGCONT after it, and the terminal settings of standard input when the SIGTSTP came,
// e.g. raw mode.
static atomic_int stopped;
static struct termios current;

static void owl_write(const char *bytes, size_t length) {
    ssize_t written = write(1, bytes, length);
    (void)written;
}

// Only once, as another thread can crash at the same time, and only while a terminal session runs: leaving the
// alternate screen again after the session has ended would move the cursor.
static void owl_restore_terminal(void) {
    if (atomic_exchange(&armed, 0)) {
        if (have_saved) tcsetattr(0, TCSANOW, &saved);
        owl_write(restore_sequence, sizeof(restore_sequence) - 1);
    }
}

// The handler is reset and the signal blocked while this runs, so the signal ends the process once this returns.
static void owl_crash_handler(int sig) {
    owl_restore_terminal();
    raise(sig);
}

// The runtime needs SIGSEGV: a stop for the collector and a stack that grows both fault on a PROT_NONE page, which
// gives SEGV_ACCERR, and go on after its handler. Any other SIGSEGV is the end, and the runtime's handler can die
// itself while it prints the stack trace, so restore before it runs. An SEGV_ACCERR that is a real fault mostly ends in
// its exit or abort.
static void owl_segv_handler(int sig, siginfo_t *info, void *context) {
    if (info->si_code != SEGV_ACCERR) owl_restore_terminal();
    runtime_segv.sa_sigaction(sig, info, context);
}

// Saves the terminal settings of standard input, unless it is no terminal. Call it before owl_restore_arm and the other
// installs; calling it again is fine, and keeps the settings saved first.
void owl_restore_install(void) {
    static const int crashes[] = {SIGABRT, SIGBUS, SIGFPE, SIGILL, SIGSYS, SIGTRAP};
    static int installed;
    if (!have_saved && tcgetattr(0, &saved) == 0) have_saved = 1;
    if (!installed) {
        installed = 1;
        atexit(owl_restore_terminal);
        struct sigaction action = {0};
        action.sa_handler = owl_crash_handler;
        // on the alternate stack the runtime gives each thread, as the thread's own stack may be what is broken
        action.sa_flags = SA_RESETHAND | SA_ONSTACK;
        sigemptyset(&action.sa_mask);
        for (size_t i = 0; i < sizeof(crashes) / sizeof(crashes[0]); i++) sigaction(crashes[i], &action, NULL);
        // only if the runtime's handler is there to chain to; it takes siginfo, and keeps its flags and blocked signals
        if (sigaction(SIGSEGV, NULL, &runtime_segv) == 0 && (runtime_segv.sa_flags & SA_SIGINFO)) {
            action = runtime_segv;
            action.sa_sigaction = owl_segv_handler;
            sigaction(SIGSEGV, &action, NULL);
        }
    }
}

void owl_restore_arm(int on) { atomic_store(&armed, on); }

// SA_RESTART, so a signal can't break a read of the input thread.
static void owl_handle(int sig, void (*handler)(int)) {
    struct sigaction action = {0};
    action.sa_handler = handler;
    action.sa_flags = SA_RESTART;
    sigemptyset(&action.sa_mask);
    sigaction(sig, &action, NULL);
}

static void owl_resize_handler(int sig) {
    (void)sig;
    atomic_store(&resize_received, 1);
}

void owl_resize_install(void) {
    atomic_store(&resize_received, 0);
    owl_handle(SIGWINCH, owl_resize_handler);
}

int owl_take_resize(void) { return atomic_exchange(&resize_received, 0); }

// The first signal only asks the event loop to quit. A second one restores the terminal and ends the process with the
// signal's default action: the signal is blocked while this runs, so the `raise` takes effect once this returns.
static void owl_termination_handler(int sig) {
    int expected = 0;
    if (!atomic_compare_exchange_strong(&termination_received, &expected, sig)) {
        if (have_saved) tcsetattr(0, TCSANOW, &saved);
        owl_write(restore_sequence, sizeof(restore_sequence) - 1);
        owl_handle(sig, SIG_DFL);
        raise(sig);
    }
}

void owl_termination_install(const int *signals, size_t count) {
    atomic_store(&termination_received, 0);
    for (size_t i = 0; i < count; i++) owl_handle(signals[i], owl_termination_handler);
}

int owl_termination_signal(void) { return atomic_load(&termination_received); }

// SIGTSTP is blocked while this runs, so the `raise` stops the process only once this returns.
static void owl_stop_handler(int sig) {
    (void)sig;
    int saved_errno = errno;
    if (have_saved && tcgetattr(0, &current) == 0) {
        atomic_store(&stopped, 1);
        tcsetattr(0, TCSANOW, &saved);
        owl_write(restore_sequence, sizeof(restore_sequence) - 1);
    }
    owl_handle(SIGTSTP, SIG_DFL);
    raise(SIGTSTP);
    errno = saved_errno;
}

static void owl_cont_handler(int sig) {
    (void)sig;
    int saved_errno = errno;
    if (atomic_exchange(&stopped, 0)) {
        tcsetattr(0, TCSANOW, &current);
        owl_write(enter_sequence, sizeof(enter_sequence) - 1);
    }
    owl_handle(SIGTSTP, owl_stop_handler);
    atomic_store(&resume_received, 1);
    errno = saved_errno;
}

void owl_stop_install(void) {
    atomic_store(&resume_received, 0);
    atomic_store(&stopped, 0);
    owl_handle(SIGCONT, owl_cont_handler);
    owl_handle(SIGTSTP, owl_stop_handler);
}

int owl_take_resume(void) { return atomic_exchange(&resume_received, 0); }
