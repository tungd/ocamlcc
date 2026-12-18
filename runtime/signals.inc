/* The POSIX handler only records delivery. Generated polls dispatch callbacks
 * on the initial thread through the normal ARC exception cleanup path. */
#include <limits.h>
#include <signal.h>

static pthread_t initial_thread;
static pthread_once_t initial_thread_once = PTHREAD_ONCE_INIT;

static void record_initial_thread(void)
{
    initial_thread = pthread_self();
}

/* Indices are the negated Sys.sig* constants. Zero means unavailable. */
static const int native_signals[] = {
    0, SIGABRT, SIGALRM, SIGFPE, SIGHUP, SIGILL, SIGINT, SIGKILL,
    SIGPIPE, SIGQUIT, SIGSEGV, SIGTERM, SIGUSR1, SIGUSR2, SIGCHLD,
    SIGCONT, SIGSTOP, SIGTSTP, SIGTTIN, SIGTTOU, SIGVTALRM, SIGPROF, SIGBUS,
#ifdef SIGPOLL
    SIGPOLL,
#else
    0,
#endif
    SIGSYS, SIGTRAP, SIGURG, SIGXCPU, SIGXFSZ, SIGIO, SIGWINCH
};

static int signal_to_native(int64_t signal)
{
    if (signal >= 0)
        return signal <= INT_MAX ? (int)signal : -1;
    if (-signal >= (int64_t)(sizeof native_signals / sizeof native_signals[0]))
        return -1;
    int native = native_signals[-signal];
    return native != 0 ? native : -1;
}

static int signal_from_native(int signal)
{
    for (size_t i = 1; i < sizeof native_signals / sizeof native_signals[0]; i++) {
        if (native_signals[i] == signal)
            return -(int)i;
    }
    return signal;
}


int64_t caml_sys_convert_signal_number(int64_t signo)
{
    return tag_int(signal_to_native(signo >> 1));
}

int64_t caml_sys_rev_convert_signal_number(int64_t signo)
{
    int64_t number = signo >> 1;
    return number > INT_MAX ? signo : tag_int(signal_from_native((int)number));
}

#ifndef OCAMLCC_FREESTANDING
_Static_assert(__atomic_always_lock_free(sizeof(uint64_t), 0) &&
               ATOMIC_CHAR_LOCK_FREE == 2, "signal flags must be lock-free");
static _Atomic unsigned char pending[NSIG];
static pthread_mutex_t handler_lock = PTHREAD_MUTEX_INITIALIZER;
static int64_t handlers[NSIG];
static int dispatching;
DEFINE_IMMORTAL_STR(bad_signal, "Sys.signal: unavailable signal");

static void record_signal(int signo)
{
    atomic_store_explicit(&pending[signo], 1, memory_order_relaxed);
    atomic_fetch_or_explicit(&ocamlcc_poll_pending, OCAMLCC_POLL_SIGNAL_BIT,
                             memory_order_release);
}

int64_t caml_install_signal_handler(int64_t number, int64_t behavior)
{
    int signo = signal_to_native(number >> 1);
    if (signo <= 0 || signo >= NSIG) {
        raise_invalid_arg_imm(bad_signal.str);
        return 1;
    }

    pthread_once(&initial_thread_once, record_initial_thread);
    struct sigaction action = {0}, previous;
    sigemptyset(&action.sa_mask);
    action.sa_handler = behavior == 1 ? SIG_DFL : behavior == 3 ? SIG_IGN : record_signal;
    pthread_mutex_lock(&handler_lock);
    if (sigaction(signo, &action, &previous) != 0) {
        pthread_mutex_unlock(&handler_lock);
        raise_invalid_arg_imm(bad_signal.str);
        return 1;
    }
    int64_t old = handlers[signo];
    arc_retain_val(behavior);
    handlers[signo] = behavior;
    if (behavior & 1)
        atomic_store_explicit(&pending[signo], 0, memory_order_relaxed);
    pthread_mutex_unlock(&handler_lock);
    /* Transfer the registry's previous owner to the OCaml result. */
    if (previous.sa_handler == record_signal && old != 0)
        return old;
    if (old != 0)
        arc_release_val(old);
    return previous.sa_handler == SIG_IGN ? 3 : 1;
}

void ocamlcc_dispatch_signals(void)
{
    if (!pthread_equal(pthread_self(), initial_thread) || dispatching)
        return;
    dispatching = 1;
    atomic_fetch_and_explicit(&ocamlcc_poll_pending, ~OCAMLCC_POLL_SIGNAL_BIT,
                              memory_order_acq_rel);
    for (int i = 1; i < NSIG; i++) {
        if (!atomic_exchange_explicit(&pending[i], 0, memory_order_relaxed))
            continue;
        pthread_mutex_lock(&handler_lock);
        int64_t behavior = handlers[i];
        int64_t callback = 0;
        if (behavior != 0 && !(behavior & 1)) {
            callback = *(int64_t *)(uintptr_t)behavior;
            arc_retain_val(callback);
        }
        pthread_mutex_unlock(&handler_lock);
        if (callback == 0)
            continue;
        int64_t result = ocamlcc_apply1_raw(callback, tag_int(signal_from_native(i)));
        arc_release_val(result);
        if (ocamlcc_get_exn() != 0) {
            /* Unvisited signals must remain visible at the next poll. */
            atomic_fetch_or_explicit(&ocamlcc_poll_pending, OCAMLCC_POLL_SIGNAL_BIT,
                                     memory_order_release);
            break;
        }
    }
    dispatching = 0;
}
#else
void ocamlcc_dispatch_signals(void) {}
#endif
