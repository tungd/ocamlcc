#include "arc.h"

#include <dispatch/dispatch.h>
#include <pthread.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static qos_class_t queue_qos(int64_t qos)
{
    switch (qos >> 1) {
    case 0: return QOS_CLASS_USER_INTERACTIVE;
    case 1: return QOS_CLASS_USER_INITIATED;
    case 2: return QOS_CLASS_UTILITY;
    case 3: return QOS_CLASS_BACKGROUND;
    default: abort();
    }
}

static int64_t box_queue(dispatch_queue_t queue)
{
    return ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN, (uint64_t)(uintptr_t)queue);
}

static dispatch_queue_t queue_value(int64_t value)
{
    return *(dispatch_queue_t *)(uintptr_t)value;
}

int64_t ocaml_dispatch_get_main_queue(int64_t unit)
{
    (void)unit;
    return box_queue(dispatch_get_main_queue());
}

int64_t ocaml_dispatch_get_global_queue(int64_t qos)
{
    return box_queue(dispatch_get_global_queue(queue_qos(qos), 0));
}

int64_t ocaml_dispatch_queue_create(int64_t label, int64_t concurrent, int64_t qos)
{
    const char *bytes = (const char *)(uintptr_t)label;
    const ArcHeader *header = (const ArcHeader *)bytes - 1;
    size_t length = atomic_load_explicit(&header->reserved, memory_order_relaxed);
    char *name = strndup(bytes, length);
    if (name == NULL)
        abort();
    dispatch_queue_attr_t type =
        concurrent == 3 ? DISPATCH_QUEUE_CONCURRENT : DISPATCH_QUEUE_SERIAL;
    dispatch_queue_attr_t attr = dispatch_queue_attr_make_with_qos_class(type, queue_qos(qos), 0);
    dispatch_queue_t queue = dispatch_queue_create(name, attr);
    free(name);
    return box_queue(queue);
}

int64_t ocaml_dispatch_queue_release(int64_t value)
{
    dispatch_release(queue_value(value));
    return 1;
}

/* The caller owns the mutator gate and keeps the closure alive. */
static void invoke_callback(int64_t closure, int64_t argument)
{
    int64_t result = ocamlcc_apply1(closure, argument);
    int64_t exception = ocamlcc_get_exn();
    if (exception != 0) {
        char message[256];
        ocamlcc_set_exn(0);
        ocamlcc_format_exn(exception, message, sizeof message);
        fprintf(stderr, "Dispatch callback: %s\n", message);
        arc_release_val(exception);
    } else {
        arc_release_val(result);
    }
}

static void run_callback(void *context)
{
    int64_t closure = (int64_t)(uintptr_t)context;
    int entered = arc_mutator_enter();
    invoke_callback(closure, 1);
    arc_release_val(closure);
    arc_mutator_leave(entered);
}

int64_t ocaml_dispatch_async(int64_t queue, int64_t closure)
{
    arc_retain_val(closure);
    dispatch_async_f(queue_value(queue), (void *)(uintptr_t)closure, run_callback);
    return 1;
}

int64_t ocaml_dispatch_after(int64_t queue, int64_t delay, int64_t closure)
{
    int64_t nanoseconds = *(const int64_t *)(uintptr_t)delay;
    arc_retain_val(closure);
    dispatch_after_f(dispatch_time(DISPATCH_TIME_NOW, nanoseconds),
                     queue_value(queue), (void *)(uintptr_t)closure, run_callback);
    return 1;
}

static pthread_mutex_t signals_lock = PTHREAD_MUTEX_INITIALIZER;

struct signal_watch {
    size_t count;
    struct sigaction previous;
};

static struct signal_watch signals[NSIG];

static bool acquire_signal(int signal)
{
    bool acquired = true;
    pthread_mutex_lock(&signals_lock);
    struct signal_watch *watch = &signals[signal];
    if (watch->count == 0) {
        struct sigaction ignore = { .sa_handler = SIG_IGN };
        sigemptyset(&ignore.sa_mask);
        acquired = sigaction(signal, &ignore, &watch->previous) == 0;
    }
    if (acquired)
        watch->count++;
    pthread_mutex_unlock(&signals_lock);
    return acquired;
}

static void release_signal(int signal)
{
    pthread_mutex_lock(&signals_lock);
    struct signal_watch *watch = &signals[signal];
    if (--watch->count == 0) {
        struct sigaction current;
        if (sigaction(signal, NULL, &current) == 0 && current.sa_handler == SIG_IGN)
            (void)sigaction(signal, &watch->previous, NULL);
    }
    pthread_mutex_unlock(&signals_lock);
}

struct source {
    dispatch_source_t native;
    pthread_mutex_t lock;
    bool suspended;
    bool cancelled;
    bool one_shot;
    int signal;
    int64_t event;
    int64_t on_cancel;
};

static struct source *source_value(int64_t value)
{
    return *(struct source **)(uintptr_t)value;
}

static void cancel_source(struct source *source)
{
    pthread_mutex_lock(&source->lock);
    if (!source->cancelled) {
        source->cancelled = true;
        dispatch_source_cancel(source->native);
        if (source->suspended) {
            source->suspended = false;
            dispatch_resume(source->native);
        }
    }
    pthread_mutex_unlock(&source->lock);
}

static void source_event(void *context)
{
    struct source *source = context;
    uint64_t data = dispatch_source_get_data(source->native);
    if (data > INT64_MAX >> 1)
        data = INT64_MAX >> 1;
    int entered = arc_mutator_enter();
    invoke_callback(source->event, (int64_t)((data << 1) | 1));
    arc_mutator_leave(entered);
    if (source->one_shot)
        cancel_source(source);
}

static void source_cancelled(void *context)
{
    struct source *source = context;
    if (source->signal != 0)
        release_signal(source->signal);
    int entered = arc_mutator_enter();
    arc_release_val(source->event);
    invoke_callback(source->on_cancel, 1);
    arc_release_val(source->on_cancel);
    arc_mutator_leave(entered);
}

static void source_disposed(void *context)
{
    struct source *source = context;
    pthread_mutex_destroy(&source->lock);
    free(source);
}

static int64_t activate_source(dispatch_source_t native, bool one_shot, int signal,
                               int64_t event, int64_t on_cancel)
{
    struct source *source = calloc(1, sizeof *source);
    if (source == NULL || pthread_mutex_init(&source->lock, NULL) != 0)
        abort();
    source->native = native;
    source->one_shot = one_shot;
    source->signal = signal;
    source->event = event;
    source->on_cancel = on_cancel;
    arc_retain_val(event);
    arc_retain_val(on_cancel);

    dispatch_set_context(native, source);
    dispatch_source_set_event_handler_f(native, source_event);
    dispatch_source_set_cancel_handler_f(native, source_cancelled);
    dispatch_set_finalizer_f(native, source_disposed);
    dispatch_activate(native);
    return ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN, (uint64_t)(uintptr_t)source);
}

static int64_t source_option(dispatch_source_t native, int signal,
                             int64_t event, int64_t on_cancel)
{
    int64_t *some = arc_alloc(0, 1, sizeof *some);
    *some = activate_source(native, false, signal, event, on_cancel);
    return (int64_t)(uintptr_t)some;
}

int64_t ocaml_dispatch_fd(int64_t queue, int64_t fd, int64_t writable,
                          int64_t event, int64_t on_cancel)
{
    int64_t descriptor = fd >> 1;
    if (descriptor < 0)
        return 1;
    dispatch_source_type_t type =
        writable == 3 ? DISPATCH_SOURCE_TYPE_WRITE : DISPATCH_SOURCE_TYPE_READ;
    dispatch_source_t native =
        dispatch_source_create(type, (uintptr_t)descriptor, 0, queue_value(queue));
    if (native == NULL)
        return 1;
    return source_option(native, 0, event, on_cancel);
}

int64_t ocaml_dispatch_signal(int64_t queue, int64_t number,
                              int64_t event, int64_t on_cancel)
{
    int64_t signal = number >> 1;
    if (signal <= 0 || signal >= NSIG || !acquire_signal((int)signal))
        return 1;
    dispatch_source_t native = dispatch_source_create(
        DISPATCH_SOURCE_TYPE_SIGNAL, (uintptr_t)signal, 0, queue_value(queue));
    if (native == NULL) {
        release_signal((int)signal);
        return 1;
    }
    return source_option(native, (int)signal, event, on_cancel);
}

int64_t ocaml_dispatch_timer(int64_t queue, int64_t interval, int64_t leeway,
                             int64_t repeat, int64_t event, int64_t on_cancel)
{
    dispatch_source_t native =
        dispatch_source_create(DISPATCH_SOURCE_TYPE_TIMER, 0, 0, queue_value(queue));
    if (native == NULL)
        abort();
    int64_t ns = *(const int64_t *)(uintptr_t)interval;
    uint64_t tolerance = *(const int64_t *)(uintptr_t)leeway;
    bool one_shot = repeat == 1;
    dispatch_source_set_timer(native, dispatch_time(DISPATCH_TIME_NOW, ns),
                              one_shot ? DISPATCH_TIME_FOREVER : (uint64_t)ns,
                              tolerance);
    return activate_source(native, one_shot, 0, event, on_cancel);
}

int64_t ocaml_dispatch_timer_bytecode(int64_t *arguments, int argc)
{
    (void)argc;
    return ocaml_dispatch_timer(arguments[0], arguments[1], arguments[2],
                                arguments[3], arguments[4], arguments[5]);
}

int64_t ocaml_dispatch_source_cancel(int64_t value)
{
    cancel_source(source_value(value));
    return 1;
}

int64_t ocaml_dispatch_source_suspend(int64_t value)
{
    struct source *source = source_value(value);
    pthread_mutex_lock(&source->lock);
    if (!source->cancelled && !source->suspended) {
        dispatch_suspend(source->native);
        source->suspended = true;
    }
    pthread_mutex_unlock(&source->lock);
    return 1;
}

int64_t ocaml_dispatch_source_resume(int64_t value)
{
    struct source *source = source_value(value);
    pthread_mutex_lock(&source->lock);
    if (!source->cancelled && source->suspended) {
        dispatch_resume(source->native);
        source->suspended = false;
    }
    pthread_mutex_unlock(&source->lock);
    return 1;
}

int64_t ocaml_dispatch_source_release(int64_t value)
{
    struct source *source = source_value(value);
    cancel_source(source);
    dispatch_release(source->native);
    return 1;
}

_Noreturn int64_t ocaml_dispatch_main(int64_t unit)
{
    (void)unit;
    /* The call never returns to an outer OCaml entry frame. Ensure that
       the departing thread no longer contributes an active ARC mutator. */
    (void)arc_mutator_enter();
    arc_mutator_leave(1);
    dispatch_main();
}
