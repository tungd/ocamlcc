#ifdef OCAMLCC_DISPATCH_STOCK
#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/printexc.h>
#include <caml/threads.h>

typedef value ml_value;
extern int caml_convert_signal_number(int number);
#else
#include "arc.h"

typedef int64_t ml_value;
extern ml_value arc_unix_signal_number(ml_value number);
#endif

#include <dispatch/dispatch.h>
#include <pthread.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

static ml_value box_pointer(void *pointer)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    static struct custom_operations ops = { .identifier = "ocamlcc.dispatch" };
    ml_value box = caml_alloc_custom(&ops, sizeof pointer, 0, 1);
    *(void **)Data_custom_val(box) = pointer;
    return box;
#else
    return ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN, (uint64_t)(uintptr_t)pointer);
#endif
}

static void *pointer_value(ml_value box)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    return *(void **)Data_custom_val(box);
#else
    return *(void **)(uintptr_t)box;
#endif
}

static char *copy_label(ml_value label)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    return strndup(String_val(label), caml_string_length(label));
#else
    const char *bytes = (const char *)(uintptr_t)label;
    const ArcHeader *header = (const ArcHeader *)bytes - 1;
    size_t length = atomic_load_explicit(&header->reserved, memory_order_relaxed);
    return strndup(bytes, length);
#endif
}

static int64_t boxed_int64(ml_value box)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    return Int64_val(box);
#else
    return *(const int64_t *)(uintptr_t)box;
#endif
}

static int64_t immediate(ml_value value)
{
    return (int64_t)value >> 1;
}

static int signal_number(ml_value number)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    return caml_convert_signal_number((int)immediate(number));
#else
    return (int)immediate(arc_unix_signal_number(number));
#endif
}

static int enter_callback(void)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    int registered = caml_c_thread_register();
    caml_acquire_runtime_system();
    return registered;
#else
    return arc_mutator_enter();
#endif
}

static void leave_callback(int entered)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    caml_release_runtime_system();
    if (entered)
        caml_c_thread_unregister();
#else
    arc_mutator_leave(entered);
#endif
}

static void keep_callback(ml_value *slot, ml_value callback)
{
    *slot = callback;
#ifdef OCAMLCC_DISPATCH_STOCK
    caml_register_generational_global_root(slot);
#else
    /* The queue can run it on another thread. */
    arc_threads_begin();
    arc_retain_val(callback);
#endif
}

static void drop_callback(ml_value *slot)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    caml_remove_generational_global_root(slot);
#else
    arc_release_val(*slot);
#endif
}

static qos_class_t queue_qos(ml_value qos)
{
    switch (immediate(qos)) {
    case 0: return QOS_CLASS_USER_INTERACTIVE;
    case 1: return QOS_CLASS_USER_INITIATED;
    case 2: return QOS_CLASS_UTILITY;
    case 3: return QOS_CLASS_BACKGROUND;
    default: abort();
    }
}

static dispatch_queue_t queue_value(ml_value value)
{
    return pointer_value(value);
}

ml_value ocaml_dispatch_get_main_queue(ml_value unit)
{
    (void)unit;
    return box_pointer(dispatch_get_main_queue());
}

ml_value ocaml_dispatch_get_global_queue(ml_value qos)
{
    return box_pointer(dispatch_get_global_queue(queue_qos(qos), 0));
}

ml_value ocaml_dispatch_queue_create(ml_value label, ml_value concurrent, ml_value qos)
{
    char *name = copy_label(label);
    if (name == NULL)
        abort();
    dispatch_queue_attr_t type =
        concurrent == 3 ? DISPATCH_QUEUE_CONCURRENT : DISPATCH_QUEUE_SERIAL;
    dispatch_queue_attr_t attr = dispatch_queue_attr_make_with_qos_class(type, queue_qos(qos), 0);
    dispatch_queue_t queue = dispatch_queue_create(name, attr);
    free(name);
    return box_pointer(queue);
}

ml_value ocaml_dispatch_queue_release(ml_value value)
{
    dispatch_release(queue_value(value));
    return 1;
}

/* The caller owns the runtime gate and keeps the closure alive. */
static void invoke_callback(ml_value closure, ml_value argument)
{
#ifdef OCAMLCC_DISPATCH_STOCK
    ml_value result = caml_callback_exn(closure, argument);
    if (Is_exception_result(result)) {
        char *message = caml_format_exception(Extract_exception(result));
        fprintf(stderr, "Dispatch callback: %s\n", message);
        caml_stat_free(message);
    }
#else
    ml_value result = ocamlcc_apply1(closure, argument);
    ml_value exception = ocamlcc_get_exn();
    if (exception != 0) {
        char message[256];
        ocamlcc_set_exn(0);
        ocamlcc_format_exn(exception, message, sizeof message);
        fprintf(stderr, "Dispatch callback: %s\n", message);
        arc_release_val(exception);
    } else {
        arc_release_val(result);
    }
#endif
}

static void run_callback(void *context)
{
    ml_value *slot = context;
    int entered = enter_callback();
    invoke_callback(*slot, 1);
    drop_callback(slot);
    leave_callback(entered);
    free(slot);
}

static ml_value *make_callback(ml_value closure)
{
    ml_value *slot = malloc(sizeof *slot);
    if (slot == NULL)
        abort();
    keep_callback(slot, closure);
    return slot;
}

ml_value ocaml_dispatch_async(ml_value queue, ml_value closure)
{
    dispatch_async_f(queue_value(queue), make_callback(closure), run_callback);
    return 1;
}

ml_value ocaml_dispatch_after(ml_value queue, ml_value delay, ml_value closure)
{
    dispatch_after_f(dispatch_time(DISPATCH_TIME_NOW, boxed_int64(delay)),
                     queue_value(queue), make_callback(closure), run_callback);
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
    ml_value event;
    ml_value on_cancel;
};

static struct source *source_value(ml_value value)
{
    return pointer_value(value);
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
    int entered = enter_callback();
    invoke_callback(source->event, (int64_t)((data << 1) | 1));
    leave_callback(entered);
    if (source->one_shot)
        cancel_source(source);
}

static void source_registered(void *context)
{
    struct source *source = context;
    int entered = enter_callback();
    invoke_callback(source->event, 1);
    leave_callback(entered);
}

static void source_cancelled(void *context)
{
    struct source *source = context;
    if (source->signal != 0)
        release_signal(source->signal);
    int entered = enter_callback();
    drop_callback(&source->event);
    invoke_callback(source->on_cancel, 1);
    drop_callback(&source->on_cancel);
    leave_callback(entered);
}

static void source_disposed(void *context)
{
    struct source *source = context;
    pthread_mutex_destroy(&source->lock);
    free(source);
}

static int64_t activate_source(dispatch_source_t native, bool one_shot, int signal,
                               bool notify_registered,
                               int64_t event, int64_t on_cancel)
{
    struct source *source = calloc(1, sizeof *source);
    if (source == NULL || pthread_mutex_init(&source->lock, NULL) != 0)
        abort();
    source->native = native;
    source->one_shot = one_shot;
    source->signal = signal;
    keep_callback(&source->event, event);
    keep_callback(&source->on_cancel, on_cancel);

    dispatch_set_context(native, source);
    dispatch_source_set_event_handler_f(native, source_event);
    if (notify_registered)
        dispatch_source_set_registration_handler_f(native, source_registered);
    dispatch_source_set_cancel_handler_f(native, source_cancelled);
    dispatch_set_finalizer_f(native, source_disposed);
    dispatch_activate(native);
    return box_pointer(source);
}

static int64_t source_option(dispatch_source_t native, int signal, bool notify_registered,
                             int64_t event, int64_t on_cancel)
{
    ml_value handle = activate_source(native, false, signal, notify_registered, event, on_cancel);
#ifdef OCAMLCC_DISPATCH_STOCK
    CAMLparam1(handle);
    ml_value some = caml_alloc_small(1, 0);
    Field(some, 0) = handle;
    CAMLreturn(some);
#else
    ml_value *some = arc_alloc(0, 1, sizeof *some);
    *some = handle;
    return (ml_value)(uintptr_t)some;
#endif
}

ml_value ocaml_dispatch_fd(ml_value queue, ml_value fd, ml_value writable,
                          ml_value event, ml_value on_cancel)
{
    int64_t descriptor = immediate(fd);
    if (descriptor < 0)
        return 1;
    dispatch_source_type_t type =
        writable == 3 ? DISPATCH_SOURCE_TYPE_WRITE : DISPATCH_SOURCE_TYPE_READ;
    dispatch_source_t native =
        dispatch_source_create(type, (uintptr_t)descriptor, 0, queue_value(queue));
    if (native == NULL)
        return 1;
    return source_option(native, 0, false, event, on_cancel);
}

ml_value ocaml_dispatch_vnode(ml_value queue, ml_value fd,
                               ml_value event, ml_value on_cancel)
{
    int64_t descriptor = immediate(fd);
    if (descriptor < 0)
        return 1;
    unsigned long mask = DISPATCH_VNODE_WRITE | DISPATCH_VNODE_EXTEND
        | DISPATCH_VNODE_RENAME | DISPATCH_VNODE_DELETE | DISPATCH_VNODE_REVOKE;
    dispatch_source_t native = dispatch_source_create(
        DISPATCH_SOURCE_TYPE_VNODE, (uintptr_t)descriptor, mask, queue_value(queue));
    if (native == NULL)
        return 1;
    return source_option(native, 0, true, event, on_cancel);
}

ml_value ocaml_dispatch_signal(ml_value queue, ml_value number,
                              ml_value event, ml_value on_cancel)
{
    int signal = signal_number(number);
    if (signal <= 0 || signal >= NSIG || !acquire_signal((int)signal))
        return 1;
    dispatch_source_t native = dispatch_source_create(
        DISPATCH_SOURCE_TYPE_SIGNAL, (uintptr_t)signal, 0, queue_value(queue));
    if (native == NULL) {
        release_signal((int)signal);
        return 1;
    }
    return source_option(native, (int)signal, false, event, on_cancel);
}

static dispatch_source_t create_timer(ml_value queue)
{
    dispatch_source_t native =
        dispatch_source_create(DISPATCH_SOURCE_TYPE_TIMER, 0, 0, queue_value(queue));
    if (native == NULL)
        abort();
    return native;
}

ml_value ocaml_dispatch_timer(ml_value queue, ml_value interval, ml_value leeway,
                             ml_value repeat, ml_value event, ml_value on_cancel)
{
    dispatch_source_t native = create_timer(queue);
    int64_t ns = boxed_int64(interval);
    uint64_t tolerance = (uint64_t)boxed_int64(leeway);
    bool one_shot = repeat == 1;
    dispatch_source_set_timer(native, dispatch_time(DISPATCH_TIME_NOW, ns),
                              one_shot ? DISPATCH_TIME_FOREVER : (uint64_t)ns,
                              tolerance);
    return activate_source(native, one_shot, 0, false, event, on_cancel);
}

ml_value ocaml_dispatch_timer_bytecode(ml_value *arguments, int argc)
{
    (void)argc;
    return ocaml_dispatch_timer(arguments[0], arguments[1], arguments[2],
                                arguments[3], arguments[4], arguments[5]);
}

ml_value ocaml_dispatch_wall_timer(ml_value queue, ml_value deadline,
                                   ml_value event, ml_value on_cancel)
{
    dispatch_source_t native = create_timer(queue);
    int64_t ns = boxed_int64(deadline);
    struct timespec at = {
        .tv_sec = (time_t)(ns / NSEC_PER_SEC),
        .tv_nsec = (long)(ns % NSEC_PER_SEC)
    };
    dispatch_source_set_timer(native, dispatch_walltime(&at, 0),
                              DISPATCH_TIME_FOREVER, 0);
    return activate_source(native, true, 0, false, event, on_cancel);
}

ml_value ocaml_dispatch_source_cancel(ml_value value)
{
    cancel_source(source_value(value));
    return 1;
}

ml_value ocaml_dispatch_source_suspend(ml_value value)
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

ml_value ocaml_dispatch_source_resume(ml_value value)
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

ml_value ocaml_dispatch_source_release(ml_value value)
{
    struct source *source = source_value(value);
    cancel_source(source);
    dispatch_release(source->native);
    return 1;
}

_Noreturn ml_value ocaml_dispatch_main(ml_value unit)
{
    (void)unit;
#ifdef OCAMLCC_DISPATCH_STOCK
    caml_release_runtime_system();
#else
    /* The call never returns to an outer OCaml entry frame. Ensure that
       the departing thread no longer contributes an active ARC mutator. */
    (void)arc_mutator_enter();
    arc_mutator_leave(1);
#endif
    dispatch_main();
}
