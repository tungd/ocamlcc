/* pal.c — POSIX/kqueue/epoll implementation of the PAL hooks. */
#if defined(__linux__) && !defined(_DEFAULT_SOURCE)
#define _DEFAULT_SOURCE 1
#endif

#include "pal.h"

#include <errno.h>
#include <fcntl.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>

#define RETRY_INTERRUPTED(result, operation) \
    do { \
        (result) = (operation); \
    } while ((result) < 0 && errno == EINTR)

#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__)
#define PAL_USE_KQUEUE 1
#include <sys/event.h>
#elif defined(__linux__)
#define PAL_USE_EPOLL 1
#include <sys/epoll.h>
#endif

#if defined(PAL_USE_KQUEUE) || defined(PAL_USE_EPOLL)
/* Per-fd watch registry:
 * - On epoll, a single kernel registration is keyed by fd alone, so READ and
 *   WRITE watchers on the same fd share one registration.
 * - On both kqueue and epoll, multiple fibers can wait on the same (fd, dir),
 *   so each direction holds a FIFO list of waiter udatas instead of overwriting
 *   the previous fiber's udata.
 * - Slots in g_watches[] never move; kernel tokens encode (gen << 32) | idx
 *   so freeing one watch never invalidates or aliases another registration or
 *   a pending event in the same wait batch. */
typedef struct PalWaiter {
    void *udata;
    int next;
} PalWaiter;

enum { READ_DIR, WRITE_DIR, DIR_COUNT };
static const uint32_t poll_events[DIR_COUNT] = { PAL_POLL_READ, PAL_POLL_WRITE };

typedef struct PalWaitQueue {
    int head;
    int tail;
} PalWaitQueue;

typedef struct PalWatch {
    struct PalWatch *next;
    int in_use;
    uint32_t gen;
    int pfd; /* owning poller */
    int fd;
    PalWaitQueue waiters[DIR_COUNT];
} PalWatch;

#define PAL_WATCH_MAX  1024
#define PAL_WAITER_MAX 2048
#define PAL_WATCH_BUCKETS 2048
static PalWatch g_watches[PAL_WATCH_MAX];
static PalWaiter g_waiters[PAL_WAITER_MAX];
static PalWatch *g_watch_buckets[PAL_WATCH_BUCKETS];
static PalWatch *g_watch_free;
static int g_watch_slots;
static int g_waiter_free = -1;
static int g_waiter_slots;

#ifndef OCAMLCC_SINGLE_THREAD_RC
static _Atomic uint32_t g_watch_lock = 0u;

static inline void watch_lock(void)
{
    while (atomic_exchange_explicit(&g_watch_lock, 1u, memory_order_acquire) != 0u)
        ;
}

static inline void watch_unlock(void)
{
    atomic_store_explicit(&g_watch_lock, 0u, memory_order_release);
}
#else
static inline void watch_lock(void) {}
static inline void watch_unlock(void) {}
#endif

static inline uint64_t watch_encode(const PalWatch *w)
{
    uint32_t idx = (uint32_t)(w - g_watches);
    return ((uint64_t)w->gen << 32) | (uint64_t)idx;
}

static inline PalWatch *watch_decode(int pfd, uint64_t token)
{
    uint32_t idx = (uint32_t)(token & 0xffffffffu);
    uint32_t gen = (uint32_t)(token >> 32);
    if (idx >= PAL_WATCH_MAX)
        return NULL;
    PalWatch *w = &g_watches[idx];
    if (!w->in_use || w->gen != gen || w->pfd != pfd)
        return NULL;
    return w;
}

static int waiter_push(PalWaitQueue *queue, void *udata)
{
    int i;
    if (g_waiter_free >= 0) {
        i = g_waiter_free;
        g_waiter_free = g_waiters[i].next;
    } else if (g_waiter_slots < PAL_WAITER_MAX) {
        i = g_waiter_slots++;
    } else {
        return -1;
    }
    g_waiters[i] = (PalWaiter){.udata = udata, .next = -1};
    if (queue->tail >= 0)
        g_waiters[queue->tail].next = i;
    else
        queue->head = i;
    queue->tail = i;
    return i;
}

static void waiter_free(int i)
{
    g_waiters[i].next = g_waiter_free;
    g_waiter_free = i;
}

static int waiter_drain(PalWatch *watch, int direction, uint32_t event,
                        PalPollEvent *out, int capacity)
{
    PalWaitQueue *queue = &watch->waiters[direction];
    int used = 0;
    while (used < capacity && queue->head >= 0) {
        int i = queue->head;
        queue->head = g_waiters[i].next;
        out[used++] = (PalPollEvent){watch->fd, event, g_waiters[i].udata};
        waiter_free(i);
    }
    if (queue->head < 0)
        queue->tail = -1;
    return used;
}

/* Rollback names a slot. Unwatch removes entries matching udata, or the
   whole queue if no udata is supplied. */
static int waiter_remove(PalWaitQueue *queue, int index, void *udata)
{
    int removed = 0;
    int prev = -1;
    int *link = &queue->head;
    while (*link >= 0) {
        int cur = *link;
        PalWaiter *waiter = &g_waiters[cur];
        if (index >= 0 ? cur == index : udata == NULL || waiter->udata == udata) {
            *link = waiter->next;
            if (queue->tail == cur)
                queue->tail = prev;
            waiter_free(cur);
            if (index >= 0)
                return 1;
            removed = 1;
        } else {
            prev = cur;
            link = &waiter->next;
        }
    }
    return removed;
}

static uint32_t watch_interests(const PalWatch *watch)
{
    return (watch->waiters[READ_DIR].head >= 0 ? PAL_POLL_READ : 0u) |
           (watch->waiters[WRITE_DIR].head >= 0 ? PAL_POLL_WRITE : 0u);
}

static PalWatch **watch_bucket(int pfd, int fd)
{
    uint32_t hash = (uint32_t)pfd * 0x9e3779b1u ^ (uint32_t)fd * 0x85ebca6bu;
    return &g_watch_buckets[(hash ^ (hash >> 16)) & (PAL_WATCH_BUCKETS - 1)];
}

static PalWatch *watch_find(int pfd, int fd)
{
    for (PalWatch *w = *watch_bucket(pfd, fd); w != NULL; w = w->next)
        if (w->pfd == pfd && w->fd == fd)
            return w;
    return NULL;
}

static PalWatch *watch_alloc(int pfd, int fd)
{
    PalWatch *w;
    if (g_watch_free != NULL) {
        w = g_watch_free;
        g_watch_free = w->next;
    } else if (g_watch_slots < PAL_WATCH_MAX) {
        w = &g_watches[g_watch_slots++];
    } else {
        return NULL;
    }
    uint32_t gen = w->gen + 1;
    PalWatch **bucket = watch_bucket(pfd, fd);
    *w = (PalWatch){.next = *bucket, .in_use = 1, .gen = gen ? gen : 1u,
                    .pfd = pfd, .fd = fd, .waiters = {{-1, -1}, {-1, -1}}};
    *bucket = w;
    return w;
}

static void watch_free(PalWatch *w)
{
    PalWatch **link = watch_bucket(w->pfd, w->fd);
    while (*link != w)
        link = &(*link)->next;
    *link = w->next;
    for (int dir = 0; dir < DIR_COUNT; dir++)
        waiter_remove(&w->waiters[dir], -1, NULL);
    w->in_use = 0;
    w->next = g_watch_free;
    g_watch_free = w;
}

#if defined(PAL_USE_EPOLL)
static int update_epoll(PalWatch *watch, int op)
{
    struct epoll_event event = {.events = EPOLLONESHOT, .data.u64 = watch_encode(watch)};
    uint32_t interests = watch_interests(watch);
    if (interests & PAL_POLL_READ)
        event.events |= EPOLLIN;
    if (interests & PAL_POLL_WRITE)
        event.events |= EPOLLOUT;
    return epoll_ctl(watch->pfd, op, watch->fd, &event);
}

static int rearm_epoll(PalWatch *watch)
{
    if (watch_interests(watch) != 0u)
        return update_epoll(watch, EPOLL_CTL_MOD);
    int rc = epoll_ctl(watch->pfd, EPOLL_CTL_DEL, watch->fd, NULL);
    watch_free(watch);
    return rc;
}
#endif /* PAL_USE_EPOLL */
#endif /* PAL_USE_KQUEUE || PAL_USE_EPOLL */

void *pal_page_alloc(size_t size)
{
    void *ptr = mmap(NULL, size, PROT_READ | PROT_WRITE,
                     MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    return ptr == MAP_FAILED ? NULL : ptr;
}

void pal_page_free(void *ptr, size_t size) { munmap(ptr, size); }

void *pal_page_alloc_aligned(size_t size, size_t alignment)
{
    if (size == 0 || alignment == 0 || (alignment & (alignment - 1)) != 0)
        return NULL;
    long page_size = sysconf(_SC_PAGESIZE);
    if (page_size <= 0)
        return NULL;
    size_t page = (size_t)page_size;
    if (alignment <= page)
        return page % alignment == 0 ? pal_page_alloc(size) : NULL;
    if (size % page != 0 || alignment % page != 0)
        return NULL;

    /* The mapping base is already page-aligned. Map only the additional
       whole pages that can precede an aligned address, then trim both ends. */
    size_t padding = alignment - page;
    if (size > SIZE_MAX - padding)
        return NULL;
    size_t mapped = size + padding;
    char *raw = pal_page_alloc(mapped);
    if (raw == NULL)
        return NULL;
    size_t prefix = (size_t)(-(uintptr_t)raw & (alignment - 1));
    char *aligned = raw + prefix;
    size_t suffix = mapped - prefix - size;
    if (prefix != 0)
        pal_page_free(raw, prefix);
    if (suffix != 0)
        pal_page_free(aligned + size, suffix);
    return aligned;
}

int pal_page_protect_none(void *ptr, size_t size)
{
    return mprotect(ptr, size, PROT_NONE);
}

void pal_abort(void) { abort(); }

uint64_t pal_monotonic_ns(void)
{
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

void pal_ctx_make(PalContext *ctx, void *stack_top, void (*entry)(void))
{
    memset(ctx, 0, sizeof(*ctx));
#if PAL_CTX_REGS > 1
    uintptr_t sp = (uintptr_t)stack_top & ~(uintptr_t)15u;
#if defined(__x86_64__)
    /* Leave space for the return address expected by the x86 calling ABI. */
    sp -= 8u;
#endif
    ctx->regs[PAL_CTX_SP] = (uint64_t)sp;
    ctx->regs[PAL_CTX_PC] = (uint64_t)(uintptr_t)entry;
#else
    (void)stack_top;
    (void)entry;
    pal_abort();
#endif
}

int pal_poller_create(void)
{
#if defined(PAL_USE_KQUEUE)
    return kqueue();
#elif defined(PAL_USE_EPOLL)
    return epoll_create1(EPOLL_CLOEXEC);
#else
    return -1;
#endif
}

void pal_poller_close(int pfd)
{
#if defined(PAL_USE_KQUEUE) || defined(PAL_USE_EPOLL)
    watch_lock();
    for (int i = 0; i < g_watch_slots; i++) {
        if (g_watches[i].in_use && g_watches[i].pfd == pfd)
            watch_free(&g_watches[i]);
    }
#endif
    if (pfd >= 0)
        close(pfd);
#if defined(PAL_USE_KQUEUE) || defined(PAL_USE_EPOLL)
    watch_unlock();
#endif
}

typedef struct PalChanges {
    int count;
#if defined(PAL_USE_KQUEUE)
    struct kevent entries[PAL_POLL_BATCH_MAX];
#endif
} PalChanges;

#if defined(PAL_USE_KQUEUE)
static int kqueue_changes(struct kevent changes[DIR_COUNT], PalWatch *watch,
                          uint32_t directions, uint16_t flags)
{
    static const int16_t filters[DIR_COUNT] = { EVFILT_READ, EVFILT_WRITE };
    void *token = flags == EV_DELETE ? NULL : (void *)(uintptr_t)watch_encode(watch);
    int count = 0;
    for (int dir = 0; dir < DIR_COUNT; dir++) {
        if (directions & poll_events[dir]) {
            EV_SET(&changes[count], (uintptr_t)watch->fd, filters[dir], flags, 0, 0, token);
            count++;
        }
    }
    return count;
}
#endif

static int poller_watch(int pfd, int fd, uint32_t events, void *udata,
                        PalChanges *deferred)
{
    (void)deferred;
#if defined(PAL_USE_KQUEUE) || defined(PAL_USE_EPOLL)
    if ((events & (PAL_POLL_READ | PAL_POLL_WRITE)) == 0u)
        return 0;
    if (fd < 0)
        return -1;
    watch_lock();
    PalWatch *w = watch_find(pfd, fd);
    int is_new = (w == NULL);
    if (is_new) {
        w = watch_alloc(pfd, fd);
        if (w == NULL) {
            watch_unlock();
            return -1;
        }
    }
#if defined(PAL_USE_KQUEUE)
    uint32_t previous = watch_interests(w);
#endif
    int added[DIR_COUNT] = {-1, -1};
    for (int dir = 0; dir < DIR_COUNT; dir++) {
        if (events & poll_events[dir]) {
            added[dir] = waiter_push(&w->waiters[dir], udata);
            if (added[dir] < 0)
                goto rollback;
        }
    }
    int rc = 0;
#if defined(PAL_USE_KQUEUE)
    struct kevent kevs[DIR_COUNT];
    int n = kqueue_changes(kevs, w, events & ~previous, EV_ADD | EV_ENABLE | EV_ONESHOT);
    if (n > 0) {
        if (deferred != NULL) {
            memcpy(&deferred->entries[deferred->count], kevs, (size_t)n * sizeof(*kevs));
            deferred->count += n;
        } else {
            rc = kevent(pfd, kevs, n, NULL, 0, NULL);
        }
    }
#elif defined(PAL_USE_EPOLL)
    rc = update_epoll(w, is_new ? EPOLL_CTL_ADD : EPOLL_CTL_MOD);
#endif
    if (rc >= 0) {
        watch_unlock();
        return 0;
    }
rollback:
    for (int dir = 0; dir < DIR_COUNT; dir++)
        if (added[dir] >= 0)
            waiter_remove(&w->waiters[dir], added[dir], NULL);
    if (watch_interests(w) == 0u)
        watch_free(w);
    watch_unlock();
    return -1;
#else
    (void)pfd;
    (void)fd;
    (void)events;
    (void)udata;
    return -1;
#endif
}

int pal_poller_watch(int pfd, int fd, uint32_t events, void *udata)
{
    return poller_watch(pfd, fd, events, udata, NULL);
}

static int poller_unwatch(int pfd, int fd, uint32_t events, void *udata)
{
#if defined(PAL_USE_KQUEUE) || defined(PAL_USE_EPOLL)
    watch_lock();
    PalWatch *w = watch_find(pfd, fd);
    if (w == NULL) {
        watch_unlock();
        return -1;
    }
#if defined(PAL_USE_KQUEUE)
    uint32_t previous = watch_interests(w);
#endif
    int found = 0;
    for (int dir = 0; dir < DIR_COUNT; dir++)
        if (events & poll_events[dir])
            found |= waiter_remove(&w->waiters[dir], -1, udata);
    if (udata != NULL && !found) {
        watch_unlock();
        return -1;
    }
#if defined(PAL_USE_KQUEUE)
    struct kevent kevs[DIR_COUNT];
    uint32_t interests = watch_interests(w);
    int n = kqueue_changes(kevs, w, previous & ~interests, EV_DELETE);
    int rc = n > 0 ? kevent(pfd, kevs, n, NULL, 0, NULL) : 0;
    if (interests == 0u)
        watch_free(w);
#elif defined(PAL_USE_EPOLL)
    int rc = rearm_epoll(w);
#endif
    watch_unlock();
    return rc;
#else
    (void)pfd;
    (void)fd;
    (void)events;
    (void)udata;
    return -1;
#endif
}

int pal_poller_unwatch(int pfd, int fd, uint32_t events)
{
    return poller_unwatch(pfd, fd, events, NULL);
}

int pal_poller_unwatch_waiter(int pfd, int fd, uint32_t events, void *udata)
{
    return udata == NULL ? -1 : poller_unwatch(pfd, fd, events, udata);
}

#if defined(PAL_USE_KQUEUE)
static int collect_kqueue(int pfd, const struct kevent *events, int n,
                          PalPollEvent *out, int capacity, int *errors)
{
    int used = 0;
    PalChanges rearm;
    rearm.count = 0;
    watch_lock();
    /* Each change was for a previously empty filter, so all failed waiters
       fit if we deliver their errors before allocating slots to readiness. */
    for (int pass = 0; pass < 2; pass++) {
        int want_error = pass == 0;
        for (int i = 0; i < n; i++) {
            const struct kevent *event = &events[i];
            int is_error = (event->flags & EV_ERROR) != 0;
            if (is_error != want_error)
                continue;
            PalWatch *w = watch_decode(pfd, (uint64_t)(uintptr_t)event->udata);
            if (w == NULL)
                continue;
            int dir = event->filter == EVFILT_WRITE ? WRITE_DIR : READ_DIR;
            uint32_t kind = is_error ? PAL_POLL_INVALID : poll_events[dir];
            int drained = waiter_drain(w, dir, kind, out + used, capacity - used);
            used += drained;
            if (is_error)
                *errors += drained;
            if (!is_error && w->waiters[dir].head >= 0) {
                EV_SET(&rearm.entries[rearm.count], (uintptr_t)w->fd, event->filter,
                       EV_ADD | EV_ENABLE | EV_ONESHOT, 0, 0, event->udata);
                rearm.count++;
            }
            if (watch_interests(w) == 0u)
                watch_free(w);
        }
    }
    if (rearm.count > 0 && kevent(pfd, rearm.entries, rearm.count, NULL, 0, NULL) < 0)
        for (int i = 0; i < rearm.count; i++)
            (void)kevent(pfd, &rearm.entries[i], 1, NULL, 0, NULL);
    watch_unlock();
    return used;
}

static int wait_kqueue(int pfd, PalChanges *changes, PalPollEvent *out,
                       int capacity, int timeout_ms)
{
    struct kevent events[PAL_POLL_BATCH_MAX];
    struct timespec ts;
    struct timespec *pts = NULL;
    if (timeout_ms >= 0) {
        ts.tv_sec = timeout_ms / 1000;
        ts.tv_nsec = (long)(timeout_ms % 1000) * 1000000L;
        pts = &ts;
    }
    int n;
    RETRY_INTERRUPTED(n, kevent(pfd, changes->entries, changes->count, events, capacity, pts));
    if (n == 0)
        return 0;
    int errors = 0;
    if (n < 0) {
        if (changes->count == 0)
            return n;
        /* A whole-call failure may leave some changes installed. Remove
           those filters and settle every waiter on the failed additions. */
        for (int i = 0; i < changes->count; i++) {
            events[i] = changes->entries[i];
            events[i].flags = EV_ERROR;
            changes->entries[i].flags = EV_DELETE;
            (void)kevent(pfd, &changes->entries[i], 1, NULL, 0, NULL);
        }
        return collect_kqueue(pfd, events, changes->count, out, capacity, &errors);
    }
    int used = collect_kqueue(pfd, events, n, out, capacity, &errors);
    if (errors > 0 && used < capacity) {
        /* Darwin returns changelist errors before scanning ready filters. */
        const struct timespec zero = {0};
        RETRY_INTERRUPTED(n, kevent(pfd, NULL, 0, events, capacity - used, &zero));
        if (n > 0)
            used += collect_kqueue(pfd, events, n, out + used, capacity - used, &errors);
    }
    return used;
}
#endif

#if defined(PAL_USE_EPOLL)
static int wait_epoll(int pfd, PalPollEvent *out, int max_events, int timeout_ms)
{
    struct epoll_event evs[PAL_POLL_BATCH_MAX];
    int n;
    RETRY_INTERRUPTED(n, epoll_wait(pfd, evs, max_events, timeout_ms));
    if (n <= 0)
        return n;
    int out_n = 0;
    watch_lock();
    for (int i = 0; i < n; i++) {
        PalWatch *w = watch_decode(pfd, evs[i].data.u64);
        if (w == NULL)
            continue;
        uint32_t e = evs[i].events;
        if (e & (EPOLLIN | EPOLLHUP | EPOLLERR))
            out_n += waiter_drain(w, READ_DIR, PAL_POLL_READ, out + out_n, max_events - out_n);
        if (e & (EPOLLOUT | EPOLLERR))
            out_n += waiter_drain(w, WRITE_DIR, PAL_POLL_WRITE, out + out_n, max_events - out_n);
        /* EPOLLONESHOT consumed the registration: re-arm any surviving
           interest, or deregister the fd when both watchers are done. */
        (void)rearm_epoll(w);
    }
    watch_unlock();
    return out_n;
}
#endif

int pal_poller_wait_adding(int pfd, const PalPollEvent *adds, int nadds,
                           PalPollEvent *out, int max_events, int timeout_ms)
{
    if (max_events > PAL_POLL_BATCH_MAX)
        max_events = PAL_POLL_BATCH_MAX;
    if (nadds < 0 || (nadds > 0 && nadds > max_events)) {
        errno = EINVAL;
        return -1;
    }
    if (max_events <= 0)
        return 0;

    PalChanges changes;
    changes.count = 0;
    int rejected = 0;
    for (int i = 0; i < nadds; i++) {
        PalPollEvent entry = adds[i];
        if ((entry.events != PAL_POLL_READ && entry.events != PAL_POLL_WRITE) ||
            poller_watch(pfd, entry.fd, entry.events, entry.udata, &changes) < 0) {
            entry.events = PAL_POLL_INVALID;
            out[rejected++] = entry;
        }
    }
    if (rejected == max_events)
        return rejected;
    if (rejected > 0)
        timeout_ms = 0;

    int n;
#if defined(PAL_USE_KQUEUE)
    n = wait_kqueue(pfd, &changes, out + rejected, max_events - rejected, timeout_ms);
#elif defined(PAL_USE_EPOLL)
    n = wait_epoll(pfd, out + rejected, max_events - rejected, timeout_ms);
#else
    (void)pfd;
    (void)timeout_ms;
    n = -1;
#endif
    return n < 0 && rejected == 0 ? n : rejected + (n > 0 ? n : 0);
}

int pal_poller_wait(int pfd, PalPollEvent *out, int max_events, int timeout_ms)
{
    return pal_poller_wait_adding(pfd, NULL, 0, out, max_events, timeout_ms);
}

int pal_poll_wait(int *fds, int nfds, int timeout_ms)
{
    int pfd = pal_poller_create();
    if (pfd < 0)
        return -1;
    for (int i = 0; i < nfds; i++)
        pal_poller_watch(pfd, fds[i], PAL_POLL_READ, (void *)(intptr_t)fds[i]);
    PalPollEvent ev;
    int n = pal_poller_wait(pfd, &ev, 1, timeout_ms);
    pal_poller_close(pfd);
    return (n > 0) ? ev.fd : -1;
}

int pal_pipe(int fds[2])
{
    if (pipe(fds) < 0)
        return -1;
    if (pal_fd_set_nonblock(fds[0]) < 0 || pal_fd_set_nonblock(fds[1]) < 0) {
        close(fds[0]);
        close(fds[1]);
        return -1;
    }
    return 0;
}

int pal_fd_set_nonblock(int fd)
{
    int flags = fcntl(fd, F_GETFL, 0);
    if (flags < 0)
        return -1;
    return fcntl(fd, F_SETFL, flags | O_NONBLOCK);
}

static int64_t fd_result(ssize_t n)
{
    if (n >= 0)
        return (int64_t)n;
    return (errno == EAGAIN || errno == EWOULDBLOCK) ? -2 : -1;
}

int64_t pal_fd_read(int fd, void *buf, size_t len)
{
    ssize_t n;
    RETRY_INTERRUPTED(n, read(fd, buf, len));
    return fd_result(n);
}

int64_t pal_fd_write(int fd, const void *buf, size_t len)
{
    ssize_t n;
    RETRY_INTERRUPTED(n, write(fd, buf, len));
    return fd_result(n);
}

void pal_fd_close(int fd)
{
    if (fd >= 0)
        close(fd);
}

void pal_stderr_write(const void *buf, size_t len)
{
    const uint8_t *p = (const uint8_t *)buf;
    size_t off = 0;
    while (off < len) {
        int64_t n = pal_fd_write(STDERR_FILENO, p + off, len - off);
        if (n <= 0)
            break;
        off += (size_t)n;
    }
}

void *pal_memcpy(void *dst, const void *src, size_t n)
{
    return memcpy(dst, src, n);
}

void *pal_memmove(void *dst, const void *src, size_t n)
{
    return memmove(dst, src, n);
}

void *pal_memset(void *dst, int c, size_t n) { return memset(dst, c, n); }
