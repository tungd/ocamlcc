# domainslib port

Vendored from domainslib 0.5.2 (ISC).

## Adaptation: effect-based await

Upstream's `Task.await` suspends the caller in a `Wait` effect whose
continuation is resumed by whichever domain completes the task (stock
OCaml 5 effect continuations can resume on any domain).  ARC's stackful
fibers are bound to their creating OS thread, so that cross-fiber resume
is rejected at runtime ("Fiber: coroutine/scheduler cross-call").  This
port spins on the promise (`Domain.cpu_relax`) instead of suspending; no
continuation is captured and the Wait handler stays unused.

## Known limitation: concurrent work stealing

Verified for single-domain pools (`~num_domains:0`): parallel_for,
Task.run, teardown, and Chan send/recv all pass.  Any configuration with
a concurrent stealer (spawned domains popping/stealing while the owner
pushes, pops, or reallocates) can crash: a stealer's borrowed read of the
owner's `Ws_deque.tab` can race with the owner's `realloc` store on
another thread, so the stealer can retain an array whose refcount already
dropped to zero (SEGV in `gen_array_get` / `arc_retain_val` inside
`Multi_channel.recv_poll_repeated`).  The single-threaded
field-borrow-across-store pattern is correct; the race is specific to
concurrent field loads versus stores across domains.  This is an ARC
lifetime/steal-protocol issue to resolve in the runtime (or by giving
saturn's deque owner-pinned tabs), not in this port.
