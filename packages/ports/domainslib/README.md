# Domainslib port

Vendored from Domainslib 0.5.2 (ISC). The port retains the `Task` and `Chan`
interfaces; `Task` uses the ocamlcc Fiber scheduler instead of migrating OCaml
effect continuations between domains.

- `Task.setup_pool ~num_domains:0` creates a cooperative pool on the calling
  domain. `Task.async` and `Task.await` use `Fiber.spawn` and `Fiber.await`.
  No worker or notification pipe is created by this mode. Keep the pool and
  its tasks on the owning domain.
- A positive `num_domains` opts into hosted CPU parallelism. Workers take
  unstarted callbacks from a mutex-protected FIFO. Each worker drives its
  own Fiber scheduler: explicit `Fiber.fd_wait` lets that worker run other
  tasks, and the suspended task resumes on the same worker. `Task.run` and
  the inline branch of a parallel operation still execute on the caller.
  Ordinary blocking I/O, such as `Unix.read` on a blocking descriptor,
  occupies its worker until the call returns.

Hosted `Task.await` transfers a value or exception, not a stack. Pending
awaiters use a private notification pipe each; completed promises need no
pipe. The worker queue uses one shared notification pipe. This backend
requires the hosted Domain and Fiber descriptor support; it does not add
threading or descriptor requirements to the core runtime. Await submitted
work before tearing down a pool.

The task pool no longer uses Saturn. The underlying cross-domain `tab`
reallocation race in `Saturn.Work_stealing_deque` was separately fixed in
`packages/ports/saturn/ws_deque.ml` (see [STEALING-RACE.md](STEALING-RACE.md)).

Run `ninja ocpkg_domainslib` to exercise the packaged public API, and
`ninja ocpkg_saturn_ws_deque` to exercise Saturn's concurrent work-stealing deque.
