# Nghttp2

Run `ocpkg add nghttp2` with pkg-config and the development files for
libnghttp2 installed. The library must provide the nghttp2 v2 callback
and memory APIs. The port has no dependency on Unix, Fiber, TLS or gRPC
at the OCaml level. It uses the native ARC runtime and POSIX writev.

Each connection has one owner. Create a `Client` or `Server` and call
`destroy` in a `Fun.protect` finalizer. Give `recv` the number of valid
bytes at the start of the buffer. Process all events in order, including
events returned while sending. Transport errors raise `End_of_file`.
Submission functions return negative codes on failure.

- For TLS or an application-owned transport, call `next` until it returns
  an empty string. Write each returned string in full before continuing.
- For a plaintext nonblocking socket, pass its descriptor as `~fd` and
  call `flush`. Wait for writable readiness if it returns true. The caller
  handles SIGPIPE and owns the descriptor. DATA uses writev and preserves
  the unsent tail across partial writes.
- Drive output after receiving input, queuing data or granting credit.
  Call `consume` as the application reads incoming DATA. A stalled stream
  holds only its own receive credit.
- Wait for `Drained` between writes. A normal `write` retains its string.
  For a reusable buffer, `write_slice t id bytes offset length` retains
  the buffer without copying. Leave those bytes unchanged until drain.
  Use `unsafe_borrow` only with a stable native address and hold its lease
  through drain, stream closure or connection destruction.
- Use `finish` for a normal end, or `trailers` after the last drain for
  a streaming response with trailing headers. Reset cancels one stream.
  Use `goaway` before draining a server connection.
- Configure `~max_streams:1` for a single active RPC per connection.
  Set `~stream_window` and `~connection_window` independently in bytes.

Run `ninja ocpkg_nghttp2` from the toolchain checkout. The example in
`tests/ocpkg/nghttp2_smoke.ml` connects two sessions entirely in memory.
