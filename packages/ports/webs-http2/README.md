# Webs HTTP/2

Use `ocpkg add webs-http2` with OCamlCC, Fiber and libnghttp2.
Each call serves a single nonblocking socket. The application owns the
listener, file descriptor, signal handling and request policy.

```ocaml
Webs_http2.serve ~cancel ~max_body_bytes:4_100_000 fd
  (fun ~cancel:_ request -> handler request)
```

By default the server reads the client preface, buffers bounded requests,
reads standard Webs response bodies and flushes directly to the socket.
The server waits for each response slice to drain before advancing its
reader. Use `write` for an application-owned socket writer. It must write
the entire buffer or raise `End_of_file`.

For a listener that already consumed the preface, pass
`~preface_consumed:true`. A drain token and condition let a listener
announce shutdown with GOAWAY and finish accepted work. The connection
token cancels socket waits and all outstanding streams on disconnect.

For incremental input, select requests with `stream` and build a body
from the supplied chunk reader. The handler owns authorization and size
limits. The server returns stream credit on reads and discards unread
input when the handler returns. For mapped output, hold the lease until
`Output.unsafe_borrow` returns or raises.

Run `ninja ocpkg_webs_http2` for a socket-pair test.
