# Webs HTTP/3

A Fiber connector for Webs on Apple silicon macOS. The native build fetches
pinned LSQUIC and BoringSSL sources, builds them with CMake and Ninja, then
hides their symbols so an application can also link its own OpenSSL. It
needs Xcode command line tools, Git and pkg-config. Keep the build directory
outside the port's source tree.

From the OCamlCC checkout, run `ninja -j1 ocpkg_webs_http3` for the isolated
listener smoke test. To share the cached archive with another project, run
the following from the checkout and keep the exported path for ocpkg.

```sh
sh packages/ports/webs-http3/build_native.sh build/webs-http3
export PKG_CONFIG_PATH="$PWD/build/webs-http3${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
```

Add `webs-http3`, `webs` and `arc-unix` to the application. A staged copy
of the script can take the compiler checkout as its second argument.

Use one `with_listener` callback on the Fiber scheduler thread. Port zero
generates an ephemeral identity for localhost that a local proxy can pin
using `certificate`. A fixed port uses the certificate pair installed with
`use_tls`. Start `serve` in that scope and join it before returning.

Requests are bounded by default. Only select `stream_input` routes for which
the handler reads and limits the upload. Responses support standard Webs
bodies and `stream_body`. Each WebTransport CONNECT needs explicit acceptance,
including any Origin and authentication checks the application requires.
One client bidirectional stream carries application data per session.
Optional four-byte heartbeat echoes begin only on `Stream.enable_heartbeats`.
No background threads call OCaml and the C layer retains no OCaml buffers.
