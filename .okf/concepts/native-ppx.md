---
type: Concept
title: Native PPX rewriting
description: Binary AST rewriting in occ and cached host drivers in ocpkg.
tags: [ppx, compiler, ocpkg, jsont]
status: stable
generated:
  by: codex/1
  at: 2026-12-11T09:38:30Z
sources:
  - id: protocol
    resource: ../lib/ppx.ml
    title: Binary AST protocol and prepared source trees
  - id: workspace
    resource: ../lib/workspace.ml
    title: Host driver graph, native link, and depfiles
  - id: catalog
    resource: ../packages/snapshots/default.snap
    title: OCaml 5.5 PPX package recipes
  - id: ppxlib-tests
    resource: ../tests/ocpkg/ppx_jsont.sh
    title: Native Metaquot and Jsont end-to-end verification
  - id: incremental-tests
    resource: ../tests/ocpkg/ppx.sh
    title: PPX reuse across path-package edits
  - id: linux-cross-test
    resource: ../tests/linux_cross/run.sh
    title: Locked Jsont builds for Linux amd64 and arm64
---

# Compiler interface

`occ` accepts repeatable `--ppx "program flags"` or `-ppx "program flags"`.
Each command receives the input and output AST paths as its last arguments.
Use `--dsource` to print the resulting source on standard error.

The protocol uses the OCaml 5.5 AST magic for the source kind followed by
the marshalled source filename and tree. Each source kind owns its parser,
printer, and PPX context functions. The compiler runs the commands
in order in a private temporary directory and preserves the source
positions in the tree. Dependency scanning, typechecking, and header
generation open the same prepared snapshot on demand, so newly introduced
module references enter the build graph and each source is rewritten once.
The driver holds temporary snapshots for the build's scope. The in-memory
index keeps artifact paths and lazy fingerprints, allowing each decoded
tree to be released after its consumer finishes.[^protocol]

# Package manifests

Declare the rewriter and generated-code runtime requirements in the
consumer's `ocpkg.mod`.

```text
module example
kind exe
entry main.ml
ppx ppx_deriving_jsont
require jsont 0.4.0
```

Repeat `ppx <package> [args...]` to compose rewriters. A local rewriter
declares `kind ppx`, lists its driver dependencies under `require` or
`path`, and is registered in the consumer's workspace with a `path`
directive. Catalog recipes use `ppx true` to mark a rewriter and
`preprocess <package> [args...]` when the recipe's own sources use PPX.

`ocpkg` locks and vendors both graphs. It builds the host driver with
`Ppxlib.Driver.standalone ()` for each distinct sorted rewriter set.
The host link includes every rewriter object and runs its registration
initializers. The target build follows the runtime dependency graph.
Package tests inherit the owning manifest's preprocessing.[^workspace]

Driver executables live in the shared cache under
`ppx/<key>/data/ppx_driver`. Unit and package cache keys include the
driver digest and ordered arguments. The dependency scan fingerprints
imports introduced by the rewritten code, and Ninja depfiles include
the driver and local path package inputs.[^workspace]

Managed `ocpkg` drivers store verified rewritten trees under
`$OCPKG_CACHE/ppx-ast`. The key covers the source bytes and filename, AST
kind and version, driver digest, ordered arguments, and working directory.
After a path-package edit the dependency scan reuses the other trees. The
incremental fixture counts each driver invocation and checks that changing
the driver or its arguments invalidates cached results.[^protocol][^incremental-tests]

# Catalog ports

The default snapshot pins `ppxlib` 0.38.0 with OCaml 5.5 AST migration,
its compiler-libs parser slice and support packages, Metaquot, and
`ppx_deriving_jsont` 0.2.1. Jsont's rewriter source uses the native Metaquot
driver during its own build. The checked-in ports include the lexer and
builder source that upstream generates. Sexplib0 uses a process-lifetime
exception converter registry for the statically linked ARC driver.[^catalog]

# Verification

```sh
ninja -j1 toolchain
OCPKG_JOBS=1 ninja -j1 test
OCPKG_JOBS=1 ninja -j1 test_ppx_bootstrap
```

On macOS with the iPhoneOS SDK, the optional cross-build check compares
the cached host driver recorded by both builds and checks the iOS
archive for the rewritten output.

```sh
OCPKG_JOBS=1 sh tests/ocpkg/ppx.sh build/bin/ocpkg --ios-cross
```

The compiler fixture covers binary AST exchange with an `occ`-compiled
executable. The Jsont package fixture guards against host `ocamlc`,
`ocamlfind`, and opam invocations while checking interface and implementation
deriving, a JSON round trip, warm cache reuse, symbol isolation, and source
locations in deriver errors.[^ppxlib-tests]

`ninja -j1 test_linux_cross` checks that the macOS, Linux amd64, and Linux
arm64 builds record the same set of host PPX driver paths in their depfiles.
The Linux executables run the Jsont round trip in OrbStack, and the test
compares their output byte-for-byte with the host build.[^linux-cross-test]

[^protocol]: Structure and signature wire codecs and AST preparation.
[^workspace]: Driver synthesis and selection, build cache, and source inputs.
[^catalog]: Locked source and dependency recipes for the host drivers.
[^ppxlib-tests]: Jsont round trip and build diagnostics.
[^incremental-tests]: Driver invocation count, source and argument changes, and Ninja depfiles.
[^linux-cross-test]: Target cache separation, host driver reuse, and ELF execution.
