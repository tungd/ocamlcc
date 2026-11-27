# yaml port

Vendored from yaml 3.2.0 (ISC): the pure-OCaml lib layer (yaml.ml/mli,
types.ml, util.ml) with stream.ml adapted, the vendored libyaml C
sources (libyaml/, compiled in-tree with its vendored config.h), and a
hand-written ARC stub (yaml_stubs.c) replacing the upstream
ctypes-based FFI.

Upstream drives libyaml through ctypes views allocated on the OCaml
side (Ctypes.allocate_n, getf/setf over yaml_parser_t / yaml_event_t /
yaml_emitter_t).  This port keeps those structs opaque in C wrappers
(ARC_CUSTOM_FOREIGN boxed pointers) and exposes small accessor and
event-constructor stubs; stream.ml calls them instead of ctypes.  The
parser wrapper owns its input copy and deletes each event before
parsing the next (upstream leaked them); the emitter wrapper owns the
fixed output buffer and deletes each event after emit.

The public API is unchanged (of_string/to_string, yaml_of_string/
yaml_to_string, to_json/of_json, pp/equal, Stream/Util).
