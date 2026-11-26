(* Typed surface of the native alcotest C stubs.  The alcotest package
   binds the same externals; declaring them here anchors the C objects in
   the link and documents the port's contract. *)

type dimensions = { rows : int; columns : int }

external get_dimensions : unit -> dimensions option
  = "ocaml_alcotest_get_terminal_dimensions"

external before_test :
  output:out_channel -> stdout:out_channel -> stderr:out_channel -> unit
  = "alcotest_before_test"

external after_test : stdout:out_channel -> stderr:out_channel -> unit
  = "alcotest_after_test"
