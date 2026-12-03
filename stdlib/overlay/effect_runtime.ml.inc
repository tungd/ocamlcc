(* Wire the public constructors into the coroutine primitives. *)
type _ t += Register_unhandled : unit t

external register_exceptions : exn -> exn -> unit =
  "ocamlcc_effect_register_exceptions"

let () = register_exceptions (Unhandled Register_unhandled)
    Continuation_already_resumed

type ('a, 'b) stack
