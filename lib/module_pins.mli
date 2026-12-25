(* Module-level values live until the program exits. Mark them immortal when
   they are published, so that using one never writes its reference count.
   The same holds for a value reached from one through immutable fields, such
   as a function in a functor instance. *)
val run : Anf.program -> Anf.program
