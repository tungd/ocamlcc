val run : 'a Lwt.t -> 'a
(** Drive one promise on the calling thread's ARC scheduler. *)
