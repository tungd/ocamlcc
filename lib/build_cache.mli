type hasher = {
  file : string -> (Sha256.t, string) result;
  tree : string -> (Sha256.t, string) result;
}

val default_hasher : hasher

val key : (string * string) list -> Sha256.t
(** Hash ordered, length-prefixed names and values. *)

val digest_fields : string -> Sha256.t list -> (string * string) list
(** Sort digests before including them in an order-independent dependency key. *)

val fingerprints : ?hasher:hasher -> string list -> ((string * string) list, string) result

type entry = { directory : string; hit : bool }

val peek :
  ?hasher:hasher -> store:string -> key:Sha256.t -> unit -> entry option
(** Check whether a complete, verified entry already exists without creating
    the store or invoking a builder. *)

val ensure :
  ?hasher:hasher -> store:string -> key:Sha256.t -> (string -> (unit, string) result) ->
  (entry, string) result
(** Reuse a complete, verified entry or populate it in a private directory
    and publish it atomically. Builders write their artifacts into the
    supplied directory. *)

val ensure_file :
  ?hasher:hasher -> store:string -> key:Sha256.t -> string ->
  (string -> (unit, string) result) -> (string, string) result

type lease

val acquire_lease : store:string -> key:Sha256.t -> lease
(** Hold an advisory OS-level reader lock for [key] under [store/.leases]. *)

val release_lease : lease -> unit

val is_leased : store:string -> key_hex:string -> bool
(** True if another live process currently holds a reader lease for [key_hex]. *)

val last_used : string -> float
(** Return the entry's last-used modification timestamp, falling back to its seal. *)

val try_evict : store:string -> key_hex:string -> [ `Removed | `Leased | `Missing ]
(** Atomically remove [store/key_hex] unless missing or held by a live reader lease. *)
