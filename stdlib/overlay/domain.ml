(* Each domain runs on one OS thread. Fibers on the thread share its DLS
   root, separate from the scheduler root. *)

type !'a t

external spawn_prim : (unit -> 'a) -> 'a t = "caml_ml_thread_spawn"
external join : 'a t -> 'a = "caml_ml_thread_join_value"
external self_prim : unit -> 'a t = "caml_ml_thread_self"
external id_prim : 'a t -> int = "caml_ml_thread_id"
external cpu_relax : unit -> unit = "caml_ml_cpu_relax"
external recommended_domain_count : unit -> int = "caml_ml_cpu_count"

type id = int

let get_id (d : 'a t) : id = id_prim d
let self () : id = id_prim (self_prim ())
let is_main_domain () = self () = 0

module DLS = struct
  type 'a key = { index : int; init : unit -> 'a }
  type slots = Obj.t option array

  external load : unit -> slots option = "ocamlcc_dls_get"
  external store : slots option -> unit = "ocamlcc_dls_set"

  let next = Atomic.make 0
  let splitters : (unit -> unit -> unit) list Atomic.t = Atomic.make []

  let slots index =
    let old = Option.value ~default:[||] (load ()) in
    let len = Array.length old in
    if index < len then old
    else begin
      let capacity = max (index + 1) (CamlinternalSlice.grow len Sys.max_array_length) in
      let fresh = Array.make capacity None in
      Array.blit old 0 fresh 0 len;
      store (Some fresh);
      fresh
    end

  (* Indices are never reused. Only the key that allocated a slot can
     write or recover the value of its particular type. *)
  let set (k : 'a key) (v : 'a) =
    (slots k.index).(k.index) <- Some (Obj.repr v)

  let get (k : 'a key) : 'a =
    match (slots k.index).(k.index) with
    | Some v -> Obj.obj v
    | None ->
        let v = k.init () in
        (* An initializer can grow the array or set this key itself. *)
        let current = slots k.index in
        match current.(k.index) with
        | Some previous -> Obj.obj previous
        | None -> current.(k.index) <- Some (Obj.repr v); v

  let rec add_splitter f =
    let old = Atomic.get splitters in
    if not (Atomic.compare_and_set splitters old (f :: old)) then add_splitter f

  let rec new_index () =
    let index = Atomic.get next in
    if index >= Sys.max_array_length then invalid_arg "Domain.DLS.new_key";
    if Atomic.compare_and_set next index (index + 1) then index else new_index ()

  let new_key ?split_from_parent init =
    let k = { index = new_index (); init } in
    (match split_from_parent with
     | None -> ()
     | Some split ->
         add_splitter (fun () ->
           let v = split (get k) in
           fun () -> set k v));
    k

  let initializers () = List.map (fun split -> split ()) (Atomic.get splitters)
end

(* Live domains and the free list partition [0, peak). When the list
   is empty, the old live count is exactly the next unused index. *)
module Index = struct
  let lock = Mutex.create ()
  let live = Atomic.make 1
  let free = ref []
  let current = DLS.new_key (fun () -> 0)

  let reserve () =
    Mutex.protect lock (fun () ->
      let n = Atomic.fetch_and_add live 1 in
      match !free with
      | [] -> n
      | i :: rest -> free := rest; i)

  let release i =
    Mutex.protect lock (fun () ->
      free := i :: !free;
      Atomic.decr live)
end

let count () = Atomic.get Index.live
let self_index () = DLS.get Index.current

let before = Atomic.make (Some [])

let rec before_first_spawn f =
  match Atomic.get before with
  | None -> invalid_arg "first domain already spawned"
  | Some callbacks as old ->
      if not (Atomic.compare_and_set before old (Some (f :: callbacks))) then
        before_first_spawn f

let exits : (unit -> unit) list DLS.key = DLS.new_key (fun () -> [])
let at_exit f = DLS.set exits (f :: DLS.get exits)

let run_exit_hooks () =
  let hooks = DLS.get exits in
  DLS.set exits [];
  List.iter (fun f -> f ()) hooks

let () = Stdlib.do_domain_local_at_exit := run_exit_hooks

let spawn f =
  (match Atomic.exchange before None with
   | None -> ()
   | Some callbacks -> List.iter (fun run -> run ()) (List.rev callbacks));
  let init = DLS.initializers () in
  let run () =
    match List.iter (fun run -> run ()) init; f () with
    | result -> run_exit_hooks (); result
    | exception exn ->
        (try run_exit_hooks () with _ -> ());
        raise exn
  in
  let i = Index.reserve () in
  let body () =
    match DLS.set Index.current i; run () with
    | result -> Index.release i; result
    | exception exn -> Index.release i; raise exn
  in
  match spawn_prim body with
  | worker -> worker
  | exception exn -> Index.release i; raise exn
