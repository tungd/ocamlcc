(* Two domains use the same mutable location without synchronizing. OCaml
   allows either value to be seen, but every value must stay alive. *)
external live : unit -> int = "ocamlcc_arc_live"

external has_threads : unit -> bool = "ocamlcc_has_threads"

let writes = 400_000
let reads = 20_000 (* of each reader, while the writer still runs *)

let race ?(readers = 1) read write =
  let stop = Atomic.make false in
  let started = Atomic.make 0 and satisfied = Atomic.make 0 in
  let reader () =
    let seen = ref 0 and count = ref 0 in
    Atomic.incr started;
    while not (Atomic.get stop) do
      seen := !seen + read ();
      incr count;
      if !count = reads then Atomic.incr satisfied
    done;
    !seen in
  let domains = List.init readers (fun _ -> Domain.spawn reader) in
  while Atomic.get started < readers do Domain.cpu_relax () done;
  let i = ref 0 in
  while !i < writes || Atomic.get satisfied < readers do incr i; write !i done;
  Atomic.set stop true;
  List.iter (fun d -> assert (Domain.join d >= 0)) domains

(* Reuse the storage of a value that was released too early. *)
let churn i =
  ignore (Sys.opaque_identity (String.make 5 'y'));
  ignore (Sys.opaque_identity [i; -i])

type cell = { mutable items : int list }
type node = { name : string; tail : int list }
type holder = { mutable node : node }
type choice = { mutable choice : string option }
type mixed = { mutable weight : float; mutable count : int64; label : string }
type action = { mutable run : int -> int }

let field () =
  let r = { items = [1; 2] } in
  race (fun () -> match r.items with a :: b :: _ -> a land b | _ -> assert false)
    (fun i -> r.items <- [i; i + 1])

let nested () =
  let r = { node = { name = "a"; tail = [1] } } in
  race (fun () -> String.length r.node.name + List.length r.node.tail)
    (fun i -> r.node <- { name = String.make (1 + i land 7) 'x'; tail = [i; i] })

(* The constructor test and the payload read must use one load. *)
let option () =
  let r = { choice = None } in
  race (fun () -> match r.choice with
      | None -> 0
      | Some s -> let n = String.length s in assert (n = 3); n)
    (fun i ->
      r.choice <- (if i land 1 = 0 then None else Some (String.make 3 'x'));
      churn i)

let boxed () =
  let r = { weight = 1.; count = 1L; label = "x" } in
  race (fun () ->
      let w = r.weight +. 1. and c = Int64.add r.count 1L in
      assert (w >= 2. && Int64.compare c 2L >= 0);
      String.length r.label)
    (fun i -> r.weight <- float_of_int i; r.count <- Int64.of_int i)

let closure () =
  let r = { run = Fun.id } in
  race (fun () -> r.run 1) (fun i -> r.run <- (fun x -> x + (i land 1)))

let instance () =
  let o = object
    val mutable s = "a"
    method set i = s <- String.make (1 + i land 7) 'x'
    method length = String.length s
  end in
  race (fun () -> o#length) o#set

let array () =
  let a = Array.make 4 "init" in
  race (fun () -> String.length a.(0) + String.length a.(3))
    (fun i -> a.(0) <- string_of_int i; a.(3) <- string_of_int i)

let[@inline never] generic_get a i = a.(i)
let[@inline never] generic_set a i v = a.(i) <- v
let generic_array () =
  let a = Array.make 4 [0] in
  race (fun () -> List.length (generic_get a 1)) (fun i -> generic_set a 1 [i; i])

let bulk () =
  let a = Array.init 8 (fun i -> [i]) in
  let total a = Array.fold_left (fun n l -> n + List.length l) 0 a in
  let other = Array.make 8 [0] in
  race (fun () ->
      let n = total (Array.sub a 0 8) + total (Array.append a a) + total (Array.copy a) in
      Array.blit a 0 other 0 8;
      n + total other)
    (fun i ->
      if i land 15 = 0 then Array.fill a 0 8 []
      else if i land 7 = 0 then Array.fill a 0 8 [i]
      else a.(i land 7) <- [i])

let polymorphic () =
  let r = { items = [1; 2] } in
  let same = { items = [1; 2] } and other = { items = [1; 3] } in
  let hashes = [Hashtbl.hash same; Hashtbl.hash other] in
  race (fun () ->
      let c = compare r same in
      assert (c = 0 || c = 1);
      assert (List.mem (Hashtbl.hash r) hashes);
      if r = same || r = other then 1 else 0)
    (fun i -> r.items <- [1; 2 + i land 1]; churn i)

let marshal () =
  let r = { items = [1; 2] } in
  race (fun () ->
      let copy : cell = Marshal.from_string (Marshal.to_string r []) 0 in
      List.length copy.items)
    (fun i -> r.items <- [i; i + 1])

let duplicate () =
  let r = { items = [1; 2] } in
  race (fun () -> List.length ((Obj.obj (Obj.dup (Obj.repr r)) : cell)).items)
    (fun i -> r.items <- [i; i + 1])

(* Two writers must not release the same old value, or lose one. *)
let writers () =
  let r = { items = [0] } in
  let a = Array.make 1 "" in
  let mixed = { weight = 1.; count = 1L; label = "x" } in
  let write i =
    r.items <- [i; i]; a.(0) <- string_of_int i;
    mixed.weight <- float_of_int i in
  let k = Atomic.make 0 in
  race ~readers:3 (fun () -> let i = Atomic.fetch_and_add k 1 in write i; 1) write

let atomic () =
  let r = Atomic.make [0] in
  race ~readers:2 (fun () ->
      let old = Atomic.get r in
      ignore (Atomic.compare_and_set r old (1 :: old));
      List.length (Atomic.exchange r [2; 3]))
    (fun i -> Atomic.set r [i])

let lazies () =
  let slot = Atomic.make (lazy [0]) in
  let force l = match Lazy.force l with
    | l -> List.length l
    | exception Lazy.Undefined -> 0 in
  race ~readers:2 (fun () -> force (Atomic.get slot))
    (fun i ->
      let l = lazy [i; i] in
      Atomic.set slot l;
      ignore (force l))

(* A value that is being forced must not be taken for its result. *)
let reentrant () =
  let force l = match Lazy.force l with
    | l -> List.length l
    | exception Lazy.Undefined -> -1 in
  for i = 1 to 1000 do
    let rec l = lazy (let n = force l in assert (n = -1); [n; i]) in
    assert (force l = 2);
    assert (force l = 2)
  done

let cases =
  [ "field", field; "nested", nested; "option", option; "boxed", boxed;
    "closure", closure; "instance", instance; "array", array;
    "generic_array", generic_array; "bulk", bulk; "polymorphic", polymorphic;
    "marshal", marshal; "duplicate", duplicate; "writers", writers;
    "atomic", atomic; "lazies", lazies; "reentrant", reentrant ]

let () =
  match Sys.argv with
  | [| _ |] -> List.iter (fun (name, _) -> print_endline name) cases
  | _ ->
      (* Programs with one thread keep the path without locks. *)
      assert (not (has_threads ()));
      Domain.join (Domain.spawn (fun () -> assert (has_threads ())));
      assert (has_threads ());
      let run = List.assoc Sys.argv.(1) cases in
      (* The first run creates state that stays for the whole process. *)
      run ();
      let before = live () in
      run ();
      let leaked = live () - before in
      if leaked > 16 then begin
        Printf.printf "%s: %d objects leaked\n" Sys.argv.(1) leaked;
        exit 1
      end
