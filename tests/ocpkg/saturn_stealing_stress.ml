(* Stress tests for Saturn.Work_stealing_deque under concurrent stealing:
   1. Burst push/drain while thieves race on steals.
   2. Gated grow + shrink reallocations interleaved with slab reuse so any
      unsynchronized tab load/store race fails deterministically. *)
module Deque = Saturn.Work_stealing_deque

type job = { id : int; check : string }

let check_payload seen limit { id; check } =
  if id < 0 || id >= limit || check <> string_of_int id then
    failwith "corrupt deque payload";
  if Atomic.fetch_and_add seen.(id) 1 <> 0 then failwith "duplicate deque payload"

let run_burst_phase num_thieves =
  let rounds = 128 in
  let burst = 512 in
  let jobs = rounds * burst in
  let q = Deque.create () in
  let seen = Array.init jobs (fun _ -> Atomic.make 0) in
  let steals = Atomic.make 0 in
  let ready = Atomic.make 0 in
  let finished = Atomic.make false in
  let rec thief () =
    match Deque.steal_opt q with
    | Some job -> check_payload seen jobs job; Atomic.incr steals; thief ()
    | None when not (Atomic.get finished) -> Domain.cpu_relax (); thief ()
    | None -> ()
  in
  let thieves = Array.init num_thieves (fun _ -> Domain.spawn (fun () ->
    Atomic.incr ready;
    thief ())) in
  while Atomic.get ready <> num_thieves do Domain.cpu_relax () done;
  Fun.protect ~finally:(fun () ->
    Atomic.set finished true;
    Array.iter Domain.join thieves) (fun () ->
    let rec drain () = match Deque.pop_opt q with
      | None -> ()
      | Some job -> check_payload seen jobs job; drain ()
    in
    for round = 0 to rounds - 1 do
      for i = 0 to burst - 1 do
        let id = round * burst + i in
        Deque.push q { id; check = string_of_int id }
      done;
      drain ()
    done);
  Array.iteri (fun id count ->
    if Atomic.get count <> 1 then failwith (Printf.sprintf "missing payload %d" id)) seen;
  let stolen = Atomic.get steals in
  if num_thieves > 0 && stolen = 0 then failwith "no task was stolen";
  stolen

let run_realloc_reuse_phase num_thieves =
  let rounds = 150 in
  let per_round = 1400 in
  let total_stolen = ref 0 in
  for _round = 1 to rounds do
    let q = Deque.create () in
    let seen = Array.init per_round (fun _ -> Atomic.make 0) in
    let gate = Atomic.make false in
    let stop = Atomic.make false in
    let ready = Atomic.make 0 in
    let steals = Atomic.make 0 in
    let thieves = Array.init num_thieves (fun _ -> Domain.spawn (fun () ->
      Atomic.incr ready;
      while not (Atomic.get stop) do
        if Atomic.get gate then
          match Deque.steal_opt q with
          | Some job -> check_payload seen per_round job; Atomic.incr steals
          | None -> Domain.cpu_relax ()
        else Domain.cpu_relax ()
      done))
    in
    while Atomic.get ready <> num_thieves do Domain.cpu_relax () done;
    Fun.protect ~finally:(fun () ->
      Atomic.set stop true;
      Array.iter Domain.join thieves) (fun () ->
      (* Push past 512 while thieves wait so tab grows through multiple capacities. *)
      for id = 0 to 599 do
        Deque.push q { id; check = string_of_int id }
      done;
      Atomic.set gate true;
      for id = 600 to per_round - 1 do
        Deque.push q { id; check = string_of_int id };
        let junk = Array.make 64 0x1234567 in
        ignore junk.(0);
        if id mod 3 = 0 then
          Option.iter (check_payload seen per_round) (Deque.pop_opt q)
      done;
      let rec drain () =
        match Deque.pop_opt q with
        | Some job ->
            check_payload seen per_round job;
            let junk = Array.make 128 0x2468ace in
            ignore junk.(0);
            drain ()
        | None -> ()
      in
      drain ());
    Array.iteri (fun id count ->
      if Atomic.get count <> 1 then failwith (Printf.sprintf "missing realloc payload %d" id)) seen;
    total_stolen := !total_stolen + Atomic.get steals
  done;
  if num_thieves > 0 && !total_stolen = 0 then failwith "no task stolen in realloc phase";
  !total_stolen

let () =
  let num_thieves = if Array.length Sys.argv = 1 then 2 else int_of_string Sys.argv.(1) in
  if num_thieves < 0 then invalid_arg "negative thief count";
  let burst_stolen = run_burst_phase num_thieves in
  let realloc_stolen = run_realloc_reuse_phase num_thieves in
  Printf.printf "saturn deque: burst_stolen=%d realloc_stolen=%d (%d thieves)\n%!"
    burst_stolen realloc_stolen num_thieves
