type 'a task = unit -> 'a

module Wakeup = struct
  type t = { input : int; output : int; byte : bytes }

  let create () =
    let byte = Bytes.make 1 '\000' in
    let input, output = Fiber.pipe () in
    { input; output; byte }

  let signal t =
    if Fiber.fd_write t.output t.byte 0 1 <> 1 then failwith "Task: wakeup write"

  let clear t =
    if Fiber.fd_read t.input t.byte 0 1 <> 1 then failwith "Task: wakeup read"

  let wait t = Fiber.fd_wait_read t.input
  let close t = Fiber.fd_close t.input; Fiber.fd_close t.output
end

let locked mutex f =
  Mutex.lock mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock mutex) f

module Workers = struct
  type t = {
    mutex : Mutex.t;
    ready : Wakeup.t;
    jobs : (unit -> unit) Queue.t;
    mutable closed : bool;
  }

  let with_lock t f = locked t.mutex f

  let check_open t =
    if t.closed then invalid_arg "pool already torn down"

  let submit t job =
    with_lock t (fun () ->
      check_open t;
      if Queue.is_empty t.jobs then Wakeup.signal t.ready;
      Queue.add job t.jobs)

  let next t =
    with_lock t (fun () ->
      match Queue.take_opt t.jobs with
      | Some job ->
          if Queue.is_empty t.jobs && not t.closed then Wakeup.clear t.ready;
          `Job job
      | None -> if t.closed then `Stop else `Wait)

  (* The pool's pipe is readable exactly when a job or shutdown is available.
     Each worker polls it on its own scheduler, alongside its callbacks' FDs. *)
  let rec run t =
    match next t with
    | `Job job -> ignore (Fiber.spawn job); ignore (Fiber.step_ready ()); run t
    | `Wait -> Wakeup.wait t.ready; run t
    | `Stop -> Fiber.run_all ()

  let stop t =
    with_lock t (fun () ->
      check_open t;
      if Queue.is_empty t.jobs then Wakeup.signal t.ready;
      t.closed <- true)

  let start count =
    let mutex = Mutex.create () and jobs = Queue.create () in
    let t = { mutex; jobs; ready = Wakeup.create (); closed = false } in
    let started = ref [] in
    match Array.init count (fun _ ->
        let worker = Domain.spawn (fun () -> run t) in
        started := worker :: !started;
        worker) with
    | domains -> t, domains
    | exception e ->
        stop t;
        List.iter Domain.join !started;
        Wakeup.close t.ready;
        raise e

  let join t domains =
    stop t;
    Fun.protect ~finally:(fun () -> Wakeup.close t.ready)
      (fun () -> Array.iter Domain.join domains)
end

type backend = Local of bool ref | Hosted of Workers.t * unit Domain.t array

type pool = { backend : backend; name : string option }

module Completion = struct
  type 'a t = {
    mutable outcome : ('a, exn * Printexc.raw_backtrace) result option;
    mutable waiters : Wakeup.t list;
  }

  let create () = { outcome = None; waiters = [] }

  let finish workers t f =
    let outcome =
      try Ok (f ()) with e -> Error (e, Printexc.get_raw_backtrace ())
    in
    Workers.with_lock workers (fun () ->
      t.outcome <- Some outcome;
      List.iter Wakeup.signal t.waiters;
      t.waiters <- [])

  let await workers t =
    let wait = Workers.with_lock workers (fun () ->
      match t.outcome with
      | Some outcome -> `Done outcome
      | None ->
          let ready = Wakeup.create () in
          t.waiters <- ready :: t.waiters;
          `Wait ready)
    in
    let result = match wait with
      | `Done outcome -> outcome
      | `Wait ready ->
          Fun.protect ~finally:(fun () ->
            Workers.with_lock workers (fun () ->
              t.waiters <- List.filter (fun w -> w != ready) t.waiters);
            Wakeup.close ready)
            (fun () ->
              Wakeup.wait ready;
              Workers.with_lock workers (fun () -> Option.get t.outcome))
    in
    match result with
    | Ok value -> value
    | Error (e, bt) -> Printexc.raise_with_backtrace e bt
end

type 'a promise = {
  pool : pool;
  result : [ `Local of 'a Fiber.t | `Hosted of Workers.t * 'a Completion.t ];
}

let check_local closed =
  if !closed then invalid_arg "pool already torn down"

let check_open pool =
  match pool.backend with
  | Local closed -> check_local closed
  | Hosted (workers, _) -> Workers.with_lock workers (fun () -> Workers.check_open workers)

let async pool f =
  let result = match pool.backend with
    | Local closed ->
        check_local closed;
        `Local (Fiber.spawn f)
    | Hosted (workers, _) ->
        let completion = Completion.create () in
        Workers.submit workers (fun () -> Completion.finish workers completion f);
        `Hosted (workers, completion)
  in
  { pool; result }

let await pool promise =
  if pool != promise.pool then invalid_arg "Task.await: wrong pool";
  match promise.result with
  | `Local task -> Fiber.await task
  | `Hosted (workers, completion) -> Completion.await workers completion

let run pool f = check_open pool; f ()

let named_pools = Hashtbl.create 8
let names_lock = Atomic.make None

let rec with_names f =
  match Atomic.get names_lock with
  | Some mutex -> locked mutex f
  | None ->
      let mutex = Mutex.create () in
      if Atomic.compare_and_set names_lock None (Some mutex) then locked mutex f
      else with_names f

let setup_pool ?name ~num_domains () =
  if num_domains < 0 then
    invalid_arg "Task.setup_pool: num_domains must be at least 0";
  let backend =
    if num_domains = 0 then Local (ref false)
    else let workers, domains = Workers.start num_domains in Hosted (workers, domains)
  in
  let pool = { backend; name } in
  Option.iter (fun name ->
    with_names (fun () -> Hashtbl.add named_pools name pool)) name;
  pool

let teardown_pool pool =
  (match pool.backend with
   | Local closed -> check_local closed; closed := true
   | Hosted (workers, domains) -> Workers.join workers domains);
  Option.iter (fun name ->
    with_names (fun () -> Hashtbl.remove named_pools name)) pool.name

let lookup_pool name =
  with_names (fun () -> Hashtbl.find_opt named_pools name)

let get_num_domains pool =
  check_open pool;
  match pool.backend with
  | Local _ -> 1
  | Hosted (_, domains) -> Array.length domains + 1

let resolve_chunk_size ~chunk_size ~start ~finish pool =
  let n_domains = get_num_domains pool in
  if chunk_size > 0 then chunk_size
  else
    let n_tasks = finish - start + 1 in
    if n_domains = 1 then n_tasks
    else max 1 (n_tasks / (8 * n_domains))

let parallel_for_reduce ?(chunk_size=0) ~start ~finish ~body pool reduce_fun init =
  let chunk_size = resolve_chunk_size ~chunk_size ~start ~finish pool in
  let rec work s e =
    if e - s < chunk_size then
      let rec loop i acc =
        if i > e then acc
        else loop (i+1) (reduce_fun acc (body i))
      in
      loop (s+1) (body s)
    else begin
      let d = s + ((e - s) / 2) in
      let p = async pool (fun _ -> work s d) in
      let right = work (d+1) e in
      let left = await pool p in
      reduce_fun left right
    end
  in
  if finish < start
  then init
  else reduce_fun init (work start finish)

let parallel_for ?(chunk_size=0) ~start ~finish ~body pool =
  let chunk_size = resolve_chunk_size ~chunk_size ~start ~finish pool in
  let rec work pool fn s e =
    if e - s < chunk_size then
      for i = s to e do fn i done
    else begin
      let d = s + ((e - s) / 2) in
      let left = async pool (fun _ -> work pool fn s d) in
      work pool fn (d+1) e;
      await pool left
    end
  in
  work pool body start finish

let parallel_scan pool op elements =
  let n_domains = get_num_domains pool in
  let n = Array.length elements in
  let p = min (n - 1) n_domains in
  let prefix_s = Array.copy elements in
  let scan_part op elements prefix_sum start finish =
    assert (Array.length elements > (finish - start));
    for i = (start + 1) to finish do
      prefix_sum.(i) <- op prefix_sum.(i - 1) elements.(i)
    done
  in
  if p < 2 then begin
    (* Do a sequential scan when number of domains or array's length is less
    than 2 *)
    scan_part op elements prefix_s 0 (n - 1);
    prefix_s
  end
  else begin
  let add_offset op prefix_sum offset start finish =
    assert (Array.length prefix_sum > (finish - start));
    for i = start to finish do
      prefix_sum.(i) <- op offset prefix_sum.(i)
    done
  in

  parallel_for pool ~chunk_size:1 ~start:0 ~finish:(p - 1)
  ~body:(fun i ->
    let s = (i * n) / (p ) in
    let e = (i + 1) * n / (p ) - 1 in
    scan_part op elements prefix_s s e);

  let x = ref prefix_s.(n/p - 1) in
  for i = 2 to p do
      let ind = i * n / p - 1 in
      x := op !x prefix_s.(ind);
      prefix_s.(ind) <- !x
  done;

  parallel_for pool ~chunk_size:1 ~start:1 ~finish:(p - 1)
  ~body:( fun i ->
    let s = i * n / (p) in
    let e = (i + 1) * n / (p) - 2 in
    let offset = prefix_s.(s - 1) in
      add_offset op prefix_s offset s e
    );

  prefix_s
  end

let parallel_find (type a) ?(chunk_size=0) ~start ~finish ~body pool =
  let found : a option Atomic.t = Atomic.make None in
  let chunk_size = resolve_chunk_size ~chunk_size ~start ~finish pool in
  let rec work pool fn s e =
    if e - s < chunk_size then
      let i = ref s in
      while !i <= e && Option.is_none (Atomic.get found) do
        begin match fn !i with
          | None -> ()
          | Some _ as some -> Atomic.set found some
        end;
        incr i;
      done
    else if Option.is_some (Atomic.get found) then ()
    else begin
      let d = s + ((e - s) / 2) in
      let left = async pool (fun _ -> work pool fn s d) in
      work pool fn (d+1) e;
      await pool left
    end
  in
  work pool body start finish;
  Atomic.get found
