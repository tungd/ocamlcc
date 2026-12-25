let () =
  let before = ref [] in
  Domain.before_first_spawn (fun () -> before := 1 :: !before);
  Domain.before_first_spawn (fun () -> before := 2 :: !before);
  let local = Domain.DLS.new_key (fun () -> ref 0) in
  let parent = Domain.DLS.get local in
  parent := 12;
  let split = Domain.DLS.new_key ~split_from_parent:(fun n -> n + 1) (fun () -> 0) in
  Domain.DLS.set split 10;
  let exits = ref [] in
  let was_deferred = !before = [] in
  let child = Domain.spawn (fun () ->
    let cell = Domain.DLS.get local in
    let initial = !cell in
    cell := 7;
    Domain.at_exit (fun () -> exits := !(Domain.DLS.get local) :: !exits);
    Domain.at_exit (fun () -> exits := 8 :: !exits);
    initial, Domain.DLS.get split)
  in
  let initial, inherited = Domain.join child in
  assert (initial = 0 && !parent = 12);
  assert (inherited = 11 && Domain.DLS.get split = 10);
  assert (!exits = [7; 8]);
  assert (was_deferred && !before = [2; 1]);
  (match Domain.before_first_spawn ignore with
   | exception Invalid_argument _ -> ()
   | () -> assert false);
  let failed = Domain.spawn (fun () ->
    Domain.at_exit (fun () -> exits := 9 :: !exits; raise Exit);
    raise Not_found)
  in
  (match Domain.join failed with
   | exception Not_found -> ()
   | _ -> assert false);
  assert (!exits = [9; 7; 8]);
  let raised = Domain.spawn (fun () -> Domain.at_exit (fun () -> raise Exit)) in
  (match Domain.join raised with
   | exception Exit -> ()
   | () -> assert false);
  assert (Domain.count () = 1 && Domain.self_index () = 0);
  let rendezvous = Atomic.make 0 in
  let release = Atomic.make false in
  let wait () =
    let index = Domain.self_index () in
    Atomic.incr rendezvous;
    while not (Atomic.get release) do Domain.cpu_relax () done;
    index
  in
  let live = List.init 4 (fun _ -> Domain.spawn wait) in
  while Atomic.get rendezvous < 4 do Domain.cpu_relax () done;
  let count = Domain.count () in
  Atomic.set release true;
  let indices = List.sort Int.compare (List.map Domain.join live) in
  assert (count = 5 && indices = [1; 2; 3; 4]);
  assert (Domain.count () = 1);
  let initializing = ref None in
  let own = Domain.DLS.new_key (fun () ->
    Domain.DLS.set (Option.get !initializing) "first"; "second") in
  initializing := Some own;
  assert (Domain.DLS.get own = "first");
  let keys = Array.init 137 (fun i -> Domain.DLS.new_key (fun () -> i)) in
  let sum () =
    Array.iteri (fun i k -> Domain.DLS.set k (i + 1)) keys;
    Array.fold_left (fun acc k -> acc + Domain.DLS.get k) 0 keys
  in
  let workers = Array.init 4 (fun _ -> Domain.spawn sum) in
  Array.iter (fun worker -> assert (Domain.join worker = 137 * 138 / 2)) workers;
  Array.iteri (fun i k -> assert (Domain.DLS.get k = i)) keys;
  print_endline "isolated slots, split values and exit hooks"

let () =
  let path = Filename.temp_file "domain-local" ".log" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
    Out_channel.with_open_bin path (fun oc ->
      let fmt = Format.synchronized_formatter_of_out_channel oc in
      let workers = Array.init 4 (fun i -> Domain.spawn (fun () ->
        let ppf = Domain.DLS.get fmt in
        for j = 0 to 63 do Format.fprintf ppf "worker %d record %d@." i j done))
      in
      Array.iter Domain.join workers);
    let lines = In_channel.with_open_bin path In_channel.input_lines in
    let expected = List.init 256 (fun n ->
      Printf.sprintf "worker %d record %d" (n / 64) (n mod 64)) in
    assert (List.sort String.compare lines = List.sort String.compare expected));
  print_endline "all concurrent formatter records preserved"
