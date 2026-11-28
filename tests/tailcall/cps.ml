external arc_live : unit -> int = "ocamlcc_arc_live"

let rec cps n k =
  if n = 0 then k 0
  else cps (n - 1) (fun x -> k (x + 1))

let in_small_stack f =
  let fiber = Fiber.create f in
  let result = Fiber.resume fiber () in
  assert (Fiber.is_done fiber);
  result

type parser = {
  run : string -> int -> bool -> (int -> int) -> (int -> int) -> int;
}

let rec parser seed =
  { run = fun input pos more fail succ ->
      if pos = 0 then succ (String.length input + seed)
      else if more then
        let next = parser (seed + 1) in
        next.run input (pos - 1) more fail succ
      else fail pos }

let self_loop value =
  let rec run n = if n = 0 then !value else run (n - 1) in
  run

let scalar_self_loop bias =
  let rec run n total =
    if n = 0 then total +. !bias else run (n - 1) (total +. 1.)
  in
  run

exception Deep of int

let check_no_leak before test =
  test ();
  assert (arc_live () = before)

let () =
  let before = arc_live () in
  check_no_leak before (fun () ->
      assert (in_small_stack (fun () -> cps 100_000 Fun.id) = 100_000));
  let before = arc_live () in
  check_no_leak before (fun () ->
      let result =
        try in_small_stack (fun () -> cps 100_000 (fun n -> raise (Deep n)))
        with Deep n -> n
      in
      assert (result = 100_000));
  let before = arc_live () in
  check_no_leak before (fun () ->
      assert
        (in_small_stack (fun () -> (parser 0).run "uri" 100_000 true (fun n -> -n) Fun.id)
         = 100_003));
  let before = arc_live () in
  check_no_leak before (fun () ->
      assert (in_small_stack (fun () -> self_loop (ref 42) 100_000) = 42));
  let before = arc_live () in
  check_no_leak before (fun () ->
      assert
        (in_small_stack (fun () -> scalar_self_loop (ref 42.) 100_000 0.)
         = 100_042.));
  let before = arc_live () in
  check_no_leak before (fun () ->
      let fiber = Fiber.create (fun _ -> cps 100_000 Fiber.suspend) in
      assert (Fiber.resume fiber 0 = 100_000);
      assert (not (Fiber.is_done fiber));
      assert (Fiber.resume fiber 42 = 42);
      assert (Fiber.is_done fiber))
