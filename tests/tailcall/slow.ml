external arc_live : unit -> int = "ocamlcc_arc_live"

let rec through_pap state n finish =
  if n = 0 then finish !state
  else
    let next = through_pap state in
    next (n - 1) finish

let[@inline never] overapply f n payload = f n payload

let rec make n =
  if n = 0 then
    fun payload -> !payload
  else
    fun payload -> overapply make (n - 1) payload

exception First_stage

let small_stack before f =
  let with_fiber f =
    let fiber = Fiber.create f in
    let result = Fiber.resume fiber () in
    assert (Fiber.is_done fiber);
    result
  in
  assert (with_fiber f = 42);
  assert (arc_live () = before)

let () =
  let before = arc_live () in
  small_stack before (fun () -> through_pap (ref 42) 100_000 Fun.id);
  let before = arc_live () in
  small_stack before (fun () -> overapply make 100_000 (ref 42));
  let before = arc_live () in
  small_stack before (fun () ->
      try
        overapply
          (fun n -> if n = 0 then raise First_stage else fun payload -> !payload)
          0 (ref 41)
      with First_stage -> 42)
