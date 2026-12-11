external answer : unit -> int = "cross_answer"

let count () =
  Fiber.spawn (fun () -> Fiber.sleep_ms 1; answer ()) |> Fiber.await
