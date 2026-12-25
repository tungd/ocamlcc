open Webs.Http

let () =
  Webs_http3.with_listener ~address:"127.0.0.1" ~port:0 (fun listener ->
    let stop = Fiber.Cancel.create () in
    let webtransport _ =
      Some (fun stream ->
        match Webs_http3.Stream.read stream with
        | Some "ready" ->
            Webs_http3.Stream.enable_heartbeats stream;
            print_endline "HEARTBEATS";
            ignore (Webs_http3.Stream.read stream)
        | _ -> failwith "missing WebTransport greeting")
    in
    let echo ~cancel:_ req =
      Response.text 200 (Result.get_ok (Body.to_string (Request.body req))) in
    let task = Fiber.spawn (fun () ->
        Webs_http3.serve ~webtransport listener ~stop ~max_body_bytes:4 echo) in
    Printf.printf "PORT %d\n%s%!" (Webs_http3.port listener) (Webs_http3.certificate listener);
    ignore (Fiber.fd_wait ~timeout_ms:30000 0 Read);
    Fiber.Cancel.cancel stop;
    Fiber.await task)
