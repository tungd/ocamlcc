open Webs.Http

let rejected f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "accepted an invalid listener state"

let () =
  let address = "127.0.0.1" in
  let serve listener stop =
    Webs_http3.serve listener ~stop ~max_body_bytes:16 (fun ~cancel:_ _ -> Response.empty 204)
  in
  let stopped = Fiber.Cancel.create () in
  Fiber.Cancel.cancel stopped;
  rejected (fun () -> Webs_http3.with_listener ~address ~port:(-1) ignore);
  rejected (fun () -> Webs_http3.with_listener ~address ~port:65536 ignore);
  let port, closed = Webs_http3.with_listener ~address ~port:0 (fun listener ->
    let port = Webs_http3.port listener in
    assert (port > 0);
    let cert = Webs_http3.certificate listener in
    rejected (fun () -> Webs_http3.serve listener ~stop:stopped ~max_body_bytes:(-1)
      (fun ~cancel:_ _ -> Response.empty 204));
    assert (String.starts_with ~prefix:"-----BEGIN CERTIFICATE-----" cert);
    assert (not (Webs_http3.use_tls listener ~cert_file:"nonexistent.pem" ~key_file:"nonexistent.key"));
    assert (Webs_http3.certificate listener = cert);
    let stop = Fiber.Cancel.create () in
    let task = Fiber.spawn (fun () -> serve listener stop) in
    Fiber.yield ();
    rejected (fun () -> serve listener stopped);
    Webs_http3.with_listener ~address ~port:0 (fun other ->
      assert (Webs_http3.port other <> port);
      serve other stopped);
    Fiber.Cancel.cancel stop;
    Fiber.await task;
    port, listener)
  in
  rejected (fun () -> Webs_http3.port closed);
  Webs_http3.with_listener ~address ~port (fun fixed ->
    assert (Webs_http3.port fixed = port);
    assert (Webs_http3.certificate fixed = "");
    rejected (fun () -> serve fixed stopped));
  print_endline "PASS Webs HTTP/3 TLS, cancellation, nested listeners and lifetime"
