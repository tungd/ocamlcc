open Webs.Http

let () =
  let server, client = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_nonblock server;
  Unix.set_nonblock client;
  let peer = Nghttp2.create ~fd:(Unix.File_descr.to_int client) Client in
  let cancel = Fiber.Cancel.create () in
  let handler ~cancel:_ request =
    let headers = Request.headers request in
    assert (Headers.find Headers.host headers = Some "example.org");
    assert (Headers.find Headers.cookie headers = Some "a=1; b=2");
    let headers = Headers.empty |> Headers.add_set_cookie "v=1" |> Headers.add_set_cookie "v=2" in
    Response.text ~headers 200 (Result.get_ok (Body.to_string (Request.body request)))
  in
  let stopped = Fiber.Cancel.create () in
  Fiber.Cancel.cancel stopped;
  (match Webs_http2.serve ~cancel:stopped ~max_body_bytes:(-1) server handler with
   | exception Invalid_argument _ -> ()
   | () -> failwith "accepted a negative HTTP/2 body limit");
  let body_limit req =
    if Request.path req = ["upload"] then (2, fun () -> Response.text 413 "too big")
    else (4, fun () -> Response.empty 413)
  in
  let task = Fiber.spawn (fun () ->
      Webs_http2.serve ~body_limit ~cancel ~max_body_bytes:4 server handler) in
  Fun.protect ~finally:(fun () ->
    Fiber.Cancel.cancel cancel;
    Fiber.await task;
    Nghttp2.destroy peer;
    Unix.close client;
    Unix.close server) (fun () ->
    let post ?(path = "/") first last =
      let id = Nghttp2.request peer [":method","POST"; ":scheme","http"; ":authority","example.org";
        ":path",path; "cookie","a=1"; "cookie","b=2"] in
      assert (Nghttp2.write peer id first >= 0);
      let blocked, events = Nghttp2.flush peer in
      assert (not blocked && List.mem (Nghttp2.Drained id) events);
      assert (Nghttp2.write peer id last >= 0);
      assert (Nghttp2.finish peer id >= 0);
      id
    in
    let big = post "lar" "ge" in
    let small = post "te" "st" in
    let custom = post ~path:"/upload" "a" "bc" in
    let buf = Bytes.create 4096 in
    let rec loop seen =
      ignore (Nghttp2.flush peer);
      if List.mem (Nghttp2.End small) seen && List.mem (Nghttp2.End big) seen
         && List.mem (Nghttp2.End custom) seen then begin
        assert (List.mem (Nghttp2.Header (big,":status","413")) seen);
        assert (List.mem (Nghttp2.Header (custom,":status","413")) seen);
        assert (List.mem (Nghttp2.Data (custom,"too big")) seen);
        let cookies = List.filter_map (function
          | Nghttp2.Header (_, "set-cookie", v) -> Some v | _ -> None) (List.rev seen) in
        assert (cookies = ["v=1"; "v=2"]);
        assert (List.mem (Nghttp2.Data (small,"test")) seen)
      end else begin
        assert (Fiber.fd_wait ~timeout_ms:3000 (Unix.File_descr.to_int client) Read = Ready);
        let n = Unix.read client buf 0 (Bytes.length buf) in
        assert (n > 0);
        loop (List.rev_append (Nghttp2.recv peer buf n) seen)
      end
    in loop []);
  print_endline "PASS Webs HTTP/2 cookies, authority and per-stream body limits"
