module H = Nghttp2

let check code = if code < 0 then failwith (string_of_int code)

let transfer from_peer to_peer =
  let rec loop sent received_so_far =
    let bytes, events = H.next from_peer in
    let sent = List.rev_append events sent in
    if bytes = "" then List.rev sent, List.rev received_so_far
    else
      let input = Bytes.of_string bytes in
      let received = H.recv to_peer input (Bytes.length input) in
      loop sent (List.rev_append received received_so_far)
  in
  loop [] []

let () =
  let client = H.create Client and server = H.create Server in
  Fun.protect ~finally:(fun () -> H.destroy client; H.destroy server) (fun () ->
    let id = H.request client [":method","POST"; ":scheme","https"; ":authority","test"; ":path","/echo"] in
    check id;
    check (H.write client id "ping");
    check (H.finish client id);
    let sent, received = transfer client server in
    assert (List.mem (H.Drained id) sent);
    assert (List.mem (H.Header (id,":path","/echo")) received);
    assert (List.filter (function H.Header _ -> false | _ -> true) received =
            [H.Request id; H.Data (id,"ping"); H.End id]);
    check (H.consume server id 4);
    check (H.respond server id [":status","200"] ~has_body:true);
    check (H.write server id "pong");
    let _, replies = transfer server client in
    assert (List.mem (H.Data (id,"pong")) replies);
    check (H.trailers server id ["grpc-status","0"]);
    let _, events = transfer server client in
    assert (List.mem (H.Header (id,"grpc-status","0")) events);
    assert (List.mem (H.End id) events);
    assert (List.mem (H.Closed id) events));
  print_endline "PASS nghttp2 client, server, DATA and trailers"

let () =
  let client = H.create Client and server = H.create ~stream_window:4 Server in
  let request path =
    H.request client [":method","POST"; ":scheme","http"; ":authority","test"; ":path",path] in
  Fun.protect ~finally:(fun () -> H.destroy client; H.destroy server) (fun () ->
    ignore (transfer client server);
    ignore (transfer server client);
    let slow = request "/slow" in
    check (H.write client slow "abcdefgh");
    assert (H.write client slow "overwrite" < 0);
    let sent, events = transfer client server in
    assert (List.mem (H.Data (slow,"abcd")) events);
    assert (not (List.mem (H.Drained slow) sent));
    let fast = request "/fast" in
    check (H.finish client fast);
    let _, events = transfer client server in
    assert (List.mem (H.End fast) events);
    check (H.respond server fast [":status","204"] ~has_body:false);
    check (H.consume server slow 4);
    let _, events = transfer server client in
    assert (List.mem (H.End fast) events);
    let sent, events = transfer client server in
    assert (List.mem (H.Drained slow) sent);
    assert (List.mem (H.Data (slow,"efgh")) events);
    check (H.reset server slow);
    let _, events = transfer server client in
    assert (List.mem (H.Closed slow) events);
    check (H.goaway server);
    ignore (transfer server client));
  H.destroy client;
  assert (try ignore (H.next client); false with Invalid_argument _ -> true);
  print_endline "PASS independent stream credit, backpressure, reset and close"

let () =
  let client = H.create Client and server = H.create ~max_streams:1 ~connection_window:65535 Server in
  let request path =
    H.request client [":method","GET"; ":scheme","http"; ":authority","test"; ":path",path] in
  Fun.protect ~finally:(fun () -> H.destroy client; H.destroy server) (fun () ->
    ignore (transfer client server);
    ignore (transfer server client);
    let first = request "/first" in
    let second = request "/second" in
    check (H.finish client first);
    check (H.finish client second);
    let _, events = transfer client server in
    assert (List.mem (H.Request first) events);
    assert (not (List.mem (H.Request second) events));
    check (H.respond server first [":status","200"] ~has_body:true);
    let bytes = Bytes.of_string "xxbodyyy" in
    assert (try ignore (H.write_slice server first bytes 5 4); false with Invalid_argument _ -> true);
    assert (try ignore (H.write_slice server first bytes max_int 1); false with Invalid_argument _ -> true);
    assert (try ignore (H.write_slice server first bytes 1 max_int); false with Invalid_argument _ -> true);
    assert (try ignore (H.write_slice server first bytes 2 0); false with Invalid_argument _ -> true);
    check (H.write_slice server first bytes 2 4);
    check (H.finish server first);
    let _, events = transfer server client in
    assert (List.mem (H.Data (first,"body")) events);
    let _, events = transfer client server in
    assert (List.mem (H.Request second) events));
  print_endline "PASS stream concurrency and byte slice boundaries"

let () =
  let fields = [":method","GET"; ":scheme","https"; ":authority","test"; ":path","/"] in
  let total = List.fold_left (fun n (k, v) ->
    n + 32 + String.length k + String.length v) 0 fields in
  let accepted limit =
    let client = H.create Client and server = H.create ~max_headers:limit Server in
    Fun.protect ~finally:(fun () -> H.destroy client; H.destroy server) (fun () ->
      let id = H.request client fields in
      check id;
      check (H.finish client id);
      let _, events = transfer client server in
      List.mem (H.Request id) events)
  in
  assert (accepted total);
  assert (not (accepted (total - 1)));
  (match H.create ~fd:max_int Server with
   | exception Invalid_argument _ -> ()
   | h -> H.destroy h; failwith "accepted a descriptor outside the C int range");
  print_endline "PASS exact header budget and descriptor bounds"
