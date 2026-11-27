let test () =
  Curl.global_init Curl.CURLINIT_GLOBALALL;
  let filename = Filename.temp_file "ocpkg-curl-" ".txt" in
  Fun.protect
    ~finally:(fun () -> Sys.remove filename; Curl.global_cleanup ())
    (fun () ->
      let expected = "native libcurl fixture\n" in
      Out_channel.with_open_bin filename (fun channel ->
        Out_channel.output_string channel expected);
      let handle = Curl.init () in
      Fun.protect ~finally:(fun () -> Curl.cleanup handle) (fun () ->
        Curl.set_nosignal handle true;
        Curl.set_connectonly handle false;
        Curl.set_timeoutms handle 3000;
        Curl.set_connecttimeoutms handle 3000;
        Curl.set_noprogress handle false;
        let progress = ref false in
        Curl.set_xferinfofunction handle (fun _ downloaded _ _ ->
          if downloaded = Int64.of_int (String.length expected) then progress := true;
          false);
        let received = Buffer.create 32 in
        Curl.set_writefunction handle (fun chunk ->
          Buffer.add_string received chunk;
          String.length chunk);
        Curl.set_url handle ("file://" ^ filename);
        Curl.perform handle;
        assert (Curl.get_responsecode handle = 0);
        assert (Buffer.contents received = expected);
        assert !progress;
        Buffer.clear received;
        let multi = Curl.Multi.create () in
        Fun.protect ~finally:(fun () -> Curl.Multi.cleanup multi) (fun () ->
          let timer_changes = ref 0 in
          Curl.Multi.set_timer_function multi (fun _ -> incr timer_changes);
          Curl.Multi.add multi handle;
          Curl.Multi.action_timeout multi;
          (match Curl.Multi.remove_finished multi with
           | Some (completed, Curl.CURLE_OK) when completed == handle -> ()
           | _ ->
               Printf.eprintf "ARC multi did not return the original completed handle\n%!";
               exit 1);
          assert (Curl.Multi.remove_finished multi = None);
          assert (!timer_changes > 0);
          assert (Buffer.contents received = expected))))

let () =
  match test () with
  | () -> print_endline "ARC libcurl options, progress and response body: PASS"
  | exception Curl.NotImplemented option ->
      Printf.eprintf "libcurl option unavailable: %s\n%!" option;
      exit 1
