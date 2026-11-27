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
        assert !progress))

let () =
  match test () with
  | () -> print_endline "ARC libcurl options, progress and response body: PASS"
  | exception Curl.NotImplemented option ->
      Printf.eprintf "libcurl option unavailable: %s\n%!" option;
      exit 1
