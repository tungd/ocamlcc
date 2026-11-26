(* Object dispatch: public sends, self sends, and method closures over
   CamlinternalOO's method tables. *)

let () =
  let o = object (self)
    method ci = 42
    method show = self#ci + 1
    method both = self#show + self#ci
  end in
  Printf.printf "public=%d self=%d both=%d\n" o#show o#ci o#both;

  (* A second object sharing the class layout must dispatch independently. *)
  let q = object
    method greet name = "hi " ^ name
    method wrap s = "[" ^ s ^ "]"
  end in
  Printf.printf "%s\n" (q#wrap (q#greet "arc"))
