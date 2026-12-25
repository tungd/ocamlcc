let compile source =
  Pipeline.compile_source
    (Pipeline.Request.create ~filename:"tmc.ml" ~modname:"Tmc_test") source

let contains text part =
  match Str.search_forward (Str.regexp_string part) text 0 with
  | _ -> true
  | exception Not_found -> false

(* The recursion passes the block to fill, so every self call is a tail call. *)
let () =
  match compile {|
    let[@tail_mod_cons] rec map f = function
      | [] -> [] | x :: l -> let y = f x in y :: map f l |} with
  | Error error -> failwith error
  | Ok { ssa; _ } ->
      if not (contains ssa "map_dps") then failwith "map is not rewritten"

(* As in stock OCaml, a constructor with two candidates is an error. *)
let () =
  match compile {|
    type t = L | N of t * t
    let[@tail_mod_cons] rec f n = if n = 0 then L else N (f (n - 1), f (n - 2)) |} with
  | Ok _ -> failwith "an ambiguous construction is accepted"
  | Error error ->
      if not (contains error "tail_mod_cons") then failwith error
