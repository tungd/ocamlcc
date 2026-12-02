let source = {|
open Bigarray
type vector = (float, float64_elt, c_layout) Array1.t
let scale (src : vector) (dst : vector) factor =
  for i = 0 to Array1.dim src - 1 do dst.{i} <- src.{i} *. factor done
let get a i = Array1.unsafe_get a i
let write (a : (int32, int32_elt, fortran_layout) Array2.t) i j v =
  Array2.unsafe_set a i j v
let cell (a : (float, float32_elt, 'layout) Array3.t) i j k = a.{i,j,k}
let scale2
    (src : (float, float64_elt, c_layout) Array2.t)
    (dst : (float, float64_elt, c_layout) Array2.t) factor =
  for i = 0 to Array2.dim1 src - 1 do
    for j = 0 to Array2.dim2 src - 1 do
      dst.{i, j} <- src.{i, j} *. factor
    done
  done
let add3
    (src : (int32, int32_elt, fortran_layout) Array3.t)
    (dst : (int32, int32_elt, fortran_layout) Array3.t) delta =
  for i = 1 to Array3.dim1 src do
    for j = 1 to Array3.dim2 src do
      for k = 1 to Array3.dim3 src do
        dst.{i, j, k} <- Int32.add src.{i, j, k} delta
      done
    done
  done
|}

(* Follow the loop, control-flow and ARC continuations in the fixture. *)
let rec accesses = function
  | Anf.Let (_, ce, rest) | MutLet (_, ce, rest) ->
      (match ce with
       | BigarrayAccess (access, _) | ScalarLoad (access, _, _)
       | ScalarStore (access, _, _, _) -> access :: accesses rest
       | _ -> accesses rest)
  | LetJoin (_, a, b) | If (_, a, b) | ScalarIf (_, _, a, b) | CheckExn (_, a, b) ->
      accesses a @ accesses b
  | For (_, _, _, _, b) | Retain (_, b) | Release (_, b)
  | ShadowPush (_, _, _, b) | ShadowPop (_, _, b) -> accesses b
  | Halt _ | HaltScalar _ | Unwind -> []
  | _ -> failwith "unexpected control flow in Bigarray fixture"

let rec scalar_ops = function
  | Anf.Let (_, ce, rest) | MutLet (_, ce, rest) ->
      (match ce with
       | ScalarLoad (access, _, _) -> (`Load, access.rank) :: scalar_ops rest
       | ScalarStore (access, _, _, _) -> (`Store, access.rank) :: scalar_ops rest
       | _ -> scalar_ops rest)
  | LetJoin (_, a, b) | If (_, a, b) | ScalarIf (_, _, a, b) | CheckExn (_, a, b) ->
      scalar_ops a @ scalar_ops b
  | For (_, _, _, _, b) | Retain (_, b) | Release (_, b)
  | ShadowPush (_, _, _, b) | ShadowPop (_, _, b) -> scalar_ops b
  | Halt _ | HaltScalar _ | Unwind -> []
  | _ -> failwith "unexpected control flow in Bigarray fixture"

let () =
  let lambda =
    match Frontend.compile_implementation ~filename:"access.ml" ~modname:"Access" source with
    | Ok p -> p | Error e -> failwith e.msg
  in
  let anf = Result.get_ok (Anf.of_lambda ~use_builtins:false lambda) in
  let expected : (string * Anf.bigarray_access list) list =
    let read : Anf.bigarray_access =
      { operation = `Get; rank = 1; kind = Pbigarray_float64;
        layout = Pbigarray_c_layout; checked = true }
    in
    [ "scale", [read; { read with operation = `Set }];
      "get", [{ read with kind = Pbigarray_unknown; layout = Pbigarray_unknown_layout;
                          checked = false }];
      "write", [{ operation = `Set; rank = 2; kind = Pbigarray_int32;
                  layout = Pbigarray_fortran_layout; checked = false }];
      "cell", [{ read with rank = 3; kind = Pbigarray_float32;
                           layout = Pbigarray_unknown_layout }] ]
  in
  let check p =
    let functions =
      List.map (fun (id, fn) -> Ident.name id, accesses fn.Anf.body)
        (Anf.pure_defs p.Anf.code)
    in
    List.iter (fun (name, want) ->
      if List.assoc_opt name functions <> Some want then
        failwith ("incorrect Bigarray access metadata in " ^ name)) expected
  in
  check anf;
  check (Arc_pass.run anf);
  let check_scalar p =
    let fns =
      List.map (fun (id, fn) -> Ident.name id, scalar_ops fn.Anf.body)
        (Anf.pure_defs p.Anf.code)
    in
    if List.assoc_opt "scale2" fns <> Some [ (`Load, 2); (`Store, 2) ] then
      failwith "expected Array2 scale2 to use ScalarLoad + ScalarStore";
    if List.assoc_opt "add3" fns <> Some [ (`Load, 3); (`Store, 3) ] then
      failwith "expected Array3 add3 to use ScalarLoad + ScalarStore"
  in
  check_scalar anf;
  check_scalar (Arc_pass.run anf)
