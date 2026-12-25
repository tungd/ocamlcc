(* The ownership checker must accept correct ARC output and reject each
   broken variant. Sections: one handwritten term for each rule, then every
   single-instruction mutation of real [Arc_pass] output. *)

open Anf

let failures = ref 0
let fail fmt = Printf.ksprintf (fun s -> incr failures; print_endline ("FAIL " ^ s)) fmt

let program code =
  { module_ident = Ident.create_persistent "Arc_check"; code;
    value_kinds = Ident.Map.empty; inline_bodies = Ident.Map.empty;
    inline_initializers = []; scalar_workers = Ident.Map.empty; locs = Ident.Map.empty }

let check ?(borrowed_params = Ident.Map.empty) code =
  Arc_check.check ~borrowed_params (program code)
  |> List.map Arc_check.Violation.to_string

let contains ~sub s =
  try ignore (Str.search_forward (Str.regexp_string sub) s 0); true with Not_found -> false

let accept ?borrowed_params name code =
  match check ?borrowed_params code with
  | [] -> ()
  | errors -> fail "%s: rejected: %s" name (String.concat "; " errors)

let reject ?borrowed_params name reason code =
  match check ?borrowed_params code with
  | [] -> fail "%s: accepted" name
  | errors when List.exists (contains ~sub:reason) errors -> ()
  | errors -> fail "%s: wrong reason: %s" name (String.concat "; " errors)

let id = Ident.create_local
let v x = Var x
let block args = MakeBlock (0, Scan_all, args)
let heap x body = Let (x, block [Int 1], body)
let read x body = Let (id "read", Unop (Isint, v x), body)
let call name args = Ccall (name, args)
(* A Ccall missing from the effect table can raise and suspend. *)
let opaque args = call "opaque_test_primitive" args

let func ?(params = []) ?closure_owner body =
  { params = List.map (fun p -> p, Lambda.Pgenval) params; return = Lambda.Pgenval;
    private_entry = false; closure_owner; periodic_poll = false; loop_scalars = [];
    scalar_params = []; return_scalar = None; body }

(* The module body only defines [f]. *)
let define ?params ?closure_owner f body =
  Let (f, Fun (func ?params ?closure_owner body), Halt Unit)

let straight_line () =
  let x = id "x" and y = id "y" in
  accept "return an owned value" (heap x (Halt (v x)));
  accept "release then return" (heap x (Release (x, Halt Unit)));
  accept "retain for two consumers"
    (heap x (Retain (x, Let (y, block [v x; v x], Halt (v y)))));
  reject "leak" "leak" (heap x (Halt Unit));
  reject "double release" "does not hold" (heap x (Release (x, Release (x, Halt Unit))));
  reject "read after release" "reads" (heap x (Release (x, read x (Halt Unit))));
  reject "consume twice" "does not hold" (heap x (Let (y, block [v x; v x], Halt (v y))));
  reject "retain after release" "reads" (heap x (Release (x, Retain (x, Halt (v x)))));
  reject "discarded owned result" "leak"
    (heap x (heap y (Halt (v x))));
  accept "immediates need no ARC"
    (Let (x, Atom (Int 3), Let (y, block [v x; v x], Halt (v y))));
  accept "loaded field is owned"
    (heap x (Let (y, Field (0, Immutable_field, v x), Release (x, Halt (v y)))));
  reject "loaded field leaks" "leak"
    (heap x (Let (y, Field (0, Immutable_field, v x), Release (x, Halt Unit))))

let parameters () =
  let f = id "f" and g = id "g" and p = id "p" and r = id "r" and x = id "x" in
  accept "owned parameter" (define f ~params:[p] (Halt (v p)));
  reject "dropped owned parameter" "leak" (define f ~params:[p] (Halt Unit));
  let borrowed_params = Ident.Map.singleton f [true] in
  accept ~borrowed_params "borrowed parameter" (define f ~params:[p] (read p (Halt Unit)));
  accept ~borrowed_params "retain a borrow to return it"
    (define f ~params:[p] (Retain (p, Halt (v p))));
  reject ~borrowed_params "return a borrow" "does not hold" (define f ~params:[p] (Halt (v p)));
  reject ~borrowed_params "release a borrow" "does not hold"
    (define f ~params:[p] (Release (p, Halt Unit)));
  let caller body =
    Let (f, Fun (func ~params:[p] (Halt Unit)),
      Let (g, Fun (func (heap x (Let (r, App (v f, [v x]), body)))), Halt Unit))
  in
  accept ~borrowed_params "caller drops what it lent" (caller (Release (x, Halt Unit)));
  reject ~borrowed_params "caller leaks what it lent" "leak" (caller (Halt Unit));
  reject ~borrowed_params "borrowed entry escapes" "escapes"
    (Let (f, Fun (func ~params:[p] (Halt Unit)), Halt (v f)))

let closures () =
  let f = id "f" and x = id "x" and self = id "self" and p = id "p" and r = id "r" in
  let closure body after =
    heap x (Let (f, Fun (func ~params:[p] ~closure_owner:self body), after)) in
  let drop_p body = Release (p, body) in
  accept "closure owns its capture"
    (closure (Retain (x, Release (self, drop_p (Halt (v x))))) (Halt (v f)));
  reject "capture returned without a retain" "does not hold"
    (closure (Release (self, drop_p (Halt (v x)))) (Halt (v f)));
  reject "capture read after its closure is released" "reads"
    (closure (Release (self, read x (drop_p (Halt Unit)))) (Halt (v f)));
  reject "closure entry leaks its closure" "leak"
    (closure (read x (drop_p (Halt Unit))) (Halt (v f)));
  reject "closure value leaks" "leak"
    (closure (Release (self, drop_p (Halt Unit))) (Halt Unit));
  reject "captured value also released" "does not hold"
    (closure (read x (Release (self, drop_p (Halt Unit)))) (Release (x, Halt (v f))));
  accept "application consumes the closure"
    (closure (read x (Release (self, drop_p (Halt Unit))))
      (Let (r, App (v f, [Unit]), Halt (v r))))

let branches () =
  let x = id "x" and j = id "j" and f = id "f" and c = id "c" in
  let split yes no = define f ~params:[c] (heap x (LetJoin (j, If (v c, yes, no),
    Release (c, Release (x, Halt (v j)))))) in
  accept "arms agree" (split (Halt Unit) (Halt Unit));
  reject "one arm releases" "disagree" (split (Release (x, Halt Unit)) (Halt Unit));
  reject "one arm retains" "disagree" (split (Halt Unit) (Retain (x, Halt Unit)));
  accept "the false edge is immediate"
    (define f ~params:[c] (If (v c, Release (c, Halt Unit), Halt Unit)));
  reject "the true edge is not" "leak"
    (define f ~params:[c] (If (v c, Halt Unit, Release (c, Halt Unit))));
  let t = id "t" in
  accept "a tag test proves an immediate"
    (define f ~params:[c]
      (Let (t, Unop (Isint, v c), If (v t, Halt Unit, Release (c, Halt Unit)))));
  reject "a tag test with swapped arms" "leak"
    (define f ~params:[c]
      (Let (t, Unop (Isint, v c), If (v t, Release (c, Halt Unit), Halt Unit))));
  accept "join result is owned"
    (define f ~params:[c]
      (LetJoin (j, If (v c, Release (c, heap x (Halt (v x))), Halt Unit), Halt (v j))));
  reject "join result leaks" "leak"
    (define f ~params:[c]
      (LetJoin (j, If (v c, Release (c, heap x (Halt (v x))), Halt Unit), Halt Unit)));
  reject "a value local to an arm leaks" "leak"
    (define f ~params:[c]
      (LetJoin (j, If (v c, Release (c, heap x (Halt Unit)), Halt Unit), Halt (v j))));
  let switch const_arm block_arm =
    define f ~params:[c] (Switch (v c,
      { result_rep = None; consts = [0, const_arm]; blocks = [0, block_arm]; fail = None })) in
  accept "constant constructors are immediate" (switch (Halt Unit) (Release (c, Halt Unit)));
  reject "block constructors are not" "leak" (switch (Release (c, Halt Unit)) (Halt Unit))

let static_exits () =
  let x = id "x" and b = id "b" and f = id "f" and c = id "c" in
  let catch body handler = StaticCatch (body, 1, [b], handler, None) in
  let choose yes no = define f ~params:[c] (heap x (catch (If (v c, yes, no))
      (Release (c, Release (x, Halt (v b)))))) in
  let leave = StaticRaise (1, [Unit]) in
  accept "exits agree" (choose leave leave);
  reject "exits disagree" "disagree" (choose (Release (x, leave)) leave);
  let y = id "y" in
  accept "an argument moves to its binder" (catch (heap y (StaticRaise (1, [v y]))) (Halt (v b)));
  reject "binder leaks" "leak" (catch (heap y (StaticRaise (1, [v y]))) (Halt Unit));
  reject "exit drops a local" "leak" (catch (heap y (StaticRaise (1, [Unit]))) (Halt (v b)))

let loops () =
  let x = id "x" and i = id "i" and w = id "w" in
  let loop body = heap x (LetJoin (w, While (Halt (Int 1), body), Release (x, Halt Unit))) in
  accept "loop reads an outer value" (loop (read x (Halt Unit)));
  reject "iteration releases an outer value" "disagree" (loop (Release (x, Halt Unit)));
  reject "iteration retains an outer value" "disagree" (loop (Retain (x, Halt Unit)));
  let y = id "y" in
  reject "iteration leaks a local" "leak" (loop (heap y (Halt Unit)));
  reject "for iteration releases an outer value" "disagree"
    (heap x (LetJoin (w, For (i, Int 0, Int 9, Asttypes.Upto, Release (x, Halt Unit)),
      Release (x, Halt Unit))))

let mutable_slots () =
  let m = id "m" and y = id "y" and u = id "u" and s = id "s" in
  let slot body = MutLet (m, block [Int 1], body) in
  accept "slot released once" (slot (ReleaseMut (m, Halt Unit)));
  reject "slot leaks" "leak" (slot (Halt Unit));
  reject "slot released twice" "does not hold" (slot (ReleaseMut (m, ReleaseMut (m, Halt Unit))));
  reject "slot read after release" "reads"
    (slot (ReleaseMut (m, Let (y, Atom (MutVar m), Retain (y, Halt (v y))))));
  accept "snapshot retained before the overwrite"
    (slot (Let (s, Atom (MutVar m), Retain (s,
      Let (u, Assign (m, Unit), ReleaseMut (m, Halt (v s)))))));
  reject "snapshot used after the overwrite" "reads"
    (slot (Let (s, Atom (MutVar m), Let (u, Assign (m, Unit),
      read s (ReleaseMut (m, Halt Unit))))));
  reject "immediate store to a heap slot" "immediate"
    (slot (Let (u, AssignImm (m, Unit), ReleaseMut (m, Halt Unit))))

let views () =
  let x = id "x" and y = id "y" in
  let view = Atom (BorrowedField (0, Var x)) in
  accept "view read while its owner lives"
    (heap x (Let (y, view, read y (Release (x, Halt Unit)))));
  accept "retained view outlives its owner"
    (heap x (Let (y, view, Retain (y, Release (x, Halt (v y))))));
  reject "view outlives its owner" "reads"
    (heap x (Let (y, view, Release (x, read y (Halt Unit)))));
  reject "view consumed without a retain" "does not hold"
    (heap x (Let (y, view, Release (x, Halt (v y)))))

let loans () =
  let x = id "x" and y = id "y" and u = id "u" and tok = id "tok" in
  let loan body = heap x (Let (y, Field (0, Loaned_field, Var x), body)) in
  accept "loan read and released before its owner"
    (loan (read y (Release (y, Release (x, Halt Unit)))));
  accept "loan released after its owner"
    (loan (read y (Release (x, Release (y, Halt Unit)))));
  reject "loan leaks" "leak" (loan (read y (Release (x, Halt Unit))));
  reject "loan read after its owner is gone" "reads"
    (loan (Release (x, read y (Release (y, Halt Unit)))));
  reject "loan consumed" "loan" (loan (Release (x, Halt (v y))));
  reject "loan retained" "loan" (loan (Retain (y, Release (y, Release (x, Halt (v y))))));
  reject "loan reused" "loan"
    (loan (DropReuse (y, tok, FreeReuse (tok, Release (x, Halt Unit)))));
  reject "loan read after a store" "reads"
    (loan (Let (u, SetField (0, Lambda.Pointer, Var x, Unit),
      read y (Release (y, Release (x, Halt Unit))))));
  accept "loan released after a store"
    (loan (Let (u, SetField (0, Lambda.Pointer, Var x, Unit),
      Release (y, Release (x, Halt Unit)))))

let reuse () =
  let x = id "x" and y = id "y" and tok = id "tok" in
  let alloc = AllocReuse ({ primary = tok; fallback = None }, 0, Scan_all, [Int 2]) in
  accept "token reused" (heap x (DropReuse (x, tok, Let (y, alloc, Halt (v y)))));
  accept "token freed" (heap x (DropReuse (x, tok, FreeReuse (tok, Halt Unit))));
  reject "token leaks" "leak" (heap x (DropReuse (x, tok, Halt Unit)));
  reject "token used twice" "does not hold"
    (heap x (DropReuse (x, tok, FreeReuse (tok, FreeReuse (tok, Halt Unit)))));
  reject "owner read after drop-reuse" "reads"
    (heap x (DropReuse (x, tok, read x (FreeReuse (tok, Halt Unit)))))

(* [caml_string_concat]-like calls that raise without suspending. *)
let raising = MakeArrayInit (Int 3, Int 0)

let exceptions () =
  let f = id "f" and p = id "p" and r = id "r" and e = id "e" and j = id "j" in
  let after ?(kind = May_raise) on_err =
    define f ~params:[p] (Let (r, raising, CheckExn (kind, on_err, Release (p, Halt (v r))))) in
  accept "unwind releases locals" (after (Release (p, Unwind)));
  reject "unwind leaks" "leak" (after Unwind);
  reject "result does not exist on the error edge" "does not hold" (after (Release (p, Release (r, Unwind))));
  reject "a finalizer guard misses ordinary exceptions" "exception"
    (after ~kind:Finalizer_raise (Release (p, Unwind)));
  reject "exception ignored" "exception"
    (define f ~params:[p] (Let (r, raising, Release (p, Halt (v r)))));
  accept "tail result forwards the exception" (define f (Let (r, raising, Halt (v r))));
  let protect body handler = define f ~params:[p] (LetJoin (j, TryWith (body, e, handler),
    Release (p, Halt (v j)))) in
  let body on_err = Let (r, raising, CheckExn (May_raise, on_err, Halt (v r))) in
  accept "handler owns the exception" (protect (body Unwind) (Halt (v e)));
  reject "handler leaks the exception" "leak" (protect (body Unwind) (Halt Unit));
  reject "unwind to a handler drops an outer value" "disagree"
    (protect (body (Release (p, Unwind))) (Halt (v e)));
  accept "raise moves its argument"
    (define f ~params:[p] (Raise (Lambda.Raise_regular, r, v p)));
  reject "raise leaks" "leak"
    (define f ~params:[p] (Raise (Lambda.Raise_regular, r, Unit)))

let suspension () =
  let f = id "f" and p = id "p" and r = id "r" and tok = id "tok" and x = id "x" in
  let go ?(vars = [p]) ?(n = 1) () =
    define f ~params:[p] (ShadowPush (vars, [], [], Let (r, opaque [],
      CheckExn (May_raise, ShadowPop (n, 0, Release (p, Unwind)),
        ShadowPop (n, 0, Release (p, Halt (v r))))))) in
  accept "held value is shadowed" (go ());
  reject "held value is not shadowed" "suspend" (go ~vars:[] ~n:0 ());
  reject "value shadowed twice" "suspend" (go ~vars:[p; p] ~n:2 ());
  reject "pop does not match push" "shadow" (go ~n:0 ());
  reject "suspended reuse token" "suspend"
    (heap x (DropReuse (x, tok, Let (r, opaque [],
      CheckExn (May_raise, FreeReuse (tok, Unwind), FreeReuse (tok, Halt (v r)))))));
  reject "shadow pop swaps value and token counts" "shadow"
    (define f ~params:[p] (heap x (DropReuse (x, tok,
      ShadowPush ([p], [], [tok], Let (r, opaque [],
        CheckExn (May_raise, ShadowPop (2, 0, FreeReuse (tok, Release (p, Unwind))),
          ShadowPop (2, 0, FreeReuse (tok, Release (p, Halt (v r)))))))))));
  reject "immediate slot receives heap value" "reference"
    (let s = id "s" in
     heap x (MutLet (s, Atom (Int 1), Let (r, AssignImm (s, v x), Halt Unit))));
  reject ~borrowed_params:(Ident.Map.singleton f [false; false]) "mismatched borrowed flags" "parameter count"
    (define f ~params:[p] (Release (p, Halt Unit)));
  accept "tail call holds nothing" (define f (Let (r, opaque [], Halt (v r))))

(* --- Mutation of real output ---------------------------------------------- *)

let sources = [
  "list", "let rec map f = function [] -> [] | x :: xs -> let y = f x in y :: map f xs";
  "rev", "let rec rev acc = function [] -> acc | x :: xs -> rev (x :: acc) xs";
  "tree", "type t = E | N of t * int * t\n\
           let rec add x = function E -> N (E, x, E) | N (l, v, r) as t ->\n\
           if x < v then N (add x l, v, r) else if x > v then N (l, v, add x r) else t";
  "closure", "let compose f g x = f (g x)\nlet twice f = compose f f";
  "refs", "let count p xs = let r = ref [] in List.iter (fun x -> if p x then r := x :: !r) xs; !r";
  "slot", "let last d xs = let r = ref d in let rest = ref xs in\n\
           while !rest <> [] do (match !rest with x :: tl -> r := x; rest := tl | [] -> ()) done; !r";
  "exn", "exception Found of string\n\
          let find p xs = try List.iter (fun x -> if p x then raise (Found x)) xs; None\n\
          with Found x -> Some x";
  "record", "type r = { a : string; mutable b : string list }\n\
             let push r x = r.b <- x :: r.b; r\nlet name r = r.a ^ String.concat r.a r.b";
  "loop", "let sum xs f = let t = ref 0. in for i = 0 to Array.length xs - 1 do\n\
           t := !t +. f xs.(i) done; !t";
  "loop results", "let repeat f n = for i = 1 to n do f i done\n\
                   let poll f = let go = ref true in while !go do go := false; f () done\n\
                   let choose f c = for i = 1 to 3 do if c then f i else try f 0 with Exit -> f 1 done";
  "slot across calls", "let gather f g = let r = ref [] in r := [f ()]; g (); r := f () :: !r; g (); !r";
  "snapshot", "let swap f g x = let r = ref x in let old = !r in r := f old; g old; r := f old; old, !r";
  "self store", "type t = { mutable self : t; tag : string }\n\
                 let tie x = x.self <- x\nlet tie_new y s = let x = { self = y; tag = s } in x.self <- x";
  "loop exit", "let first p xs ys = let i = ref 0 in let out = ref \"\" in\n\
                (try while true do let s = xs ^ String.sub ys !i 1 in\n\
                if p s then (out := s; raise Exit); incr i done with Exit -> ()); !out ^ ys";
  "guards", "let pick f a b = match a, b with\n\
             | Some x, _ when f x -> [x] | _, Some y when f y -> [y; y]\n\
             | Some x, Some y -> [x; y] | _ -> []";
  "reader", "type reader = { mutable ready : bool; mutable value : int }\n\
             external refill : reader -> unit = \"opaque_refill\"\n\
             let rec next r = if r.ready then r.value else (refill r; next r)\n\
             let read r = let x = next r in x, r.value\n\
             let finish r = 1 + next r";
  "loans", "type p = { x : string; n : int }\n\
            type t = { mutable s : string; mutable p : p; mutable o : string option }\n\
            let size r = String.length r.s + String.length r.p.x + r.p.n\n\
            let get r i = r.s.[i]\n\
            let find r = match r.o with None -> 0 | Some s -> String.length s\n\
            let give r = r.o <- None; r.s\n\
            let move r f = let p = r.p in f (); p.x\n\
            let last () = let r = { s = \"a\"; p = { x = \"b\"; n = 1 }; o = None } in size r";
  "stale snapshot", "let grow f x = let r = ref x in\n\
                     while String.length !r < 9 do let old = !r in r := f ();\n\
                     if String.length old > 3 then r := f () done; !r";
  "mutual", "let rec even f n = if n = 0 then f true else odd f (n - 1)\n\
             and odd f n = if n = 0 then f false else even f (n - 1)";
  "nested", "let group key xs = let add acc x = let k = key x in\n\
             match List.assoc_opt k acc with None -> (k, [x]) :: acc\n\
             | Some ys -> (k, x :: ys) :: List.remove_assoc k acc in List.fold_left add [] xs";
]

let arc ?borrow_paths source =
  let require = function Ok x -> x | Error message -> failwith message in
  let lambda = Frontend.compile_implementation ~filename:"m.ml" ~modname:"M" source
    |> Result.map_error (fun { Frontend.msg } -> msg) |> require in
  let anf = require (Anf.of_lambda lambda) in
  let program, _, _, borrowed_params = Arc_pass.run_with_effects ?borrow_paths anf in
  program, borrowed_params

(* An exit from inside a join must drop what only the join's continuation
   would have released. Source programs rarely lower to this shape. *)
let exit_through_join () =
  let f = id "f" and c = id "c" and x = id "x" and j = id "j" in
  let body = Let (x, opaque [], LetJoin (j, If (v c, StaticRaise (1, []), Halt Unit), Halt (v x))) in
  let anf = program (define f ~params:[c] (StaticCatch (body, 1, [], Halt Unit, None))) in
  let anf, _, _, borrowed_params = Arc_pass.run_with_effects anf in
  accept ~borrowed_params "exit through a join" anf.code

type mutation = Drop | Duplicate

(* Apply [mutation] to the [n]th ARC instruction, counted in pre-order. *)
let mutate mutation n code =
  let next = ref (-1) and changed = ref None in
  let hit describe = incr next; if !next = n then (changed := Some describe; true) else false in
  let rec go e =
    let step name rebuild body =
      let selected = hit name in
      let body = go body in
      if not selected then rebuild body
      else match mutation with Drop -> body | Duplicate -> rebuild (rebuild body)
    in
    match e with
    | Retain (x, body) -> step ("retain " ^ Ident.unique_name x) (fun k -> Retain (x, k)) body
    | Release (x, body) -> step ("release " ^ Ident.unique_name x) (fun k -> Release (x, k)) body
    | ReleaseMut (x, body) ->
        step ("release_mut " ^ Ident.unique_name x) (fun k -> ReleaseMut (x, k)) body
    | FreeReuse (x, body) -> step ("free_reuse " ^ Ident.unique_name x) (fun k -> FreeReuse (x, k)) body
    | ShadowPush (a, b, c, body) -> step "shadow_push" (fun k -> ShadowPush (a, b, c, k)) body
    | ShadowPop (a, b, body) -> step "shadow_pop" (fun k -> ShadowPop (a, b, k)) body
    | DropReuse (x, t, body) -> DropReuse (x, t, go body)
    | Let (x, Fun lf, body) ->
        let lf = { lf with body = go lf.body } in Let (x, Fun lf, go body)
    | Let (x, ce, body) -> Let (x, ce, go body)
    | MutLet (x, ce, body) -> MutLet (x, ce, go body)
    | LetJoin (x, a, b) -> let a = go a in LetJoin (x, a, go b)
    | LetRec (defs, body) ->
        let defs = List.map (fun rb -> { rb with def = { rb.def with body = go rb.def.body } }) defs in
        LetRec (defs, go body)
    | If (c, a, b) -> let a = go a in If (c, a, go b)
    | ScalarIf (r, c, a, b) -> let a = go a in ScalarIf (r, c, a, go b)
    | Switch (a, cases) -> Switch (a, map_switch_cases go cases)
    | StringSwitch (a, cases, d) ->
        let cases = map_arms go cases in StringSwitch (a, cases, Option.map go d)
    | StaticCatch (a, i, bs, h, r) -> let a = go a in StaticCatch (a, i, bs, go h, r)
    | While (a, b) -> let a = go a in While (a, go b)
    | For (i, a, b, d, body) -> For (i, a, b, d, go body)
    | TryWith (a, x, h) -> let a = go a in TryWith (a, x, go h)
    | CheckExn (k, a, b) -> let a = go a in CheckExn (k, a, go b)
    | Halt _ | HaltScalar _ | StaticRaise _ | Raise _ | Unwind -> e
  in
  let code = go code in
  Option.map (fun name -> name, code) !changed

let mutations () =
  let total = ref 0 in
  List.iter (fun (name, source) ->
    List.iter (fun borrow_paths ->
      let program, borrowed_params = arc ~borrow_paths source in
      let check code = Arc_check.check ~borrowed_params { program with code } in
      (match check program.code with
       | [] -> ()
       | errors -> List.iter (fun e -> fail "%s: %s" name (Arc_check.Violation.to_string e)) errors);
      List.iter (fun (mutation, label) ->
        let rec all n =
          match mutate mutation n program.code with
          | None -> ()
          | Some (instruction, code) ->
              incr total;
              if check code = [] then fail "%s: survived %s %s (%d)" name label instruction n;
              all (n + 1)
        in
        all 0) [Drop, "drop"; Duplicate, "duplicate"])
      [true; false]) sources;
  if !total < 200 then fail "only %d mutants; the corpus no longer exercises ARC" !total

let () =
  straight_line (); parameters (); closures (); branches (); static_exits (); loops ();
  mutable_slots (); views (); loans (); reuse (); exceptions (); suspension (); exit_through_join (); mutations ();
  if !failures > 0 then (Printf.printf "%d failures\n" !failures; exit 1)
