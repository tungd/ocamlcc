let check cond fmt = Printf.ksprintf (fun message -> if not cond then failwith message) fmt
let contains s needle = try ignore (Str.search_forward (Str.regexp_string needle) s 0); true with Not_found -> false
let includes s needle = check (contains s needle) "%S missing from %s" needle s
let excludes s needle = check (not (contains s needle)) "unexpected %S in %s" needle s

let source filename src parse =
  let lex = Lexing.from_string src in
  Lexing.set_filename lex filename;
  parse lex

let implementation ?(prepare = Fun.id) ?public env index modname src =
  let parsed = source (modname ^ ".ml") src Parse.implementation in
  let tree, sg, names, _, _ = Typemod.type_structure env (prepare parsed) in
  let sg = match public with
    | None -> Typemod.Signature_names.simplify env names sg
    | Some signature -> signature in
  Semantic_index.implementation index ~modname tree sg;
  sg

let query ?(json=false) index command symbol =
  match Semantic_index.query index ~json command symbol with
  | Ok text -> text
  | Error message -> failwith message

let () =
  Compmisc.init_path ();
  let env = Compmisc.initial_env () and index = Semantic_index.create () in
  let signature = source "Auth.mli" {|
    type t
    (** Authenticates a user. *)
    val login : string -> t
  |} Parse.interface |> Typemod.type_interface env in
  Semantic_index.interface index ~modname:"Auth" signature;
  ignore (implementation ~public:signature.sig_type env index "Auth" {|
    type t = string
    let secret = 5
    let login x = x
  |});
  let api = query index "api" "Auth" in
  includes api "val login : string -> t";
  includes api "type t";
  excludes api "secret";
  excludes api "type t = string";
  includes (query index "doc" "Auth.login") "Authenticates a user.";
  check (List.length (Semantic_index.declarations index) = 2) "duplicates from interface and implementation"

let () =
  let env = Compmisc.initial_env () and index = Semantic_index.create () in
  let auth = implementation env index "Auth" {|
    let login name = String.length name
    let real = login "alice"
    let shadow login = login "eve"
    module Nested = struct let call x = login x end
  |} in
  let env = Env.add_module (Ident.create_persistent "Auth") Mp_present (Mty_signature auth) env in
  ignore (implementation env index "Client" {|
    module Alias = Auth
    open Alias
    let users = login "bob"
    let nested = Auth.Nested.call "cathy"
    let local () = let login x = x in login "no"
    let message = "Auth.login"
  |});
  let refs = query index "references" "Auth.login" in
  includes refs "Auth.real";
  includes refs "Auth.Nested.call";
  includes refs "Client.users";
  List.iter (excludes refs) ["shadow"; "Client.local"; "Client.message"];
  includes (query index "references" "Auth.Nested.call") "Client.nested";
  includes (query index "api" "Auth.Nested.call") "val call : string -> int";
  includes (query index "definition" "Auth.login") "Auth.ml:2:";
  let context = query ~json:true index "context" "Auth.login" in
  List.iter (includes context) ["\"declarations\""; "\"references\""; "\"caller\":\"Client.users\""; "\"definition\""]

let () =
  let env = Compmisc.initial_env () and index = Semantic_index.create () in
  ignore (implementation ~prepare:Semantic_index.prepare_holes env index "Ticket" {|
    type status = Accepted of string | Rejected
    let pending = Rejected
    let choose (name : string) (active : bool) =
      if active then Accepted name else [%hole]
  |});
  let holes = query ~json:true index "holes" "" in
  List.iter (includes holes) ["\"expected\":\"status\""; "\"file\":\"Ticket.ml\"";
    "\"line\":5"; "\"name\":\"name\""; "\"type\":\"string\"";
    "\"candidates\""; "\"Accepted [%hole]\""; "\"Rejected\""; "\"pending\""];
  excludes holes "print_endline";
  let text = query index "holes" "Ticket.ml" in
  List.iter (includes text) ["Ticket.ml:5:"; "status"; "name : string"; "pending"; "Accepted [%hole]"]

let () =
  let env = Compmisc.initial_env () and index = Semantic_index.create () in
  let add env modname body =
    let sg = implementation env index modname body in
    Env.add_module (Ident.create_persistent modname) Mp_present (Mty_signature sg) env
  in
  let env = add env "Model" "let amount = 42" in
  let env = add env "Client" "let total = 2 * Model.amount" in
  ignore (add env "Billing" "let () = assert (Client.total = 84)");
  ignore (add env "Other" "let count = 8");
  Semantic_index.record_test index ~file:"Billing.ml" ~name:"billing";
  Semantic_index.record_test index ~file:"Other.ml" ~name:"unrelated";
  List.iter (fun target ->
    let impact = query ~json:true index "impact" target in
    List.iter (includes impact) ["\"callers\""; "Client.total"; "\"tests\":[\"billing\"]"];
    excludes impact "unrelated")
    ["Model.amount"; "Model"; "Model.ml"]

let () =
  let env = Compmisc.initial_env () and index = Semantic_index.create () in
  ignore (implementation env index "Io" "let read fd = fd");
  Semantic_index.record_effects index ~symbol:"Io.read" ~raises:None ~suspends:(Some true);
  Semantic_index.record_contract index ~symbol:"Io.read" "ensures result = fd";
  let context = query ~json:true index "context" "Io.read" in
  List.iter (includes context) ["\"raises\":null"; "\"suspends\":true"; "\"contract\":\"ensures result = fd\""];
  let context = query index "context" "Io.read" in
  List.iter (includes context) ["raises: unknown"; "suspends: may"; "ensures result = fd"]

let () =
  let env = Compmisc.initial_env () and index = Semantic_index.create () in
  let model = implementation env index "Model" {|
    type state = Active | Pending of int
    type request = { owner : string; state : state }
    exception Bad_request
  |} in
  let env = Env.add_module (Ident.create_persistent "Model") Mp_present (Mty_signature model) env in
  ignore (implementation env index "Client" {|
    open Model
    let submit owner = { owner; state = Pending 2 }
    let read request = request.owner
    let has_owner { owner; _ } = owner <> ""
    let poll = function Active -> true | Pending _ -> false
    let reject () = raise Bad_request
  |});
  let uses symbol = query index "references" ("Model." ^ symbol) in
  List.iter (includes (uses "state")) ["Client.submit"; "Client.poll"];
  List.iter (includes (uses "request")) ["Client.submit"; "Client.read"; "Client.has_owner"];
  includes (uses "Bad_request") "Client.reject";
  includes (uses "Pending") "Client.poll";
  includes (uses "owner") "Client.read";
  includes (query index "definition" "Model.Pending") "Model.ml:2:";
  includes (query index "definition" "Model.owner") "Model.ml:3:"

let () =
  let env = Compmisc.initial_env () and index = Semantic_index.create () in
  ignore (implementation env index "Records" {|
    type a = { id : int }
    type b = { id : string }
    let read (a : a) = a.id
    let print (b : b) = b.id
  |});
  let refs = query index "references" "Records.a.id" in
  includes refs "Records.read";
  excludes refs "Records.print";
  match Semantic_index.query index ~json:false "references" "Records.id" with
  | Ok _ -> failwith "ambiguous record label accepted"
  | Error reason -> List.iter (includes reason) ["Records.a.id"; "Records.b.id"]
