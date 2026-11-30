module Ast_mapper = Ast_mapper
module Config = Config
module Format_doc = Format_doc
module Location = Location
module Longident = Longident
module Parse = Parse
module Pprintast = Pprintast

module Compmisc = struct
  let set_from_env flag Clflags.{ parse; usage; env_var } =
    try
      match parse (Sys.getenv env_var) with
      | None ->
          Location.prerr_warning Location.none
            (Warnings.Bad_env_variable (env_var, usage))
      | Some x -> match !flag with
        | None -> flag := Some x
        | Some _ -> ()
    with
      Not_found -> ()

  let read_clflags_from_env () =
    set_from_env Clflags.color Clflags.color_reader;
    let no_color () = (* See https://no-color.org/ *)
      match Sys.getenv_opt "NO_COLOR" with
      | None | Some "" -> false
      | _ -> true
    in
    if Option.is_none !Clflags.color && no_color () then
      Clflags.color := Some Misc.Color.Never;
    set_from_env Clflags.error_style Clflags.error_style_reader;
    ()
end
