(* Packed tables use signed little-endian 16-bit entries; code offsets
   are unsigned. Keep the generated table/interface layout unchanged. *)
let ushort table index = String.get_uint16_le table (2 * index)
let short table index =
  let value = ushort table index in
  if value land 0x8000 = 0 then value else value - 0x10000

let run_moves code offset memory position =
  let rec loop pc =
    let dst = Char.code code.[pc] in
    if dst <> 255 then begin
      let src = Char.code code.[pc + 1] in
      memory.(dst) <- if src = 255 then position else memory.(src);
      loop (pc + 2)
    end
  in
  loop offset

let run_engine with_memory tbl start_state buf =
  let state =
    if start_state >= 0 then begin
      buf.lex_last_pos <- buf.lex_curr_pos;
      buf.lex_start_pos <- buf.lex_curr_pos;
      buf.lex_last_action <- -1;
      start_state
    end else -start_state - 1
  in
  let tag table state =
    if with_memory then
      run_moves tbl.lex_code (ushort table state) buf.lex_mem (-1)
  in
  let rec step state =
    let base = short tbl.lex_base state in
    if base < 0 then begin
      tag tbl.lex_base_code state;
      -base - 1
    end else begin
      let backtrack = short tbl.lex_backtrk state in
      if backtrack >= 0 then begin
        tag tbl.lex_backtrk_code state;
        buf.lex_last_pos <- buf.lex_curr_pos;
        buf.lex_last_action <- backtrack
      end;
      if buf.lex_curr_pos >= buf.lex_buffer_len && not buf.lex_eof_reached
      then -state - 1
      else begin
        let c =
          if buf.lex_curr_pos >= buf.lex_buffer_len then 256
          else begin
            let c = Char.code (Bytes.get buf.lex_buffer buf.lex_curr_pos) in
            buf.lex_curr_pos <- buf.lex_curr_pos + 1;
            c
          end
        in
        let next =
          if short tbl.lex_check (base + c) = state
          then short tbl.lex_trans (base + c)
          else short tbl.lex_default state
        in
        if next < 0 then begin
          buf.lex_curr_pos <- buf.lex_last_pos;
          if buf.lex_last_action = -1 then failwith "lexing: empty token";
          buf.lex_last_action
        end else begin
          if with_memory then begin
            let base = ushort tbl.lex_base_code state in
            let offset =
              if short tbl.lex_check_code (base + c) = state
              then ushort tbl.lex_trans_code (base + c)
              else ushort tbl.lex_default_code state
            in
            if offset > 0 then
              run_moves tbl.lex_code offset buf.lex_mem buf.lex_curr_pos
          end;
          if c = 256 then buf.lex_eof_reached <- false;
          step next
        end
      end
    end
  in
  step state

external install_engine :
  (bool -> lex_tables -> int -> lexbuf -> int) -> unit =
  "ocamlcc_lexing_install_engine"

let () = install_engine run_engine

let c_engine = run_engine false
let c_new_engine = run_engine true
