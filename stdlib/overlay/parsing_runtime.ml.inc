(* ARC-native interpreter for the packed LR tables emitted by ocamlyacc. *)
let trace_enabled = ref false
let set_trace enabled =
  let previous = !trace_enabled in
  trace_enabled := enabled;
  previous

let trace format =
  if !trace_enabled then Printf.eprintf format else Printf.ifprintf stderr format

let short table index =
  let value = String.get_uint16_le table (2 * index) in
  if value land 0x8000 = 0 then value else value - 0x10000

let token_name names number =
  let rec find offset remaining =
    if offset >= String.length names || names.[offset] = '\000' then "<unknown token>"
    else
      let stop = String.index_from names offset '\000' in
      if remaining = 0 then String.sub names offset (stop - offset)
      else find (stop + 1) (remaining - 1)
  in
  find 0 number

let parse_engine tables env command argument =
  let matches base token =
    let index = base + token in
    base <> 0 && index >= 0 && index <= tables.tablesize
    && short tables.check index = token
  in
  let rec loop () =
    let rule = short tables.defred env.state in
    if rule <> 0 then reduce rule
    else if env.curr_char < 0 then Read_token
    else test_shift ()
  and test_shift () =
    let base = short tables.sindex env.state in
    if matches base env.curr_char then begin
      let next = short tables.table (base + env.curr_char) in
      env.curr_char <- -1;
      if env.errflag > 0 then env.errflag <- env.errflag - 1;
      shift next
    end else begin
      let base = short tables.rindex env.state in
      if matches base env.curr_char then
        reduce (short tables.table (base + env.curr_char))
      else if env.errflag > 0 then recover ()
      else Call_error_function
    end
  and shift state =
    trace "State %d: shift to state %d\n%!" env.state state;
    env.state <- state;
    env.sp <- env.sp + 1;
    if env.sp >= env.stacksize then Grow_stacks_1 else push ()
  and push () =
    env.s_stack.(env.sp) <- env.state;
    env.v_stack.(env.sp) <- env.lval;
    env.symb_start_stack.(env.sp) <- env.symb_start;
    env.symb_end_stack.(env.sp) <- env.symb_end;
    loop ()
  and reduce rule =
    trace "State %d: reduce by rule %d\n%!" env.state rule;
    let length = short tables.len rule in
    env.asp <- env.sp;
    env.rule_number <- rule;
    env.rule_len <- length;
    env.sp <- env.sp - length + 1;
    let lhs = short tables.lhs rule in
    let state = env.s_stack.(env.sp - 1) in
    let base = short tables.gindex lhs in
    env.state <-
      if matches base state then short tables.table (base + state)
      else short tables.dgoto lhs;
    if env.sp >= env.stacksize then Grow_stacks_2 else Compute_semantic_action
  and recover () =
    if env.errflag < 3 then begin
      env.errflag <- 3;
      let rec discard () =
        let state = env.s_stack.(env.sp) in
        let base = short tables.sindex state in
        if matches base 256 then begin
          trace "Recovering in state %d\n%!" state;
          shift (short tables.table (base + 256))
        end else begin
          trace "Discarding state %d\n%!" state;
          if env.sp <= env.stackbase then begin
            trace "No more states to discard\n%!";
            Raise_parse_error
          end else begin
            env.sp <- env.sp - 1;
            discard ()
          end
        end
      in
      discard ()
    end else if env.curr_char = 0 then Raise_parse_error
    else begin
      trace "Discarding last token read\n%!";
      env.curr_char <- -1;
      loop ()
    end
  in
  match command with
  | Start -> env.state <- 0; env.errflag <- 0; loop ()
  | Token_read ->
      if Obj.is_block argument then begin
        env.curr_char <- tables.transl_block.(Obj.tag argument);
        env.lval <- Obj.field argument 0
      end else begin
        env.curr_char <- tables.transl_const.(Obj.obj argument);
        env.lval <- Obj.repr 0
      end;
      if !trace_enabled then begin
        if Obj.is_int argument then
          trace "State %d: read token %s\n%!" env.state
            (token_name tables.names_const (Obj.obj argument))
        else begin
          let value = Obj.field argument 0 in
          trace "State %d: read token %s(" env.state
            (token_name tables.names_block (Obj.tag argument));
          if Obj.is_int value then trace "%d" (Obj.obj value)
          else if Obj.tag value = Obj.string_tag then trace "%s" (Obj.obj value)
          else if Obj.tag value = Obj.double_tag then trace "%g" (Obj.obj value)
          else trace "_";
          trace ")\n%!"
        end
      end;
      test_shift ()
  | Stacks_grown_1 -> push ()
  | Stacks_grown_2 -> Compute_semantic_action
  | Semantic_action_computed ->
      env.s_stack.(env.sp) <- env.state;
      env.v_stack.(env.sp) <- argument;
      env.symb_end_stack.(env.sp) <- env.symb_end_stack.(env.asp);
      if env.sp > env.asp then
        env.symb_start_stack.(env.sp) <- env.symb_end_stack.(env.asp);
      loop ()
  | Error_detected -> recover ()
