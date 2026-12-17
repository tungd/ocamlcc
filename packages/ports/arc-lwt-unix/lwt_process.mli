type command = string * string array

val shell : string -> command
val pread : command -> string Lwt.t
val pwrite : command -> string -> unit Lwt.t

val exec :
  ?env:string array -> ?timeout:float -> command -> Unix.process_status Lwt.t

val with_process_none :
  ?env:string array ->
  ?timeout:float ->
  command ->
  (< status : Unix.process_status Lwt.t > -> 'a Lwt.t) ->
  'a Lwt.t

val with_process_full :
  ?env:string array ->
  ?timeout:float ->
  command ->
  (< status : Unix.process_status Lwt.t
   ; stdin : Lwt_io.output_channel
   ; stdout : Lwt_io.input_channel
   ; stderr : Lwt_io.input_channel > ->
  'a Lwt.t) ->
  'a Lwt.t
