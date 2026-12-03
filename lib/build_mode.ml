type t = Release | Debug

let to_string = function
  | Release -> "release"
  | Debug -> "debug"

let optimize = function
  | Release -> true
  | Debug -> false

let debug_info mode override = Option.value override ~default:(mode = Debug)

let cflags ?debug_info:override mode =
  let optimization = if optimize mode then "-O2" else "-O0" in
  if debug_info mode override then [optimization; "-g"] else [optimization]
