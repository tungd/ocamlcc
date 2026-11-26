# matrix port

Vendored from the monorepo's matrix pin (matrix monorepo,
matrix 0.1.0): the ansi, text, grid, screen, input, and terminal
sub-libraries plus the Matrix facade (debug_overlay, frame_dump,
image, primary).  The pty, vte, terminfo, and charts sub-libraries
are not consumed by the monorepo and are not staged.

Name resolution: upstream's wrapped sub-libraries become flat modules
under the wrapped Matrix facade.  ansi's and input's parsers collide
on the flat name, so input's is staged as Input_parser with
input.ml's facade alias (module Parser = Input_parser) preserving
Input.Parser for terminal/caps.  terminal_stubs.c is the ARC port of
upstream's stub (raises Failure instead of Unix_error on
tcgetattr/tcsetattr failure).  termios (tcgetattr/tcsetattr,
terminal_io) is provided by the arc-unix port.
