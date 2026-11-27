let () =
  let width codepoint = Uucp.Break.tty_width_hint (Uchar.of_int codepoint) in
  assert (Uucp.unicode_version = "18.0.0");
  assert (width 0x41 = 1);
  assert (width 0x0301 = 0);
  assert (width 0x754C = 2);
  assert (Uucp.Gc.general_category (Uchar.of_int 0x754C) = `Lo)
