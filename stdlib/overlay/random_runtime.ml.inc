  let next (st : t) : int64 =
    let a = st.{0} and s = st.{1} and q0 = st.{2} and q1 = st.{3} in
    let z = Int64.add s q0 in
    let z =
      Int64.mul
        (Int64.logxor z (Int64.shift_right_logical z 32))
        0xdaba0b6eb09322e3L
    in
    let z =
      Int64.mul
        (Int64.logxor z (Int64.shift_right_logical z 32))
        0xdaba0b6eb09322e3L
    in
    let z = Int64.logxor z (Int64.shift_right_logical z 32) in
    st.{1} <- Int64.add (Int64.mul s 0xd1342543de82ef95L) a;
    let q1 = Int64.logxor q1 q0 in
    let q0 =
      Int64.logor (Int64.shift_left q0 24) (Int64.shift_right_logical q0 40)
    in
    let q0 = Int64.logxor (Int64.logxor q0 q1) (Int64.shift_left q1 16) in
    let q1 =
      Int64.logor (Int64.shift_left q1 37) (Int64.shift_right_logical q1 27)
    in
    st.{2} <- q0;
    st.{3} <- q1;
    z

  let create () : t = Array1.create int64 c_layout 4

  let set (s : t) i1 i2 i3 i4 =
    s.{0} <- Int64.logor i1 1L;
    s.{1} <- i2;
    s.{2} <- (if i3 <> 0L then i3 else 1L);
    s.{3} <- (if i4 <> 0L then i4 else 2L)
