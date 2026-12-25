(**************************************************************************)
(*                                                                        *)
(*   Pure OCaml Marshal encoder/decoder (0x8495a6be/bf + 0x8495a6bd)      *)
(*   Compiled with --nopervasives right after CamlinternalBulkOps.        *)
(*                                                                        *)
(**************************************************************************)

include CamlinternalPrimitives

external ( asr ) : int -> int -> int = "%asrint"

external bytes_unsafe_get16 : bytes -> int -> int = "%caml_bytes_get16u"
external bytes_unsafe_get32 : bytes -> int -> int32 = "%caml_bytes_get32u"
external bytes_unsafe_get64 : bytes -> int -> int64 = "%caml_bytes_get64u"
external bytes_unsafe_set16 : bytes -> int -> int -> unit = "%caml_bytes_set16u"
external bytes_unsafe_set32 : bytes -> int -> int32 -> unit = "%caml_bytes_set32u"
external bytes_unsafe_set64 : bytes -> int -> int64 -> unit = "%caml_bytes_set64u"
external bswap16 : int -> int = "%bswap16"
external bswap32 : int32 -> int32 = "%bswap_int32"
external bswap64 : int64 -> int64 = "%bswap_int64"

external i32_of_i64 : int64 -> int32 = "%int64_to_int32"
external i64_of_i32 : int32 -> int64 = "%int64_of_int32"
external i64_of_native : nativeint -> int64 = "%int64_of_nativeint"
external native_of_i64 : int64 -> nativeint = "%int64_to_nativeint"
external i64_or : int64 -> int64 -> int64 = "%int64_or"
external i64_lsl : int64 -> int -> int64 = "%int64_lsl"
external i64_asr : int64 -> int -> int64 = "%int64_asr"
external i64_eq : int64 -> int64 -> bool = "%equal"
external i64_bits_of_float : float -> int64 = "caml_int64_bits_of_float"
external float_of_i64_bits : int64 -> float = "caml_int64_float_of_bits"

type obj_t
external obj_block : int -> int -> obj_t = "caml_obj_block"
external obj_field : obj_t -> int -> obj_t = "%obj_field"
external obj_set_field : obj_t -> int -> obj_t -> unit = "%obj_set_field"
external obj_size : obj_t -> int = "%obj_size"
external fresh_oo_id : obj_t -> obj_t = "caml_fresh_oo_id"

external ptr_id : obj_t -> int = "ocamlcc_ptr_id"
external has_threads : unit -> bool = "ocamlcc_has_threads"
external marshal_kind : obj_t -> int = "ocamlcc_marshal_kind"
external ba_info : obj_t -> int * int * int array = "ocamlcc_ba_info"
external ba_read_bytes : obj_t -> bytes = "ocamlcc_ba_read_bytes"
external ba_of_bytes : int -> int -> int array -> bytes -> obj_t = "ocamlcc_ba_of_bytes"

external ch_cast : 'a -> 'b = "%identity"
let ml_output_bytes oc b ofs len =
  CamlinternalChannel.unsafe_output (ch_cast oc) b ofs len
let ml_input ic b ofs len =
  CamlinternalChannel.unsafe_input (ch_cast ic) b ofs len

type 'a mref = { mutable contents : 'a }

let failwith msg = raise (Failure msg)
let invalid_arg msg = raise (Invalid_argument msg)

(* Optional external compression codec hook (e.g. libzstd registered by Compiler). *)
type codec = {
  compress : bytes -> int -> bytes -> int;
  decompress : bytes -> int -> int -> bytes -> int;
}

let codec_ref : codec option mref = { contents = None }

let register_codec ~compress ~decompress =
  codec_ref.contents <- Some { compress; decompress }

let clear_codec () =
  codec_ref.contents <- None

(* ---- Open-addressed pointer map for encoding ---- *)

type pmap = {
  mutable keys : int array;
  mutable vals : int array;
  mutable used : int;
}

let pmap_create () =
  { keys = array_make 256 0; vals = array_make 256 0; used = 0 }

(* Zero ends a search. Deleted keys remain in the probe chain and can be
   reused when inserting a key that was absent in the preceding lookup. *)
let pmap_slot keys key ~insert =
  let mask = array_length keys - 1 in
  let h = key * 0x9e3779b9 in
  let rec probe i =
    let stored = array_unsafe_get keys i in
    if stored = 0 || stored = key || (insert && stored < 0) then i
    else probe ((i + 1) land mask)
  in
  probe ((h lxor (h lsr 16)) land mask)

let pmap_lookup m key =
  let i = pmap_slot m.keys key ~insert:false in
  if array_unsafe_get m.keys i = 0 then -1 else array_unsafe_get m.vals i

let pmap_insert_raw keys vals key value =
  let i = pmap_slot keys key ~insert:true in
  let fresh = array_unsafe_get keys i = 0 in
  array_unsafe_set keys i key;
  array_unsafe_set vals i value;
  fresh

let pmap_insert m key value =
  let cap = array_length m.keys in
  if (m.used + 1) * 2 >= cap then begin
    let keys = array_make (cap * 2) 0 in
    let vals = array_make (cap * 2) 0 in
    let used = { contents = 0 } in
    for i = 0 to cap - 1 do
      let existing = array_unsafe_get m.keys i in
      if existing > 0 then begin
        ignore (pmap_insert_raw keys vals existing (array_unsafe_get m.vals i));
        used.contents <- used.contents + 1
      end
    done;
    m.keys <- keys;
    m.vals <- vals;
    m.used <- used.contents
  end;
  if pmap_insert_raw m.keys m.vals key value then m.used <- m.used + 1

let pmap_remove m key =
  let i = pmap_slot m.keys key ~insert:false in
  if array_unsafe_get m.keys i = key then array_unsafe_set m.keys i (-1)

(* ---- Dynamic byte buffer & encoder ---- *)

type writer = {
  mutable data : bytes;
  mutable len : int;
  seen : pmap;
  (* [seen] holds addresses. Another domain can detach a value that was
     already written, and its address must not be used again before the end. *)
  mutable held : obj_t list;
  mutable objects : int;
  mutable words32 : int64;
  mutable words64 : int64;
  no_sharing : bool;
  compat32 : bool;
  compress : bool;
}

let count_words w words32 words64 =
  w.words32 <- i64_add w.words32 (i64_of_int words32);
  w.words64 <- i64_add w.words64 (i64_of_int words64)

let grow_bytes data length capacity =
  let next = bytes_create capacity in
  CamlinternalBulkOps.blit_bytes data 0 next 0 length;
  next

let w_ensure w need =
  let current = bytes_length w.data in
  if need > current then
    let rec capacity n = if n >= need then n else capacity (n * 2) in
    w.data <- grow_bytes w.data w.len (capacity (if current = 0 then 256 else current))

let w_reserve w size =
  let pos = w.len in
  w_ensure w (pos + size);
  w.len <- pos + size;
  pos

let w_u8 w v =
  let pos = w_reserve w 1 in
  bytes_unsafe_set w.data pos (char_of_int (v land 255))

let w_be16 w v =
  let pos = w_reserve w 2 in
  bytes_unsafe_set16 w.data pos (bswap16 v)

let w_be32 w v =
  let pos = w_reserve w 4 in
  bytes_unsafe_set32 w.data pos (bswap32 v)

let w_le64 w v =
  let pos = w_reserve w 8 in
  bytes_unsafe_set64 w.data pos v

let w_be64 w v = w_le64 w (bswap64 v)

let w_code w code (v : int64) nbytes =
  w_u8 w code;
  match nbytes with
  | 1 -> w_u8 w (i64_to_int v)
  | 2 -> w_be16 w (i64_to_int v)
  | 4 -> w_be32 w (i32_of_i64 v)
  | 8 -> w_be64 w v
  | _ -> assert false

let w_bytes w src ofs n =
  if n > 0x7FFFFFFF || w.len > 0x7FFFFFFF - n then
    failwith "output_value: object too big";
  let pos = w_reserve w n in
  CamlinternalBulkOps.blit_bytes src ofs w.data pos n

let w_cstr_z w (s : string) =
  let n = CamlinternalBulkOps.string_length s in
  w_bytes w (opaque_cast s : bytes) 0 n;
  w_u8 w 0

let w_header w size tag =
  if size < 8 && tag < 16 then
    w_u8 w (0x80 + tag + (size lsl 4))
  else
    let hd = i64_or (i64_lsl (i64_of_int size) 10) (i64_of_int tag) in
    if u64_le hd 0xFFFFFFFFL then w_code w 8 hd 4
    else w_code w 0x13 hd 8

let w_int w n =
  if n >= 0 && n < 64 then w_u8 w (0x40 + n)
  else if n >= -128 && n < 128 then w_code w 0 (i64_of_int n) 1
  else if n >= -32768 && n < 32768 then w_code w 1 (i64_of_int n) 2
  else if n < -(1 lsl 30) || n >= (1 lsl 30) then
    if w.compat32 then
      failwith "output_value: integer cannot be read back on 32-bit platform"
    else w_code w 3 (i64_of_int n) 8
  else w_code w 2 (i64_of_int n) 4

let ba_elem_width kind =
  match kind with
  | 0 -> 4 | 1 -> 8 | 2 -> 1 | 3 -> 1 | 4 -> 2 | 5 -> 2 | 6 -> 4 | 7 -> 8
  | 8 -> 8 | 9 -> 8 | 10 -> 8 | 11 -> 16 | 12 -> 1 | 13 -> 2
  | _ -> 1

let ba_components kind count =
  let width = ba_elem_width kind in
  if kind = 10 || kind = 11 then count * 2, width / 2 else count, width

let ba_is_word_int kind = kind = 8 || kind = 9

let w_bigarray w v =
  let kind, layout, dims = ba_info v in
  let ndims = array_length dims in
  let raw = ba_read_bytes v in
  w_u8 w 0x18;
  w_cstr_z w "_bigarr02";
  w_be32 w (i32_of_i64 (i64_of_int ((4 + ndims) * 4)));
  w_be64 w (i64_of_int ((4 + ndims) * 8));
  w_be32 w (i32_of_i64 (i64_of_int ndims));
  w_be32 w (i32_of_i64 (i64_of_int (kind lor (layout lsl 8))));
  let count = { contents = 1 } in
  for i = 0 to ndims - 1 do
    let d = array_unsafe_get dims i in
    count.contents <- count.contents * d;
    if d < 65535 then w_be16 w d
    else (
      w_be16 w 65535;
      w_be64 w (i64_of_int d))
  done;
  let elems, width = ba_components kind count.contents in
  if ba_is_word_int kind then (
    let minv = if kind = 8 then -1073741824L else -2147483648L in
    let maxv = if kind = 8 then 1073741823L else 2147483647L in
    let out_w = { contents = 4 } in
    for i = 0 to elems - 1 do
      let x = bytes_unsafe_get64 raw (i * 8) in
      if x < minv || x > maxv then out_w.contents <- 8
    done;
    let ow = out_w.contents in
    w_u8 w (if ow = 8 then 1 else 0);
    for i = 0 to elems - 1 do
      let x = bytes_unsafe_get64 raw (i * 8) in
      if ow = 8 then w_be64 w x else w_be32 w (i32_of_i64 x)
    done)
  else
    for i = 0 to elems - 1 do
      let off = i * width in
      if width = 1 then w_u8 w (int_of_char (bytes_unsafe_get raw off))
      else if width = 2 then w_be16 w (bytes_unsafe_get16 raw off)
      else if width = 4 then w_be32 w (bytes_unsafe_get32 raw off)
      else w_be64 w (bytes_unsafe_get64 raw off)
    done;
  count_words w (6 + ndims) (6 + ndims)

let grow_slots previous count empty =
  let next = array_make (count * 2) empty in
  CamlinternalBulkOps.unsafe_array_blit previous 0 next 0 count;
  next

let encode_value_loop w (root : obj_t) =
  let st_val = { contents = array_make 256 root } in
  let st_leave = { contents = array_make 256 false } in
  let sp = { contents = 0 } in
  let push v leave =
    let i = sp.contents in
    if i = array_length st_val.contents then (
      st_val.contents <- grow_slots st_val.contents i v;
      st_leave.contents <- grow_slots st_leave.contents i false);
    array_unsafe_set st_val.contents sp.contents v;
    array_unsafe_set st_leave.contents sp.contents leave;
    sp.contents <- sp.contents + 1
  in
  push root false;
  while sp.contents > 0 do
    sp.contents <- sp.contents - 1;
    let v = array_unsafe_get st_val.contents sp.contents in
    let leave = array_unsafe_get st_leave.contents sp.contents in
    array_unsafe_set st_val.contents sp.contents (opaque_cast 0);
    if leave then pmap_remove w.seen (ptr_id v)
    else
      let kind = marshal_kind v in
      if kind = -1 then
        let n : int = opaque_cast v in
        w_int w n
      else if kind = 247 then
        invalid_arg "output_value: functional value"
      else if kind = 251 then
        invalid_arg "output_value: abstract value"
      else if (kind <= 250 && obj_size v = 0) ||
              (kind = 254 && floatarray_length (opaque_cast v) = 0) then
        w_header w 0 (if kind = 254 then 0 else kind)
      else
        let key = ptr_id v in
        let prev = pmap_lookup w.seen key in
        if prev >= 0 then (
          if w.no_sharing then invalid_arg "output_value: cyclic value with No_sharing";
          let ref_id = if w.compress then prev else w.objects - prev in
          if ref_id < 256 then w_code w 4 (i64_of_int ref_id) 1
          else if ref_id < 65536 then w_code w 5 (i64_of_int ref_id) 2
          else w_code w 6 (i64_of_int ref_id) 4)
        else (
          if not w.no_sharing then (
            pmap_insert w.seen key w.objects;
            if has_threads () then w.held <- v :: w.held;
            w.objects <- w.objects + 1);
          if kind = 252 then (
            let bs : bytes = opaque_cast v in
            let n = bytes_length bs in
            if n < 32 then w_u8 w (0x20 + n)
            else if n < 256 then w_code w 9 (i64_of_int n) 1
            else w_code w 10 (i64_of_int n) 4;
            w_bytes w bs 0 n;
            count_words w (1 + (n + 4) / 4) (1 + (n + 8) / 8))
          else if kind = 253 then (
            let f : float = opaque_cast v in
            w_u8 w 12;
            w_le64 w (i64_bits_of_float f);
            count_words w 3 2)
          else if kind = 254 then (
            let fa : floatarray = opaque_cast v in
            let n = floatarray_length fa in
            if n < 256 then w_code w 14 (i64_of_int n) 1
            else w_code w 7 (i64_of_int n) 4;
            for i = 0 to n - 1 do
              w_le64 w (i64_bits_of_float (floatarray_unsafe_get fa i))
            done;
            count_words w (1 + 2 * n) (1 + n))
          else if kind = 306 then
            w_bigarray w v
          else if kind = 300 then (
            let x : int32 = opaque_cast v in
            w_u8 w 0x19;
            w_cstr_z w "_i";
            w_be32 w x;
            count_words w 3 3)
          else if kind = 301 then (
            let x : int64 = opaque_cast v in
            w_u8 w 0x19;
            w_cstr_z w "_j";
            w_be64 w x;
            count_words w 4 3)
          else if kind = 302 then (
            let nv : nativeint = opaque_cast v in
            let x = i64_of_native nv in
            w_u8 w 0x19;
            w_cstr_z w "_n";
            if x >= -2147483648L && x <= 2147483647L then (
              w_u8 w 1;
              w_be32 w (i32_of_i64 x))
            else if w.compat32 then
              failwith "output_value: native integer cannot be read back on 32-bit platform"
            else (
              w_u8 w 2;
              w_be64 w x);
            count_words w 3 3)
          else (
            let n = obj_size v in
            w_header w n kind;
            count_words w (1 + n) (1 + n);
            if w.no_sharing then (
              pmap_insert w.seen key 0;
              push v true);
            for i = n - 1 downto 0 do
              push (obj_field v i) false
            done))
  done

let encode_vlq (v : int64) (dst : bytes) (ofs : int) : int =
  let tmp = bytes_create 10 in
  let n = { contents = 1 } in
  bytes_unsafe_set tmp 0 (char_of_int (i64_to_int (i64_and v 0x7FL)));
  let cur = { contents = i64_lsr v 7 } in
  while not (i64_eq cur.contents 0L) do
    bytes_unsafe_set tmp n.contents
      (char_of_int (i64_to_int (i64_or (i64_and cur.contents 0x7FL) 0x80L)));
    n.contents <- n.contents + 1;
    cur.contents <- i64_lsr cur.contents 7
  done;
  let k = n.contents in
  for i = 0 to k - 1 do
    bytes_unsafe_set dst (ofs + i) (bytes_unsafe_get tmp (k - 1 - i))
  done;
  k

let parse_flags (flags : 'f list) =
  let no_sh = { contents = false } in
  let compat32 = { contents = false } in
  let comp = { contents = false } in
  let rec loop = function
    | [] -> ()
    | f :: tl ->
        let tag : int = opaque_cast f in
        if tag = 0 then no_sh.contents <- true
        else if tag = 2 then compat32.contents <- true
        else if tag = 3 then comp.contents <- true;
        loop tl
  in
  loop flags;
  let has_codec = match codec_ref.contents with Some _ -> true | None -> false in
  (no_sh.contents, compat32.contents, comp.contents && has_codec)

let encode_to_bytes_len value flags : bytes * int =
  let no_sharing, compat32, compress = parse_flags flags in
  let w =
    { data = bytes_create 256; len = 20; seen = pmap_create (); held = [];
      objects = 0; words32 = 0L; words64 = 0L;
      no_sharing; compat32; compress }
  in
  encode_value_loop w (opaque_cast value);
  let payload_len = w.len - 20 in
  if compress then (
    match codec_ref.contents with
    | None -> failwith "output_value: compression failed"
    | Some codec ->
        let payload = bytes_create payload_len in
        CamlinternalBulkOps.blit_bytes w.data 20 payload 0 payload_len;
        let comp_cap = payload_len + (payload_len lsr 2) + 256 in
        let comp_buf = bytes_create comp_cap in
        let comp_len = codec.compress payload payload_len comp_buf in
        if comp_len <= 0 then failwith "output_value: compression failed";
        let hdr = bytes_create 64 in
        bytes_unsafe_set hdr 0 '\x84';
        bytes_unsafe_set hdr 1 '\x95';
        bytes_unsafe_set hdr 2 '\xa6';
        bytes_unsafe_set hdr 3 '\xbd';
        let hp = { contents = 5 } in
        hp.contents <- hp.contents + encode_vlq (i64_of_int comp_len) hdr hp.contents;
        hp.contents <- hp.contents + encode_vlq (i64_of_int payload_len) hdr hp.contents;
        hp.contents <- hp.contents + encode_vlq (i64_of_int w.objects) hdr hp.contents;
        hp.contents <- hp.contents + encode_vlq w.words32 hdr hp.contents;
        hp.contents <- hp.contents + encode_vlq w.words64 hdr hp.contents;
        let hlen = hp.contents in
        if hlen > 63 then failwith "output_value: object too big";
        bytes_unsafe_set hdr 4 (char_of_int hlen);
        let total = hlen + comp_len in
        let out = bytes_create total in
        CamlinternalBulkOps.blit_bytes hdr 0 out 0 hlen;
        CamlinternalBulkOps.blit_bytes comp_buf 0 out hlen comp_len;
        (out, total))
  else
    let end_pos = w.len in
    if end_pos > 0x7FFFFFFF || w.words32 > 0xFFFFFFFFL || w.words64 > 0xFFFFFFFFL then
      failwith "output_value: object too big";
    w.len <- 0;
    w_be32 w (i32_of_i64 0x8495A6BEL);
    w_be32 w (i32_of_i64 (i64_of_int payload_len));
    w_be32 w (i32_of_i64 (i64_of_int w.objects));
    w_be32 w (i32_of_i64 w.words32);
    w_be32 w (i32_of_i64 w.words64);
    (w.data, end_pos)

let to_bytes v flags =
  let buf, n = encode_to_bytes_len v flags in
  if bytes_length buf = n then buf
  else
    let out = bytes_create n in
    CamlinternalBulkOps.blit_bytes buf 0 out 0 n;
    out

let to_string v flags =
  bytes_unsafe_to_string (to_bytes v flags)

let to_buffer_unsafe buff ofs len v flags =
  if not (CamlinternalSlice.valid ofs len (bytes_length buff)) then
    invalid_arg "Marshal.to_buffer: index out of bounds";
  let buf, n = encode_to_bytes_len v flags in
  if n > len then failwith "Marshal.to_buffer: buffer overflow";
  CamlinternalBulkOps.blit_bytes buf 0 buff ofs n;
  n

let to_channel oc v flags =
  let buf, n = encode_to_bytes_len v flags in
  ml_output_bytes oc buf 0 n

(* ---- Decoder ---- *)

let r_u8 buf pos end_pos =
  if pos >= end_pos then failwith "input_value: truncated object";
  int_of_char (bytes_unsafe_get buf pos)

let r_u64 buf pos end_pos nbytes =
  if nbytes > end_pos - pos then failwith "input_value: truncated object";
  match nbytes with
  | 1 -> i64_of_int (int_of_char (bytes_unsafe_get buf pos))
  | 2 -> i64_of_int (bswap16 (bytes_unsafe_get16 buf pos))
  | 4 -> i64_and (i64_of_i32 (bswap32 (bytes_unsafe_get32 buf pos))) 0xFFFFFFFFL
  | 8 -> bswap64 (bytes_unsafe_get64 buf pos)
  | _ -> assert false

let r_vlq buf pos_ref limit =
  let v = { contents = 0L } in
  let rec step count =
    if count >= 10 || pos_ref.contents >= limit then failwith "input_value: bad object";
    let b = int_of_char (bytes_unsafe_get buf pos_ref.contents) in
    pos_ref.contents <- pos_ref.contents + 1;
    if not (u64_le v.contents 0x01FFFFFFFFFFFFFFL) then failwith "input_value: bad object";
    v.contents <- i64_or (i64_lsl v.contents 7) (i64_of_int (b land 0x7f));
    if (b land 0x80) = 0 then v.contents else step (count + 1)
  in
  step 0

module Header = struct
  type layout = Small | Large | Compressed of int
  type t = { size : int; bytes : int64; objects : int64; decompressed : int64 option }

  let size = function Small -> 20 | Large -> 32 | Compressed size -> size

  let layout buf ofs limit =
    let magic = r_u64 buf ofs limit 4 in
    if i64_eq magic 0x8495A6BEL then Small
    else if i64_eq magic 0x8495A6BFL then Large
    else if i64_eq magic 0x8495A6BDL then
      let size = r_u8 buf (ofs + 4) limit in
      if (size land 0xc0) <> 0 || size < 10 || size > 63 then
        failwith "input_value: bad object"
      else Compressed size
    else failwith "input_value: bad object"

  let read buf ofs limit layout =
    let size = size layout in
    if size > limit - ofs then failwith "input_value: truncated object";
    let bytes, objects, decompressed = match layout with
      | Small -> r_u64 buf (ofs + 4) limit 4, r_u64 buf (ofs + 8) limit 4, None
      | Large -> r_u64 buf (ofs + 8) limit 8, r_u64 buf (ofs + 16) limit 8, None
      | Compressed _ ->
          let pos = { contents = ofs + 5 } in
          let limit = ofs + size in
          let bytes = r_vlq buf pos limit in
          let decompressed = r_vlq buf pos limit in
          let objects = r_vlq buf pos limit in
          ignore (r_vlq buf pos limit);
          ignore (r_vlq buf pos limit);
          if pos.contents <> limit then failwith "input_value: bad object";
          bytes, objects, Some decompressed
    in
    { size; bytes; objects; decompressed }

  let parse buf ofs limit = read buf ofs limit (layout buf ofs limit)
end

let data_size_unsafe buff ofs =
  let blen = bytes_length buff in
  if ofs < 0 || ofs > blen then invalid_arg "Marshal.data_size";
  let header = Header.parse buff ofs blen in
  let len64 = header.bytes in
  let hlen64 = i64_of_int header.size in
  let limit = i64_of_int 0x3FFFFFFF in
  if not (u64_le len64 limit) || not (u64_le (i64_add len64 hlen64) limit) then
    failwith "input_value: object too large";
  i64_to_int len64 + header.size - 16

module Slots = struct
  type 'a t = { mutable cells : 'a array; empty : 'a; mutable length : int }

  let create empty = { cells = array_make 256 empty; empty; length = 0 }
  let length slots = slots.length
  let get slots index = array_unsafe_get slots.cells index

  let push slots value =
    let index = slots.length in
    if index = array_length slots.cells then slots.cells <- grow_slots slots.cells index slots.empty;
    array_unsafe_set slots.cells index value;
    slots.length <- index + 1

  let pop slots =
    let index = slots.length - 1 in
    let value = get slots index in
    array_unsafe_set slots.cells index slots.empty;
    slots.length <- index;
    value

  let iter f slots =
    for index = 0 to slots.length - 1 do f (get slots index) done

  let clear slots =
    CamlinternalBulkOps.unsafe_array_fill slots.cells 0 slots.length slots.empty;
    slots.length <- 0
end

module Decode_task = struct
  type t = SetRoot | SetSlot of obj_t * int
end

let decode_payload buf start_pos end_pos (expected64 : int64) (compressed : bool) : 'a =
  let zero = opaque_cast 0 in
  let root = { contents = zero } in
  let objs = Slots.create zero in
  let owners = Slots.create zero in
  let tasks = Slots.create Decode_task.SetRoot in
  let atoms = array_make 256 zero in
  let expected =
    if i64_eq expected64 0L then 0
    else if not (u64_le expected64 (i64_of_int 0x3FFFFFFF)) then
      failwith "input_value: object too large"
    else i64_to_int expected64
  in
  let own value shared =
    Slots.push owners value;
    if shared && expected > 0 then (
      if Slots.length objs >= expected then failwith "input_value: ill-formed message";
      Slots.push objs value)
  in
  let remember_shared value =
    let node = opaque_cast value in
    own node true;
    node
  in
  let release_objects () =
    Slots.clear owners;
    Slots.clear objs
  in
  let cleanup_on_error () =
    (* Sever partial cycles before releasing owners so ARC reclaims all nodes. *)
    Slots.iter (fun node ->
      let k = marshal_kind node in
      if k >= 0 && k <= 250 then
        let sz = obj_size node in
        for i = 0 to sz - 1 do
          obj_set_field node i zero
        done
    ) owners;
    release_objects ();
    Slots.clear tasks;
    root.contents <- zero
  in
  let pos = { contents = start_pos } in
  let get_u64 nb =
    let v = r_u64 buf pos.contents end_pos nb in
    pos.contents <- pos.contents + nb;
    v
  in
  let get_int_s nb =
    let word = get_u64 nb in
    let shift = 64 - 8 * nb in
    i64_to_int (i64_asr (i64_lsl word shift) shift)
  in
  let get_byte () =
    let byte = r_u8 buf pos.contents end_pos in
    pos.contents <- pos.contents + 1;
    byte
  in
  let read_cstr_z () =
    let first = pos.contents in
    let rec find length =
      if get_byte () = 0 then length
      else if length = 63 then failwith "input_value: unknown custom block identifier"
      else find (length + 1)
    in
    let length = find 0 in
    let out = bytes_create length in
    CamlinternalBulkOps.blit_bytes buf first out 0 length;
    bytes_unsafe_to_string out
  in
  let read_bigarray size32 size64 =
    let n64 = get_u64 4 in
    let flags64 = get_u64 4 in
    let flags = i64_to_int (i64_and flags64 0xFFFFFFFFL) in
    let kind = flags land 255 in
    let layout = (flags lsr 8) land 1 in
    if not (u64_le n64 16L) || kind >= 14 || flags <> (kind lor (layout lsl 8)) then
      failwith "input_value: invalid bigarray descriptor";
    let ndims = i64_to_int n64 in
    let exp32 = i64_of_int ((4 + ndims) * 4) in
    let exp64 = i64_of_int ((4 + ndims) * 8) in
    if (not (i64_eq size32 exp32)) || (not (i64_eq size64 exp64)) then
      failwith "input_value: invalid bigarray descriptor";
    let dims = array_make ndims 0 in
    let count = { contents = 1 } in
    for i = 0 to ndims - 1 do
      let d16 = i64_to_int (get_u64 2) in
      let d64 = if d16 = 65535 then get_u64 8 else i64_of_int d16 in
      if not (u64_le d64 (i64_of_int 0x3FFFFFFF)) then
        failwith "input_value: bigarray size overflow";
      let d = i64_to_int d64 in
      array_unsafe_set dims i d;
      if d > 0 && count.contents > (0x3FFFFFFF / 16) / d then
        failwith "input_value: bigarray size overflow";
      count.contents <- count.contents * d
    done;
    let cnt = count.contents in
    let elems, base_w = ba_components kind cnt in
    let wire_w =
      if ba_is_word_int kind then (
        let wide = get_byte () in
        if wide <> 0 && wide <> 1 then failwith "input_value: invalid bigarray integer size";
        if wide = 1 then 8 else 4)
      else base_w
    in
    if elems > (end_pos - pos.contents) / wire_w then
      failwith "input_value: truncated object";
    let raw_bytes = bytes_create (cnt * ba_elem_width kind) in
    for i = 0 to elems - 1 do
      let off = i * base_w in
      let bits = get_u64 wire_w in
      match base_w with
      | 1 -> bytes_unsafe_set raw_bytes off (char_of_int (i64_to_int bits))
      | 2 -> bytes_unsafe_set16 raw_bytes off (i64_to_int bits)
      | 4 -> bytes_unsafe_set32 raw_bytes off (i32_of_i64 bits)
      | _ ->
          let bits = if wire_w = 4 then i64_of_i32 (i32_of_i64 bits) else bits in
          bytes_unsafe_set64 raw_bytes off bits
    done;
    remember_shared (ba_of_bytes kind layout dims raw_bytes)
  in
  let read_block tag size =
    if size = 0 then
      let atom = array_unsafe_get atoms tag in
      if atom == zero then (
        let block = obj_block tag 0 in
        array_unsafe_set atoms tag block;
        own block false;
        block)
      else atom
    else
      let block =
        if tag = 0 && size > 65535 then opaque_cast (array_make size zero)
        else obj_block tag size
      in
      own block true;
      for i = size - 1 downto 0 do
        Slots.push tasks (Decode_task.SetSlot (block, i))
      done;
      block
  in
  let read_string length =
    if not (u64_le length (i64_of_int (end_pos - pos.contents))) ||
       not (u64_le length 0x3FFFFFFFL) then
      failwith "input_value: truncated object";
    let length = i64_to_int length in
    let bytes = bytes_create length in
    CamlinternalBulkOps.blit_bytes buf pos.contents bytes 0 length;
    pos.contents <- pos.contents + length;
    remember_shared bytes
  in
  let read_float little =
    let raw =
      if little then
        let offset = pos.contents in
        pos.contents <- offset + 8;
        bytes_unsafe_get64 buf offset
      else get_u64 8
    in
    float_of_i64_bits raw
  in
  let run_loop () =
    Slots.push tasks Decode_task.SetRoot;
    while Slots.length tasks > 0 do
      let task = Slots.pop tasks in
      let code = get_byte () in
      let value =
        if code >= 0x80 then read_block (code land 15) ((code lsr 4) land 7)
        else if code >= 0x40 then opaque_cast (code - 0x40)
        else if code >= 0x20 then read_string (i64_of_int (code - 0x20))
        else
          match code with
          | 0 -> opaque_cast (get_int_s 1)
          | 1 -> opaque_cast (get_int_s 2)
          | 2 -> opaque_cast (get_int_s 4)
          | 3 -> opaque_cast (i64_to_int (get_u64 8))
          | 4 | 5 | 6 | 0x14 ->
              let nb = if code = 4 then 1 else if code = 5 then 2 else if code = 6 then 4 else 8 in
              let n64 = get_u64 nb in
              if compressed then
                if not (u64_lt n64 (i64_of_int (Slots.length objs))) then
                  failwith "input_value: invalid shared reference"
                else Slots.get objs (i64_to_int n64)
              else if i64_eq n64 0L || not (u64_le n64 (i64_of_int (Slots.length objs))) then
                failwith "input_value: invalid shared reference"
              else Slots.get objs (Slots.length objs - i64_to_int n64)
          | 8 | 0x13 ->
              let hd = get_u64 (if code = 8 then 4 else 8) in
              let tag = i64_to_int (i64_and hd 255L) in
              let n64 = i64_lsr hd 10 in
              if tag >= 245 && tag <> 246 && tag <> 248 && tag <> 250 && not (i64_eq n64 0L && tag = 254) then
                failwith "input_value: unsupported block tag";
              let rem64 = i64_of_int (end_pos - pos.contents) in
              if (tag = 248 && not (u64_le 2L n64)) || not (u64_le n64 rem64) ||
                 not (u64_le n64 (i64_of_int 0x0FFFFFFF)) || (tag <> 0 && not (u64_le n64 65535L)) then
                failwith "input_value: block too large";
              read_block tag (i64_to_int n64)
          | 9 | 10 | 0x15 ->
              read_string (get_u64 (if code = 9 then 1 else if code = 10 then 4 else 8))
          | 11 | 12 ->
              if 8 > end_pos - pos.contents then failwith "input_value: truncated object";
              remember_shared (read_float (code = 12))
          | 13 | 14 | 15 | 7 | 0x16 | 0x17 ->
              let nb = if code = 13 || code = 14 then 1 else if code = 15 || code = 7 then 4 else 8 in
              let little = code = 14 || code = 7 || code = 0x17 in
              let n64 = get_u64 nb in
              let max_elems64 = i64_of_int ((end_pos - pos.contents) / 8) in
              if not (u64_le n64 max_elems64) then failwith "input_value: truncated object";
              let n = i64_to_int n64 in
              let fa = CamlinternalBulkOps.floatarray_create n in
              for i = 0 to n - 1 do
                floatarray_unsafe_set fa i (read_float little)
              done;
              remember_shared fa
          | 0x18 | 0x19 ->
              let id = read_cstr_z () in
              if code = 0x18 then (
                let s32 = get_u64 4 in
                let s64 = get_u64 8 in
                if id = "_bigarr02" then read_bigarray s32 s64
                else failwith "input_value: unknown custom block identifier")
              else if id = "_i" then
                remember_shared (i32_of_i64 (get_u64 4))
              else if id = "_j" then
                remember_shared (get_u64 8)
              else if id = "_n" then
                let sz = get_byte () in
                if sz <> 1 && sz <> 2 then failwith "input_value: ill-formed native integer"
                else
                  let bits =
                    if sz = 1 then i64_of_i32 (i32_of_i64 (get_u64 4))
                    else get_u64 8
                  in
                  remember_shared (native_of_i64 bits)
              else if id = "_bigarr02" then
                failwith "input_value: invalid custom block length"
              else failwith "input_value: unknown custom block identifier"
          | _ -> failwith "input_value: ill-formed message"
      in
      (match task with
      | SetRoot -> root.contents <- value
      | SetSlot (blk, idx) -> obj_set_field blk idx value)
    done;
    if pos.contents <> end_pos || (expected > 0 && Slots.length objs <> expected) then
      failwith "input_value: ill-formed message";
    Slots.iter (fun node ->
      if marshal_kind node = 248 then
        let oid = obj_field node 1 in
        if marshal_kind oid = -1 && (opaque_cast oid : int) >= 0 then
          obj_set_field node 1 (fresh_oo_id (opaque_cast 0))
    ) owners;
    let res = root.contents in
    release_objects ();
    opaque_cast res
  in
  try run_loop ()
  with exn ->
    cleanup_on_error ();
    raise exn

let decode_body header buf ofs len =
  match header.Header.decompressed with
  | None -> decode_payload buf ofs (ofs + len) header.objects false
  | Some size ->
      match codec_ref.contents with
      | None -> failwith "input_value: compressed object, zstd unavailable"
      | Some codec ->
          if i64_eq size 0L || not (u64_le size 0x3FFFFFFFL) then
            failwith "input_value: object too large";
          let size = i64_to_int size in
          let payload = bytes_create size in
          if codec.decompress buf ofs len payload <> 0 then
            failwith "input_value: decompression error";
          decode_payload payload 0 size header.objects true

let decode_from_slice buf ofs avail =
  let header = Header.parse buf ofs (ofs + avail) in
  if not (u64_le header.bytes (i64_of_int (avail - header.size))) then
    failwith "input_value: truncated object";
  decode_body header buf (ofs + header.size) (i64_to_int header.bytes)

let from_bytes_unsafe buff ofs =
  let blen = bytes_length buff in
  if ofs < 0 || ofs > blen then invalid_arg "Marshal.from_bytes";
  decode_from_slice buff ofs (blen - ofs)

let read_exact_chan ic dst ofs len allow_eof0 =
  let got = { contents = 0 } in
  while got.contents < len do
    let n = ml_input ic dst (ofs + got.contents) (len - got.contents) in
    if n = 0 then (
      if got.contents = 0 && allow_eof0 then raise End_of_file
      else failwith "input_value: truncated object");
    got.contents <- got.contents + n
  done

let from_channel ic =
  let hdr = bytes_create 64 in
  read_exact_chan ic hdr 0 5 true;
  let layout = Header.layout hdr 0 5 in
  let size = Header.size layout in
  read_exact_chan ic hdr 5 (size - 5) false;
  let header = Header.read hdr 0 size layout in
  if not (u64_le header.bytes 0x3FFFFFFFL) then failwith "input_value: object too large";
  let payload_len = i64_to_int header.bytes in
  (* Read in bounded chunks before committing to a large allocation so truncated
     or huge-length streams fail on EOF without multi-gigabyte allocations. *)
  let chunk = 65536 in
  let init_cap = CamlinternalSlice.take 0 payload_len chunk in
  let payload = { contents = bytes_create init_cap } in
  let total_read = { contents = 0 } in
  while total_read.contents < payload_len do
    let want = CamlinternalSlice.take total_read.contents payload_len chunk in
    let cap = bytes_length payload.contents in
    if total_read.contents + want > cap then begin
      let next = CamlinternalSlice.grow cap payload_len in
      payload.contents <- grow_bytes payload.contents total_read.contents next
    end;
    read_exact_chan ic payload.contents total_read.contents want false;
    total_read.contents <- total_read.contents + want
  done;
  decode_body header payload.contents 0 payload_len
