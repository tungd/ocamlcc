module P256 = Mirage_crypto_ec.P256.Dsa

let () =
  Mirage_crypto_rng_unix.use_default ();
  let key, public_key = P256.generate () in
  let public_key =
    match P256.pub_of_octets (P256.pub_to_octets public_key) with
    | Ok key -> key
    | Error _ -> failwith "P-256 public key round-trip failed"
  in
  let digest text = Digestif.SHA256.(to_raw_string (digest_string text)) in
  let message = digest "ARC P-256 fixture" in
  let signature = P256.sign ~key message in
  assert (P256.verify ~key:public_key signature message);
  assert (not (P256.verify ~key:public_key signature (digest "different message")))
