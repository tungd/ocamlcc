include module type of struct include Ocpkg_types.Schema end

val project : Package_name.t -> manifest

val parse_manifest : string -> (manifest, string) result
val print_manifest : manifest -> string
val parse_snapshot : string -> (recipe list, string) result
val print_snapshot : recipe list -> string
val recipe_source_digest : recipe -> Sha256.t
val parse_contract_index : string -> (contract_index_entry list, string) result
val print_contract_index : contract_index_entry list -> string
val parse_lock : string -> (lock, string) result
val print_lock : lock -> string
