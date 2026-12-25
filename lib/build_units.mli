include module type of struct include Build_units_types end

val compile : ?verification:Proof_diagnostics.t -> Request.t -> (compiled, string) result
