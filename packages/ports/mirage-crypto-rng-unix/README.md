# Mirage Crypto Unix entropy

The Mirage Crypto 2.4.1 Unix RNG uses the upstream entropy code and the
ARC Unix leaf-call adapter from Tterm's `packaging/auth/entropy_arc.c`.
The adapter translates Unix exceptions across the ARC FFI boundary.
The default snapshot shares its pinned core and EC recipes with Tterm.

Run `ninja -j1 ocpkg_mirage_ec` to generate a P-256 key with the Unix RNG,
round-trip the public key, and check signing and verification.
