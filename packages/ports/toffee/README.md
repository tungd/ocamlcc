# toffee port

Vendored from the monorepo's toffee pin (matrix monorepo,
toffee 0.1.0).  The upstream dune sub-libraries (toffee.geometry,
toffee.style, toffee.tree, toffee.compute.*) are unwrapped, top-level
modules, staged flat here under the wrapped Toffee facade.  One
basename collision (style/alignment.ml vs compute/grid/alignment.ml)
is resolved by renaming the grid-local module to
Compute_grid_alignment and rewriting its uses inside compute_grid.
