# mosaic_ui port

Vendored from the monorepo's mosaic pin (matrix monorepo,
mosaic 0.1.0): the mosaic.ui library including its renderables
(box, canvas, code, diff, markdown, table, tree, textarea, ...)
under the wrapped Mosaic_ui facade.  Depends on the toffee, cmarkit,
and matrix ports.  Upstream's bare references to matrix's wrapped
sub-libraries (Ansi, Input, Grid, Screen) are qualified through the
Matrix facade in this port; mosaic_ui's own Text module (from
renderables/text.ml) keeps its bare name.
