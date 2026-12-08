# Disable Shiny's automatic sourcing of the R/ directory.
#
# app.R already sources R/global.R, R/ui.R, R/server.R and R/modules/*.R
# explicitly, in a deliberate order. Shiny >= 1.5 ALSO auto-sources the
# top-level R/*.R files on startup (shiny.autoload.r defaults TRUE), so
# without this option global.R and ui.R run twice on every launch — the
# REDCap project probe + store reset fire twice, and the bslib theme (incl.
# the Inter Google font) is compiled/downloaded twice. Turning autoload off
# leaves app.R's explicit sourcing as the single path. (Modules live in
# R/modules/, which autoload does not recurse into, so app.R must keep
# sourcing them — hence we disable autoload rather than drop app.R's calls.)
options(shiny.autoload.r = FALSE)
