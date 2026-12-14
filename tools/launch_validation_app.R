args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  lib <- normalizePath(args[[1]], mustWork = TRUE)
  .libPaths(c(lib, .libPaths()))
  stopifnot(nzchar(system.file(package = "MERIDIAN", lib.loc = lib)))
} else {
  pkgload::load_all(".", quiet = TRUE)
}
options(shiny.launch.browser = FALSE, shiny.port = as.integer(Sys.getenv("MERIDIAN_VALIDATION_PORT", "3876")), shiny.host = "127.0.0.1")
shiny::runApp(MERIDIAN::run_app())
