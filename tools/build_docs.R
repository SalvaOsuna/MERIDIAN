# GitHub Pages serves docs/ from main. Only replace it after a complete build.
build_meridian_docs <- function() {
  if (!rmarkdown::pandoc_available()) {
    pkgload::load_all(".", quiet = TRUE)
    if (!MERIDIAN:::report_pandoc_available()) stop("Pandoc is required to build the website.")
  }
  # pkgdown discovers article images in man/figures. Stage the app logo only
  # for the build so the package contains one copy.
  logo <- "man/figures/meridian-mark.png"
  if (!file.exists(logo)) {
    dir.create(dirname(logo), recursive = TRUE, showWarnings = FALSE)
    stopifnot(file.copy("inst/app/www/logo.png", logo))
    on.exit(unlink(logo), add = TRUE)
  }
  staging <- tempfile("meridian-pkgdown-")
  dir.create(staging)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  withr::with_envvar(c(RSTUDIO_PANDOC = rmarkdown::find_pandoc()$dir), {
    pkgdown::build_site(preview = FALSE, examples = TRUE, devel = FALSE,
                        override = list(destination = staging))
  })
  stopifnot(file.exists(file.path(staging, "index.html")),
            file.exists(file.path(staging, "reference", "run_app.html")))
  stopifnot(file.exists(file.path(staging, "reference", "figures", basename(logo))))
  file.create(file.path(staging, ".nojekyll"))
  # Stage the new site on the same filesystem for an atomic directory rename.
  dir.create("validation-output", showWarnings = FALSE)
  ready <- tempfile("site-", tmpdir = "validation-output")
  dir.create(ready)
  on.exit(unlink(ready, recursive = TRUE), add = TRUE)
  files <- list.files(staging, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  stopifnot(all(file.copy(files, ready, recursive = TRUE)))
  backup <- tempfile("previous-site-", tmpdir = "validation-output")
  if (dir.exists("docs")) stopifnot(file.rename("docs", backup))
  if (!file.rename(ready, "docs")) {
    if (dir.exists(backup)) file.rename(backup, "docs")
    stop("Could not replace the site in docs/.")
  }
  unlink(backup, recursive = TRUE)
  message("Documentation built in docs/.")
}
build_meridian_docs()
