options(warn = 1)
pkgload::load_all(".", quiet = TRUE)
cat("\nDependencies: Pandoc:", report_pandoc_available(), "Chrome:", tryCatch(pagedown::find_chrome(), error = function(e) conditionMessage(e)), "\n")
testthat::test_local(".", reporter = "summary", stop_on_failure = TRUE)
