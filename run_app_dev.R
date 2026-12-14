# Run from the project root. Package dependencies must already be installed.
pkgload::load_all(".")
shiny::runApp(MERIDIAN::run_app())
