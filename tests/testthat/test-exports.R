test_that("Excel supports zero, one and many rows and uploaded filenames", {
  for (n in c(0L, 1L, 5L)) {
    d <- data.frame(Genotype = paste0("G", seq_len(5))[seq_len(n)], Value = seq_len(n))
    path <- tempfile(fileext = ".xlsx")
    write_table_excel_with_metadata(d, path, "Test", list(Trait = "Yield"))
    expect_true(file.info(path)$size > 0)
    back <- openxlsx::read.xlsx(path, sheet = "Data")
    expect_equal(nrow(back), n)
    expect_equal(names(back), names(d))
  }
  path <- tempfile(); openxlsx::write.xlsx(data.frame(x = 1:3), path)
  expect_equal(read_met_file(path, filename = "uploaded.xlsx")$x, 1:3)
})

test_that("all graph formats and compositions write valid files", {
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 4:6), ggplot2::aes(x, y)) + ggplot2::geom_point()
  composed <- compose_patchwork_figure(list(a = p, b = p), c("a", "b"), list(auto_labels = TRUE))
  for (fmt in c("PNG", "PDF", "SVG", "TIFF")) {
    path <- tempfile(fileext = paste0(".", tolower(fmt)))
    save_ggplot_by_format(composed, path, fmt, 5, 3, 100)
    expect_gt(file.info(path)$size, 100)
    header <- readBin(path, "raw", n = 4)
    expected <- switch(fmt, PNG = as.raw(c(137, 80, 78, 71)), PDF = charToRaw("%PDF"),
      SVG = charToRaw("<?xm"), TIFF = as.raw(c(73, 73, 42, 0)))
    expect_equal(header, expected)
  }
})

test_that("reports contain all selected items with escaped text and truthful methods", {
  skip_if_not(report_pandoc_available(), "Pandoc is not installed")
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 2:4), ggplot2::aes(x, y)) + ggplot2::geom_point()
  params <- list(report_title = "Export validation", author = "Test", institution = "Test", notes = "<script>bad</script>",
    include_date = FALSE, sections = c("Data Description", "Methods Description"),
    tables = list("SpATS selected table" = data.frame(Genotype = "G1", Mean = 5)),
    plots = list("Composed figure" = compose_patchwork_figure(list(a = p, b = p), c("a", "b"), list())),
    methods_text = build_methods_text(example_bundle(), items = list()), meta = list(n_gen = 20))
  path <- tempfile(fileext = ".html")
  render_meridian_report(path, "HTML", params)
  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(html, "SpATS selected table", fixed = TRUE)
  expect_match(html, "Composed figure", fixed = TRUE)
  expect_match(html, "data:image/png;base64", fixed = TRUE)
  expect_match(html, "&lt;script&gt;bad&lt;/script&gt;", fixed = TRUE)
  expect_match(html, "No fitted analyses", fixed = TRUE)
})

test_that("a missing Cairo device falls back to a real PDF", {
  for (missing in list(function(...) NULL, function(...) stop("Cairo unavailable"))) {
    file <- tempfile(fileext = ".pdf")
    pdf_device(file, 4, 3, "white", cairo = missing)
    tryCatch(graphics::plot(1:3), finally = grDevices::dev.off())
    expect_identical(readBin(file, "raw", n = 4), charToRaw("%PDF"))
  }
})

test_that("a failed refresh or dataset change cannot leave an old report available", {
  bundle <- shiny::reactiveVal(example_bundle())
  data_result <- list(data_bundle = bundle)
  local_mocked_bindings(render_meridian_report = function(output_file, output_format, params, ...) {
    if (params$report_title == "fail") stop("Test rendering failure")
    writeLines(params$report_title, output_file)
  })
  shiny::testServer(mod_reports_server, args = list(data_result = data_result), {
    session$flushReact()
    session$setInputs(report_title = "first", report_format = "HTML", generate_report = 1)
    first <- report_file()
    expect_true(file.exists(first))
    session$setInputs(report_title = "fail", generate_report = 2)
    expect_false(file.exists(first))
    expect_null(report_file())
    session$setInputs(report_title = "second", generate_report = 3)
    second <- report_file()
    changed <- example_bundle()
    changed$data$GrainYield[1] <- 100
    bundle(changed)
    session$flushReact()
    expect_false(file.exists(second))
    expect_null(report_file())
  })
})
