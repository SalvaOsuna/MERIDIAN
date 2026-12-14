# =============================================================================
# MERIDIAN - Export Helpers (Tables + Plots)
# =============================================================================

default_plot_cfg <- function() {
  list(
    theme_name = "theme_nature",
    font_family = "sans",
    base_size = 6.5,
    axis_title_size = 6.5,
    axis_text_size = 6,
    legend_title_size = 6.2,
    legend_text_size = 5.8,
    plot_title_size = 7,
    caption_size = 5.8,
    label_size = 2.1,
    label_face = "plain",
    label_color = "#222222",
    max_overlaps = 30,
    label_force = 1.0,
    min_seg_len = 0.1,
    segment_color = "#666666",
    segment_linetype = "solid",
    use_repel = TRUE,
    show_labels = TRUE,
    exclude_labels = character(0),
    geno_color = meridian_nature_color("signal_blue"),
    env_color = meridian_nature_color("accent_orange"),
    pos_fill = meridian_nature_color("heat_high"),
    neg_fill = meridian_nature_color("heat_low"),
    point_size = 1.8,
    point_alpha = 0.9,
    line_width = 0.8,
    arrow_size = 0.2,
    show_grid_major = FALSE,
    show_grid_minor = FALSE,
    show_legend = TRUE,
    legend_position = "right",
    show_plot_title = TRUE,
    show_axis_titles = TRUE
  )
}

customize_registered_plot <- function(p, cfg) {
  cfg <- utils::modifyList(default_plot_cfg(), cfg)
  if (inherits(p, "patchwork")) {
    for (i in seq_len(length(p))) p[[i]] <- customize_registered_plot(p[[i]], cfg)
    return(p)
  }
  layers <- lapply(p$layers, function(original) {
    layer <- ggplot2::ggproto(NULL, original)
    mapping <- if (isTRUE(layer$inherit.aes)) utils::modifyList(as.list(p$mapping), as.list(layer$mapping)) else as.list(layer$mapping)
    dat <- if (is.data.frame(layer$data)) layer$data else p$data
    environment_layer <- any(c("ENV", "env_mean", "Environment") %in% names(dat)) && !any(c("GEN", "Genotype") %in% names(dat))
    color <- if (environment_layer) cfg$env_color else cfg$geno_color
    if (inherits(layer$geom, "GeomPoint")) {
      layer$aes_params$size <- cfg$point_size
      layer$aes_params$alpha <- cfg$point_alpha
      if (is.null(mapping$colour)) layer$aes_params$colour <- color
    }
    if (any(vapply(c("GeomLine", "GeomPath", "GeomSegment", "GeomAbline"), function(cl) inherits(layer$geom, cl), logical(1)))) {
      layer$aes_params$linewidth <- cfg$line_width
      if (!is.null(layer$geom_params$arrow)) layer$geom_params$arrow <- grid::arrow(length = grid::unit(cfg$arrow_size, "cm"))
      if (is.null(mapping$colour) && environment_layer) layer$aes_params$colour <- color
    }
    is_label <- inherits(layer$geom, "GeomText") || inherits(layer$geom, "GeomTextRepel") || inherits(layer$geom, "GeomLabelRepel") || inherits(layer$geom, "GeomLabel")
    if (is_label) {
      if (!isTRUE(cfg$show_labels)) return(NULL)
      layer$aes_params$size <- cfg$label_size
      layer$aes_params$fontface <- cfg$label_face
      layer$aes_params$family <- cfg$font_family
      layer$aes_params$colour <- cfg$label_color
      # Exclusions remove annotations only, never the plotted observations.
      if (length(cfg$exclude_labels) && is.data.frame(dat) && !is.null(mapping$label)) {
        labels <- rlang::eval_tidy(mapping$label, data = dat)
        layer$data <- dat[!(as.character(labels) %in% cfg$exclude_labels), , drop = FALSE]
      }
      if (inherits(layer$geom, "GeomTextRepel") || inherits(layer$geom, "GeomLabelRepel")) {
        layer$geom_params$max.overlaps <- cfg$max_overlaps
        layer$geom_params$force <- cfg$label_force
        layer$geom_params$min.segment.length <- cfg$min_seg_len
        layer$aes_params$segment.colour <- cfg$segment_color
        layer$aes_params$segment.linetype <- cfg$segment_linetype
        if (!isTRUE(cfg$use_repel)) {
          layer$geom <- ggplot2::GeomText
          layer$geom_params <- list(na.rm = TRUE, check_overlap = TRUE)
        }
      }
    }
    layer
  })
  p$layers <- Filter(Negate(is.null), layers)
  # Preserve discrete group colours; recolour continuous signed heatmaps only.
  fill <- p$scales$get_scales("fill")
  if (!is.null(fill) && identical(fill$call[[1L]], quote(ggplot2::scale_fill_gradient2))) {
    p$scales <- p$scales$clone()
    p$scales$scales <- Filter(function(s) !"fill" %in% s$aesthetics, p$scales$scales)
    p <- p + scale_fill_meridian_diverging(low = cfg$neg_fill, high = cfg$pos_fill, midpoint = 0)
  }
  apply_common_theme_controls(p, cfg)
}

parse_label_exclusions <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) return(character(0))
  out <- trimws(unlist(strsplit(x, ",")))
  out[nzchar(out)]
}

base_theme_from_name <- function(name, base_size = 12, base_family = "sans") {
  switch(
    name %||% "theme_nature",
    "theme_nature" = theme_meridian_nature(base_size = base_size, base_family = base_family),
    "theme_bw" = ggplot2::theme_bw(base_size = base_size, base_family = base_family),
    "theme_classic" = ggplot2::theme_classic(base_size = base_size, base_family = base_family),
    "theme_minimal" = ggplot2::theme_minimal(base_size = base_size, base_family = base_family),
    "theme_void" = ggplot2::theme_void(base_size = base_size, base_family = base_family),
    theme_meridian_nature(base_size = base_size, base_family = base_family)
  )
}

apply_common_theme_controls <- function(p, cfg) {
  cfg <- utils::modifyList(default_plot_cfg(), cfg)
  th <- base_theme_from_name(cfg$theme_name, cfg$base_size, cfg$font_family)
  p +
    th +
    ggplot2::theme(
      axis.title = ggplot2::element_text(size = cfg$axis_title_size, family = cfg$font_family),
      axis.text = ggplot2::element_text(size = cfg$axis_text_size, family = cfg$font_family),
      legend.title = ggplot2::element_text(size = cfg$legend_title_size, family = cfg$font_family),
      legend.text = ggplot2::element_text(size = cfg$legend_text_size, family = cfg$font_family),
      plot.caption = ggplot2::element_text(size = cfg$caption_size, family = cfg$font_family),
      panel.grid.major = if (isTRUE(cfg$show_grid_major)) ggplot2::element_line(linewidth = 0.2, colour = meridian_nature_color("neutral_light")) else ggplot2::element_blank(),
      panel.grid.minor = if (isTRUE(cfg$show_grid_minor)) ggplot2::element_line() else ggplot2::element_blank(),
      legend.position = if (isTRUE(cfg$show_legend)) cfg$legend_position else "none",
      plot.title = if (isTRUE(cfg$show_plot_title)) ggplot2::element_text(size = cfg$plot_title_size, family = cfg$font_family, face = "bold") else ggplot2::element_blank(),
      axis.title.x = if (isTRUE(cfg$show_axis_titles)) ggplot2::element_text(size = cfg$axis_title_size, family = cfg$font_family) else ggplot2::element_blank(),
      axis.title.y = if (isTRUE(cfg$show_axis_titles)) ggplot2::element_text(size = cfg$axis_title_size, family = cfg$font_family) else ggplot2::element_blank()
    )
}

add_label_layer <- function(p, data, x, y, label, cfg, color = NULL) {
  if (!isTRUE(cfg$show_labels) || is.null(data) || nrow(data) == 0) return(p)
  excl <- cfg$exclude_labels %||% character(0)
  if (length(excl) > 0) {
    data <- data[!(as.character(data[[label]]) %in% excl), , drop = FALSE]
  }
  if (nrow(data) == 0) return(p)

  aes_map <- ggplot2::aes(x = .data[[x]], y = .data[[y]], label = .data[[label]])
  if (isTRUE(cfg$use_repel)) {
    p + ggrepel::geom_text_repel(
      data = data, mapping = aes_map,
      size = cfg$label_size, color = color %||% cfg$label_color, fontface = cfg$label_face,
      max.overlaps = cfg$max_overlaps, force = cfg$label_force,
      min.segment.length = cfg$min_seg_len,
      segment.color = cfg$segment_color, segment.linetype = cfg$segment_linetype,
      inherit.aes = FALSE
    )
  } else {
    p + ggplot2::geom_text(
      data = data, mapping = aes_map,
      size = cfg$label_size, color = color %||% cfg$label_color, fontface = cfg$label_face,
      inherit.aes = FALSE, check_overlap = TRUE
    )
  }
}

write_table_excel_with_metadata <- function(df, file, table_name, metadata) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Cover")
  openxlsx::addWorksheet(wb, "Data")

  meta_df <- data.frame(
    Field = names(metadata),
    Value = vapply(metadata, function(x) paste(x, collapse = ", "), character(1)),
    stringsAsFactors = FALSE
  )

  openxlsx::writeData(wb, "Cover", x = data.frame(Report = "MERIDIAN Table Export", stringsAsFactors = FALSE), startRow = 1, colNames = FALSE)
  openxlsx::writeData(wb, "Cover", x = data.frame(Table = table_name, stringsAsFactors = FALSE), startRow = 3, colNames = FALSE)
  openxlsx::writeData(wb, "Cover", x = meta_df, startRow = 5)

  header_style <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#DCE6F1", halign = "center", border = "Bottom")
  odd_style <- openxlsx::createStyle(fgFill = "#FFFFFF")
  even_style <- openxlsx::createStyle(fgFill = "#F7F9FC")

  openxlsx::addStyle(wb, "Cover", header_style, rows = 5, cols = 1:2, gridExpand = TRUE)

  openxlsx::writeData(wb, "Data", x = df, startRow = 1, colNames = TRUE)
  openxlsx::addStyle(wb, "Data", header_style, rows = 1, cols = seq_len(ncol(df)), gridExpand = TRUE)
  if (nrow(df) > 0) {
    odd_rows <- seq(2, nrow(df) + 1, by = 2)
    even_rows <- if (nrow(df) >= 2) seq(3, nrow(df) + 1, by = 2) else integer()
    if (length(odd_rows) > 0) openxlsx::addStyle(wb, "Data", odd_style, rows = odd_rows, cols = seq_len(ncol(df)), gridExpand = TRUE)
    if (length(even_rows) > 0) openxlsx::addStyle(wb, "Data", even_style, rows = even_rows, cols = seq_len(ncol(df)), gridExpand = TRUE)
  }
  openxlsx::setColWidths(wb, "Cover", cols = 1:2, widths = c(28, 60))
  openxlsx::setColWidths(wb, "Data", cols = seq_len(ncol(df)), widths = "auto")

  openxlsx::saveWorkbook(wb, file = file, overwrite = TRUE)
}

# Cairo may be compiled into R but unavailable on macOS without XQuartz.
pdf_device <- function(filename, width, height, bg, ..., cairo = grDevices::cairo_pdf) {
  if (capabilities("cairo")) {
    before <- grDevices::dev.cur()
    tryCatch(suppressWarnings(cairo(filename, width, height, bg = bg, ...)),
             error = function(e) NULL)
    if (grDevices::dev.cur() != before) return(invisible(NULL))
  }
  grDevices::pdf(file = filename, width = width, height = height, bg = bg, ...)
}

save_ggplot_by_format <- function(plot_obj, file, format, width, height, dpi) {
  fmt <- toupper(format %||% "PNG")
  device <- switch(fmt,
    PDF = pdf_device,
    SVG = svglite::svglite,
    PNG = ragg::agg_png,
    TIFF = ragg::agg_tiff,
    stop("Unsupported figure format: ", fmt)
  )
  args <- if (fmt == "TIFF") list(compression = "lzw") else list()
  do.call(ggplot2::ggsave, c(list(filename = file, plot = plot_obj,
    device = device, width = width, height = height, dpi = dpi, bg = "white"), args))
  if (!file.exists(file) || !file.size(file)) stop("Could not write ", fmt, " figure.")
  invisible(file)
}

make_gge_static_plot <- function(gge_model, trait, cfg) {
  g <- gge_model[[trait]] %||% gge_model[[1]]
  gen_df <- data.frame(label = g$labelgen, PC1 = g$coordgen[, 1], PC2 = g$coordgen[, 2], type = "Genotype")
  env_df <- data.frame(label = g$labelenv, PC1 = g$coordenv[, 1], PC2 = g$coordenv[, 2], type = "Environment")
  base <- ggplot2::ggplot() +
    ggplot2::geom_point(data = gen_df, ggplot2::aes(PC1, PC2), color = cfg$geno_color, size = cfg$point_size, alpha = cfg$point_alpha) +
    ggplot2::geom_segment(data = env_df, ggplot2::aes(x = 0, y = 0, xend = PC1, yend = PC2),
      color = cfg$env_color, linewidth = cfg$line_width,
      arrow = ggplot2::arrow(length = grid::unit(cfg$arrow_size, "cm"))) +
    ggplot2::geom_point(data = env_df, ggplot2::aes(PC1, PC2), color = cfg$env_color, size = cfg$point_size + 0.7, alpha = cfg$point_alpha) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = paste0("GGE Biplot - ", trait),
      x = paste0("PC1 (", round(g$varexpl[1], 1), "%)"),
      y = paste0("PC2 (", round(g$varexpl[2], 1), "%)")
    )

  base <- add_label_layer(base, gen_df, "PC1", "PC2", "label", cfg, cfg$geno_color)
  base <- add_label_layer(base, env_df, "PC1", "PC2", "label", cfg, cfg$env_color)
  apply_common_theme_controls(base, cfg)
}
