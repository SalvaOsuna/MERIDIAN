# =============================================================================
# MERIDIAN — Patchwork Figure Composer Helpers
# =============================================================================

parse_num_ratio <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) return(NULL)
  parts <- trimws(unlist(strsplit(x, ",")))
  vals <- suppressWarnings(as.numeric(parts))
  vals <- vals[!is.na(vals) & vals > 0]
  if (length(vals) == 0) NULL else vals
}

map_tag_levels <- function(style) {
  switch(
    style %||% "A/B/C",
    "A/B/C" = "A",
    "a/b/c" = "a",
    "1/2/3" = "1",
    "(A)/(B)/(C)" = "A",
    "(a)/(b)/(c)" = "a",
    "A"
  )
}

compose_patchwork_figure <- function(plot_list, selected_ids, cfg) {
  selected_ids <- selected_ids[selected_ids %in% names(plot_list)]
  if (length(selected_ids) < 2) stop("Select at least two plots for composition.")

  plots <- lapply(selected_ids, function(id) {
    p <- plot_list[[id]]
    if (inherits(p, "patchwork")) {
      patchwork::wrap_elements(full = p)
    } else {
      p
    }
  })
  widths <- parse_num_ratio(cfg$width_ratios)
  heights <- parse_num_ratio(cfg$height_ratios)

  op <- cfg$operator %||% "+"
  ncol <- max(1, as.integer(cfg$ncol %||% 2))
  nrow <- cfg$nrow
  nrow <- if (is.null(nrow) || is.na(nrow) || nrow < 1) NULL else as.integer(nrow)
  byrow <- isTRUE(cfg$byrow)

  design <- trimws(cfg$design %||% "")
  if (nzchar(design)) {
    letters_used <- unique(strsplit(gsub("[^A-Za-z]", "", design), "")[[1]])
    if (length(letters_used) != length(plots)) {
      stop("Custom design must use one unique letter for each selected plot.")
    }
  }

  composed <- if (nzchar(design)) {
    patchwork::wrap_plots(plots, design = design)
  } else if (op == "|") {
    patchwork::wrap_plots(plots, nrow = 1)
  } else if (op == "/") {
    patchwork::wrap_plots(plots, ncol = 1)
  } else {
    patchwork::wrap_plots(plots, ncol = ncol, nrow = nrow, byrow = byrow)
  }

  composed <- composed + patchwork::plot_layout(
    ncol = if (nzchar(design) || op == "|") NULL else if (op == "/") 1 else ncol,
    nrow = if (nzchar(design) || op == "/") NULL else if (op == "|") 1 else nrow,
    byrow = byrow,
    widths = widths,
    heights = heights,
    guides = if (isTRUE(cfg$collect_guides)) "collect" else "keep",
    axes = cfg$axes %||% "keep",
    axis_titles = cfg$axis_titles %||% "keep"
  )

  if (isTRUE(cfg$auto_labels)) {
    tag_levels <- map_tag_levels(cfg$label_style)
    tag_pos <- if ((cfg$label_position %||% "top-left") == "top-right") c(1, 1) else c(0, 1)
    composed <- composed + patchwork::plot_annotation(
      tag_levels = tag_levels,
      tag_prefix = paste0(cfg$tag_prefix %||% "", if (startsWith(cfg$label_style %||% "A", "(")) "(" else ""),
      tag_suffix = paste0(if (startsWith(cfg$label_style %||% "A", "(")) ")" else "", cfg$tag_suffix %||% ""),
      tag_sep = cfg$tag_sep %||% ""
    ) &
      ggplot2::theme(
        plot.tag = ggplot2::element_text(
          size = cfg$label_size %||% 8,
          face = cfg$label_face %||% "bold",
          colour = cfg$label_color %||% "#111111"
        ),
        plot.tag.position = tag_pos
      )
  }

  composed <- composed + patchwork::plot_annotation(
    title = cfg$title %||% NULL,
    subtitle = cfg$subtitle %||% NULL,
    caption = cfg$caption %||% NULL,
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = cfg$title_hjust %||% 0,
        size = cfg$title_size %||% NULL,
        face = cfg$title_face %||% "bold"
      ),
      plot.subtitle = ggplot2::element_text(hjust = cfg$title_hjust %||% 0),
      plot.caption = ggplot2::element_text(hjust = cfg$caption_hjust %||% 1),
      plot.margin = ggplot2::margin(
        cfg$outer_margin %||% 8,
        cfg$outer_margin %||% 8,
        cfg$outer_margin %||% 8,
        cfg$outer_margin %||% 8
      )
    )
  )

  if (isTRUE(cfg$shared_theme)) {
    shared_theme <- switch(
      cfg$shared_theme_name %||% "theme_nature",
      "theme_nature" = theme_meridian_nature(base_family = cfg$shared_font_family %||% "sans",
                                             base_size = cfg$shared_base_size %||% 6.5),
      "theme_bw" = ggplot2::theme_bw(base_family = cfg$shared_font_family %||% "sans",
                                     base_size = cfg$shared_base_size %||% 6.5),
      "theme_classic" = ggplot2::theme_classic(base_family = cfg$shared_font_family %||% "sans",
                                               base_size = cfg$shared_base_size %||% 6.5),
      "theme_void" = ggplot2::theme_void(base_family = cfg$shared_font_family %||% "sans",
                                         base_size = cfg$shared_base_size %||% 6.5),
      theme_meridian_nature(base_family = cfg$shared_font_family %||% "sans",
                            base_size = cfg$shared_base_size %||% 6.5)
    )
    composed <- composed &
      shared_theme &
      ggplot2::theme(
        legend.position = cfg$shared_legend_position %||% "right",
        panel.grid.major = if (isTRUE(cfg$shared_grid_major)) ggplot2::element_line() else ggplot2::element_blank(),
        panel.grid.minor = if (isTRUE(cfg$shared_grid_minor)) ggplot2::element_line() else ggplot2::element_blank()
      )
  }

  composed
}

check_composer_warnings <- function(plot_objs) {
  if (length(plot_objs) <= 1) return(character(0))
  has_fixed <- vapply(plot_objs, function(p) inherits(p$coordinates, "CoordFixed"), logical(1))
  warns <- character(0)
  if (any(has_fixed) && !all(has_fixed)) {
    warns <- c(warns, "Some selected panels use fixed aspect ratio while others do not. Layout may look uneven.")
  }
  warns
}

export_panels_zip <- function(plot_list, selected_ids, cfg, zip_file) {
  dir.create(dirname(zip_file), recursive = TRUE, showWarnings = FALSE)
  tmp_dir <- tempfile("meridian_panels_")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  ext <- tolower(cfg$format %||% "png")
  files <- c()
  for (id in selected_ids) {
    if (!id %in% names(plot_list)) next
    safe_id <- gsub("[^A-Za-z0-9_\\-]+", "_", id)
    f <- file.path(tmp_dir, paste0(safe_id, ".", ext))
    save_ggplot_by_format(
      plot_obj = plot_list[[id]],
      file = f,
      format = cfg$format,
      width = cfg$width,
      height = cfg$height,
      dpi = cfg$dpi
    )
    files <- c(files, f)
  }
  if (length(files) == 0) stop("No panel files generated.")
  zip::zipr(zip_file, files = basename(files), root = tmp_dir, recurse = FALSE)
}
