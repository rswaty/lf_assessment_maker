# Print-ready static maps from categorical map-kit rasters (ggplot2 + patchwork).
# Auto landscape vs portrait from AOI aspect; roomy legend; scale + metadata in footer.

wrap_legend_label <- function(x, width = 30) {
  vapply(
    x,
    function(s) paste(strwrap(as.character(s), width = width), collapse = "\n"),
    character(1),
    USE.NAMES = FALSE
  )
}

# Prefer shorter succession labels when DESCRIPTION is long (no wrapping here).
shorten_class_labels <- function(cls) {
  labs <- as.character(cls$label)
  long <- nchar(labs) > 48 & grepl(" — ", labs, fixed = TRUE)
  if (any(long)) {
    parts <- strsplit(labs[long], " — ", fixed = TRUE)
    labs[long] <- vapply(parts, function(p) {
      if (length(p) < 2) return(p[[1]])
      desc <- p[[2]]
      if (nchar(desc) > 36) desc <- paste0(substr(desc, 1, 34), "…")
      paste0(p[[1]], " — ", desc)
    }, character(1))
  }
  labs
}

# Nice round scale length (~20% of AOI width), US-friendly miles.
nice_scale_miles <- function(width_m) {
  width_mi <- width_m / 1609.344
  target <- width_mi * 0.22
  opts <- c(0.5, 1, 2, 3, 4, 5, 8, 10, 15, 20, 25, 30, 40, 50, 75, 100, 150, 200)
  opts[[which.min(abs(opts - target))]]
}

#' Footer panel: left-aligned scale bar (true map units) + source credit.
footer_with_scale <- function(aoi_sf, credit, layout) {
  bb <- sf::st_bbox(aoi_sf)
  width_m <- as.numeric(bb["xmax"] - bb["xmin"])
  miles <- nice_scale_miles(width_m)
  # Map panel width on the page (legend eats space in landscape)
  map_frac <- if (identical(layout$legend_side, "right")) {
    1.7 / (1.7 + 1)
  } else {
    1
  }
  map_width_in <- layout$page_width * map_frac * 0.92
  bar_in <- (miles * 1609.344 / width_m) * map_width_in
  bar_in <- max(1.0, min(bar_in, layout$page_width * 0.32))
  bar_npc <- bar_in / layout$page_width

  x0 <- 0.02
  x1 <- x0 + bar_npc
  y0 <- 0.55
  y1 <- 0.68
  mid <- (x0 + x1) / 2
  # Grey (not white) so the right half stays visible on a white page
  segs <- data.frame(
    xmin = c(x0, mid),
    xmax = c(mid, x1),
    ymin = y0,
    ymax = y1,
    fill = c("#1C2421", "#C8CEC9"),
    stringsAsFactors = FALSE
  )
  ticks <- data.frame(
    x = c(x0, x1),
    lab = c("0", paste0(format(miles, trim = TRUE), " mi")),
    stringsAsFactors = FALSE
  )
  tick_lines <- data.frame(
    x = c(x0, mid, x1),
    y = y0,
    yend = y0 - 0.06,
    stringsAsFactors = FALSE
  )

  ggplot2::ggplot() +
    ggplot2::geom_rect(
      data = segs,
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax),
      fill = segs$fill,
      color = NA
    ) +
    ggplot2::annotate(
      "rect",
      xmin = x0, xmax = x1, ymin = y0, ymax = y1,
      fill = NA, color = "#1C2421", linewidth = 0.45
    ) +
    ggplot2::geom_segment(
      data = tick_lines,
      ggplot2::aes(x = .data$x, xend = .data$x, y = .data$y, yend = .data$yend),
      color = "#1C2421",
      linewidth = 0.4
    ) +
    ggplot2::geom_text(
      data = ticks,
      ggplot2::aes(x = .data$x, y = 0.28, label = .data$lab),
      hjust = 0.5,
      size = 3.0,
      color = "#1C2421"
    ) +
    ggplot2::annotate(
      "text",
      x = 0.02,
      y = 0.04,
      label = credit,
      hjust = 0,
      vjust = 0,
      size = 2.85,
      color = "#5C6B64"
    ) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.margin = ggplot2::margin(2, 14, 6, 14),
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}

page_layout_for_aoi <- function(aoi_sf) {
  bb <- sf::st_bbox(aoi_sf)
  width_m <- as.numeric(bb["xmax"] - bb["xmin"])
  height_m <- as.numeric(bb["ymax"] - bb["ymin"])
  aspect <- width_m / max(height_m, 1e-6)
  # Slight bias to landscape; portrait when clearly taller
  if (aspect < 0.85) {
    list(
      orientation = "portrait",
      page_width = 8.5,
      page_height = 11,
      legend_side = "bottom",
      legend_ncol = 2L,
      map_height = 0.62,
      legend_wrap = 24
    )
  } else {
    list(
      orientation = "landscape",
      page_width = 11,
      page_height = 8.5,
      legend_side = "right",
      legend_ncol = 1L,
      map_height = 0.78,
      legend_wrap = 26
    )
  }
}

build_one_print_map <- function(tif_path, classes_csv, aoi_sf, title, subtitle, credit,
                                out_png, out_pdf = NULL, layout = NULL) {
  suppressPackageStartupMessages({
    library(terra)
    library(sf)
    library(ggplot2)
  })
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    stop("Package 'patchwork' is required for print maps", call. = FALSE)
  }

  r <- terra::rast(tif_path)
  cls <- utils::read.csv(classes_csv, stringsAsFactors = FALSE)
  cls <- cls[order(cls$value), , drop = FALSE]

  aoi <- sf::st_transform(aoi_sf, terra::crs(r))
  if (is.null(layout)) layout <- page_layout_for_aoi(aoi)

  # Shorten long labels, then wrap for legend readability
  cls$legend <- wrap_legend_label(
    shorten_class_labels(cls),
    width = layout$legend_wrap
  )

  df <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE)
  val_col <- names(df)[3]
  df$code <- factor(df[[val_col]], levels = cls$value, labels = cls$legend)
  cols <- stats::setNames(as.character(cls$color), cls$legend)
  n_class <- nrow(cls)

  # Generous legend metrics (avoid scrunch)
  key_h <- if (layout$legend_side == "right") 0.85 else 0.7
  text_size <- if (n_class > 10) 8.5 else 9.5
  space_y <- if (layout$legend_side == "right") 0.55 else 0.45
  legend_theme <- ggplot2::theme(
    legend.position = "none", # assembled separately
    legend.text = ggplot2::element_text(
      size = text_size, lineheight = 1.25, color = "#1C2421",
      margin = ggplot2::margin(t = 6, b = 6)
    ),
    legend.key.height = grid::unit(key_h, "cm"),
    legend.key.width = grid::unit(0.7, "cm"),
    legend.spacing.y = grid::unit(space_y, "cm"),
    legend.spacing.x = grid::unit(0.7, "cm"),
    legend.margin = ggplot2::margin(8, 10, 8, 10)
  )

  p_map <- ggplot2::ggplot() +
    ggplot2::geom_raster(
      data = df,
      ggplot2::aes(x = .data$x, y = .data$y, fill = .data$code)
    ) +
    ggplot2::geom_sf(data = aoi, fill = NA, color = "#1C2421", linewidth = 0.45) +
    ggplot2::scale_fill_manual(values = cols, name = NULL, drop = FALSE) +
    ggplot2::coord_sf(expand = FALSE) +
    ggplot2::theme_void(base_size = 11) +
    legend_theme +
    ggplot2::theme(
      plot.margin = ggplot2::margin(4, 4, 4, 4),
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        ncol = layout$legend_ncol,
        byrow = TRUE,
        override.aes = list(linewidth = 0)
      )
    )

  # Invisible full legend plot to extract grob with desired guide settings
  p_leg_src <- p_map +
    ggplot2::theme(
      legend.position = "right",
      legend.text = ggplot2::element_text(
        size = text_size, lineheight = 1.25, color = "#1C2421",
        margin = ggplot2::margin(t = 6, b = 6)
      ),
      legend.key.height = grid::unit(key_h, "cm"),
      legend.key.width = grid::unit(0.7, "cm"),
      legend.spacing.y = grid::unit(space_y, "cm"),
      legend.spacing.x = grid::unit(0.7, "cm")
    )
  # Build legend grob via cowplot if available, else patchwork guide collection
  if (requireNamespace("cowplot", quietly = TRUE)) {
    leg <- cowplot::get_legend(p_leg_src)
  } else {
    leg <- patchwork::wrap_plots(p_leg_src) # fallback unlikely
  }

  # Title strip
  p_title <- ggplot2::ggplot() +
    ggplot2::theme_void() +
    ggplot2::labs(title = title, subtitle = subtitle) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", color = "#1B3D34", size = 18, hjust = 0,
        margin = ggplot2::margin(b = 2)
      ),
      plot.subtitle = ggplot2::element_text(
        color = "#5C6B64", size = 12, hjust = 0,
        margin = ggplot2::margin(b = 2)
      ),
      plot.margin = ggplot2::margin(8, 12, 2, 12),
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    )

  p_footer <- footer_with_scale(aoi, credit, layout)

  if (identical(layout$legend_side, "right")) {
    body <- patchwork::wrap_elements(full = p_map) |
      patchwork::wrap_elements(full = leg)
    # ~35% width for legend so wrapped LANDFIRE names stay readable
    body <- body + patchwork::plot_layout(widths = c(1.7, 1))
    page <- p_title / body / p_footer +
      patchwork::plot_layout(heights = c(0.10, 0.74, 0.16))
  } else {
    # Portrait: map, then multi-column legend with real vertical room, then footer
    body <- patchwork::wrap_elements(full = p_map) /
      patchwork::wrap_elements(full = leg)
    body <- body + patchwork::plot_layout(heights = c(1.55, 1))
    page <- p_title / body / p_footer +
      patchwork::plot_layout(heights = c(0.08, 0.78, 0.14))
  }

  page <- page & ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = "white", color = NA)
  )

  ensure_dir(dirname(out_png))
  ggplot2::ggsave(
    out_png, page,
    width = layout$page_width,
    height = layout$page_height,
    units = "in",
    dpi = 300,
    bg = "white"
  )
  if (!is.null(out_pdf)) {
    ok <- FALSE
    if (isTRUE(capabilities("cairo"))) {
      ok <- isTRUE(tryCatch({
        ggplot2::ggsave(
          out_pdf, page,
          width = layout$page_width,
          height = layout$page_height,
          units = "in",
          device = grDevices::cairo_pdf,
          bg = "white"
        )
        TRUE
      }, error = function(e) FALSE))
    }
    if (!ok) {
      ggplot2::ggsave(
        out_pdf, page,
        width = layout$page_width,
        height = layout$page_height,
        units = "in",
        bg = "white"
      )
    }
  }
  invisible(list(
    png = out_png,
    pdf = out_pdf,
    orientation = layout$orientation,
    page = c(layout$page_width, layout$page_height)
  ))
}

#' Render letter-size print maps for the Data page / zip package.
run_print_maps <- function(outdir, landscape_name = NULL) {
  outdir <- normalizePath(outdir, winslash = "/", mustWork = TRUE)
  outputs_dir <- file.path(outdir, "outputs")
  qgis_dir <- file.path(outputs_dir, "qgis")
  maps_dir <- ensure_dir(file.path(outputs_dir, "maps"))
  web_maps <- ensure_dir(file.path(outdir, "downloads", "maps"))

  if (is.null(landscape_name) || !nzchar(landscape_name)) {
    cfg <- file.path(outdir, "config.yml")
    if (file.exists(cfg)) {
      lines <- readLines(cfg, warn = FALSE)
      hit <- grep("^landscape_name:", lines, value = TRUE)
      if (length(hit)) {
        landscape_name <- sub("^landscape_name:\\s*", "", hit[[1]])
        landscape_name <- gsub("^['\"]|['\"]$", "", landscape_name)
      }
    }
    landscape_name <- landscape_name %||% "Landscape"
  }

  aoi_path <- file.path(outdir, "aoi", "boundary.shp")
  if (!file.exists(aoi_path)) stop("Missing AOI shapefile: ", aoi_path, call. = FALSE)
  aoi <- sf::st_read(aoi_path, quiet = TRUE)
  # Page orientation from AOI in projected meters (match map CRS via first raster if present)
  sample_tif <- file.path(qgis_dir, "evt_map.tif")
  aoi_for_layout <- aoi
  if (file.exists(sample_tif)) {
    aoi_for_layout <- sf::st_transform(aoi, terra::crs(terra::rast(sample_tif)))
  }
  layout <- page_layout_for_aoi(aoi_for_layout)
  message(
    "Print page orientation: ", layout$orientation,
    " (", layout$page_width, "×", layout$page_height, " in)"
  )

  specs <- list(
    list(
      stem = "evt_map",
      title = "Existing Vegetation Type",
      credit = "LANDFIRE LF2025 EVT · top 10 classes by area; all others light grey"
    ),
    list(
      stem = "bps_map",
      title = "Historical Vegetation (BpS)",
      credit = "LANDFIRE LF2020 BpS · top 10 classes by area; all others light grey"
    ),
    list(
      stem = "scls_map",
      title = "Succession Classes",
      credit = "LANDFIRE LF2025 SClass · classes present in the AOI"
    ),
    list(
      stem = "evc_map",
      title = "Vegetation Cover",
      credit = "LANDFIRE LF2025 EVC · binned cover classes for readability"
    ),
    list(
      stem = "evh_map",
      title = "Vegetation Height",
      credit = "LANDFIRE LF2025 EVH · binned height classes for readability"
    )
  )

  message("Rendering print maps in ", maps_dir)
  written <- list()
  for (spec in specs) {
    tif <- file.path(qgis_dir, paste0(spec$stem, ".tif"))
    csv <- file.path(qgis_dir, paste0(spec$stem, "_classes.csv"))
    if (!file.exists(tif) || !file.exists(csv)) {
      warning("Skipping print map; missing ", spec$stem, call. = FALSE)
      next
    }
    png <- file.path(maps_dir, paste0(spec$stem, ".png"))
    pdf <- file.path(maps_dir, paste0(spec$stem, ".pdf"))
    res <- build_one_print_map(
      tif_path = tif,
      classes_csv = csv,
      aoi_sf = aoi,
      title = spec$title,
      subtitle = landscape_name,
      credit = spec$credit,
      out_png = png,
      out_pdf = pdf,
      layout = layout
    )
    file.copy(png, file.path(web_maps, basename(png)), overwrite = TRUE)
    if (file.exists(pdf)) {
      file.copy(pdf, file.path(web_maps, basename(pdf)), overwrite = TRUE)
    }
    written[[spec$stem]] <- list(
      png = png, pdf = pdf, title = spec$title,
      orientation = res$orientation
    )
    message("  wrote ", basename(png), " / ", basename(pdf))
  }

  stems <- names(written)
  idx <- data.frame(
    stem = stems,
    title = vapply(written[stems], `[[`, character(1), "title"),
    orientation = vapply(written[stems], `[[`, character(1), "orientation"),
    png = paste0("downloads/maps/", vapply(written[stems], function(x) basename(x$png), character(1))),
    pdf = paste0("downloads/maps/", vapply(written[stems], function(x) basename(x$pdf), character(1))),
    stringsAsFactors = FALSE
  )
  utils::write.csv(idx, file.path(maps_dir, "print_maps_index.csv"), row.names = FALSE)
  file.copy(
    file.path(maps_dir, "print_maps_index.csv"),
    file.path(web_maps, "print_maps_index.csv"),
    overwrite = TRUE
  )

  writeLines(
    c(
      paste0(
        "Print-ready maps (", layout$page_width, "×", layout$page_height,
        " in ", layout$orientation, ", 300 dpi PNG + PDF)"
      ),
      "Orientation is chosen from the AOI bounding-box aspect ratio.",
      "Same classification as outputs/qgis map layers:",
      "  EVT / BpS / SClass — top 10 + light-grey Other",
      "  EVC / EVH — accessibility bins",
      "  No VDep map",
      "Layout: title · map + roomy legend · footer (scale bar + metadata)"
    ),
    file.path(maps_dir, "README.txt")
  )

  invisible(list(maps_dir = maps_dir, web_maps = web_maps, index = idx, layout = layout))
}
