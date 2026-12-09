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
                                out_png, out_pdf = NULL, layout = NULL, tnc_sf = NULL) {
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
    {
      if (!is.null(tnc_sf) && nrow(tnc_sf) > 0) {
        tnc_draw <- sf::st_zm(
          sf::st_transform(tnc_sf, terra::crs(r)),
          drop = TRUE,
          what = "ZM"
        )
        list(
          ggplot2::geom_sf(
            data = tnc_draw, inherit.aes = FALSE,
            fill = NA, color = "#FFFFFF", linewidth = 1.15
          ),
          ggplot2::geom_sf(
            data = tnc_draw, inherit.aes = FALSE,
            fill = NA, color = "#3A3A3A", linewidth = 0.5
          )
        )
      }
    } +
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
  tnc <- NULL
  tnc_hits <- list.files(
    file.path(outdir, "inputs"),
    pattern = "[Tt][Nn][Cc].*\\.shp$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(tnc_hits)) {
    tnc <- tryCatch(sf::st_read(tnc_hits[[1]], quiet = TRUE), error = function(e) NULL)
    if (!is.null(tnc) && nrow(tnc) > 0) {
      message("Print maps include TNC property boundaries (", nrow(tnc), " features)")
    } else {
      tnc <- NULL
    }
  }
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
    ),
    list(
      stem = "fbfm13_map",
      title = "Fire Behavior Fuel Model 13 (FBFM13)",
      credit = "LANDFIRE LF2025 FBFM13 · top 10 classes by area; all others light grey"
    ),
    list(
      stem = "fbfm40_map",
      title = "Fire Behavior Fuel Model 40 (FBFM40)",
      credit = "LANDFIRE LF2025 FBFM40 · top 10 classes by area; all others light grey"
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
      credit = if (is.null(tnc)) {
        spec$credit
      } else {
        paste0(spec$credit, " · TNC properties: dark grey line, white casing")
      },
      out_png = png,
      out_pdf = pdf,
      layout = layout,
      tnc_sf = tnc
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

# Quiet sequential ramp: pale at short intervals, a little deeper at long ones.
# One hue family, small lightness change — not a hot-to-cold fire ramp.
fri_gradient_colors <- function() {
  # Short intervals stay a visible sand so they do not read as blank paper.
  # Long intervals settle into a muted green. No red-to-blue swing.
  c("#E7D7C3", "#DDD4C4", "#C5CFC4", "#9AAEA3", "#6D877C", "#3E564E")
}

#' Historical mean fire-return interval from BpS FRI_ALLFIR.
#' Water and non-burnable cells (FRI missing, <= 0, or -9999) are left blank.
build_fri_print_map <- function(bps_tif, bps_atts_csv, aoi_sf, title, subtitle, credit,
                                out_png, out_pdf = NULL, layout = NULL, tnc_sf = NULL,
                                max_years = NULL, colors = NULL, trans = "log10") {
  suppressPackageStartupMessages({
    library(terra)
    library(sf)
    library(ggplot2)
  })
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    stop("Package 'patchwork' is required for print maps", call. = FALSE)
  }

  bps <- terra::rast(bps_tif)
  atts <- utils::read.csv(bps_atts_csv, stringsAsFactors = FALSE)
  fri_col <- if ("FRI_ALLFIR" %in% names(atts)) "FRI_ALLFIR" else "fri_allfir"
  if (!fri_col %in% names(atts)) {
    stop("Attribute table has no FRI_ALLFIR / all-fire column", call. = FALSE)
  }
  value_col <- if ("VALUE" %in% names(atts)) "VALUE" else "value"
  name_col <- if ("BPS_NAME" %in% names(atts)) "BPS_NAME" else NULL

  # FRI_ALLFIR <= 0 (including LANDFIRE -9999) is water or non-burnable.
  # Do not key off the word "barren": pine barrens are burnable and have short FRIs.
  fri_num <- suppressWarnings(as.numeric(atts[[fri_col]]))
  fri_num[is.na(fri_num) | fri_num <= 0] <- NA_real_
  if (!is.null(name_col)) {
    exact_nonburn <- grepl(
      "^(open water|barren-rock|snow|ice|developed|agriculture|quarr)",
      atts[[name_col]],
      ignore.case = TRUE
    )
    fri_num[exact_nonburn] <- NA_real_
  }
  if (!is.null(max_years)) {
    fri_num[!is.na(fri_num) & fri_num >= max_years] <- NA_real_
  }
  rcl <- cbind(as.numeric(atts[[value_col]]), fri_num)
  fri_r <- terra::classify(bps, rcl, others = NA)

  aoi <- sf::st_transform(aoi_sf, terra::crs(fri_r))
  if (is.null(layout)) layout <- page_layout_for_aoi(aoi)

  df <- terra::as.data.frame(fri_r, xy = TRUE, na.rm = TRUE)
  names(df)[3] <- "fri"
  fri_min <- min(df$fri, na.rm = TRUE)
  fri_max <- max(df$fri, na.rm = TRUE)
  scale_max <- if (!is.null(max_years)) max_years else fri_max
  if (identical(trans, "log10")) {
    break_candidates <- c(5, 10, 25, 50, 100, 250, 500, 1000, 2000)
    breaks <- break_candidates[break_candidates > fri_min * 0.95 & break_candidates < scale_max * 1.05]
    if (length(breaks) < 3) {
      breaks <- unique(round(exp(seq(log(fri_min), log(scale_max), length.out = 5))))
    }
  } else {
    break_candidates <- c(5, 10, 25, 50, 75, 100, 250, 500, 1000, 2000)
    breaks <- break_candidates[break_candidates >= fri_min & break_candidates <= scale_max]
    if (length(breaks) < 3) {
      breaks <- unique(round(seq(fri_min, scale_max, length.out = 5)))
    }
  }
  cols <- if (is.null(colors)) fri_gradient_colors() else colors

  p_map <- ggplot2::ggplot() +
    ggplot2::geom_raster(
      data = df,
      ggplot2::aes(x = .data$x, y = .data$y, fill = .data$fri)
    ) +
    ggplot2::geom_sf(data = aoi, fill = NA, color = "#1C2421", linewidth = 0.45) +
    {
      if (!is.null(tnc_sf) && nrow(tnc_sf) > 0) {
        tnc_draw <- sf::st_zm(
          sf::st_transform(tnc_sf, terra::crs(fri_r)),
          drop = TRUE,
          what = "ZM"
        )
        list(
          ggplot2::geom_sf(
            data = tnc_draw, inherit.aes = FALSE,
            fill = NA, color = "#FFFFFF", linewidth = 1.05
          ),
          ggplot2::geom_sf(
            data = tnc_draw, inherit.aes = FALSE,
            fill = NA, color = "#3A3A3A", linewidth = 0.45
          )
        )
      }
    } +
    ggplot2::scale_fill_gradientn(
      colors = cols,
      trans = trans,
      limits = c(fri_min, scale_max),
      breaks = breaks,
      labels = scales::label_comma(accuracy = 1)(breaks),
      na.value = "white",
      name = "Years"
    ) +
    ggplot2::coord_sf(expand = FALSE) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(
      legend.position = "right",
      legend.title = ggplot2::element_text(color = "#1C2421", size = 11, face = "bold"),
      legend.text = ggplot2::element_text(color = "#1C2421", size = 9),
      legend.key.height = grid::unit(4.2, "cm"),
      legend.key.width = grid::unit(0.45, "cm"),
      legend.margin = ggplot2::margin(0, 8, 0, 4),
      plot.margin = ggplot2::margin(4, 8, 4, 8),
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_colorbar(
        title.position = "top",
        barheight = grid::unit(5.2, "cm"),
        barwidth = grid::unit(0.42, "cm"),
        frame.colour = "#1C2421",
        frame.linewidth = 0.3,
        ticks.colour = "#1C2421"
      )
    )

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
  page <- p_title / p_map / p_footer +
    patchwork::plot_layout(heights = c(0.10, 0.74, 0.16))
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
    fri_min = fri_min,
    fri_max = fri_max,
    n_cells = nrow(df)
  ))
}

#' Draft letter-size FRI map for an assessment. Not added to the data-page index.
draft_fri_print_map <- function(outdir, landscape_name = NULL) {
  outdir <- normalizePath(outdir, winslash = "/", mustWork = TRUE)
  outputs_dir <- file.path(outdir, "outputs")
  bps_tif <- file.path(outputs_dir, "bps_aoi.tif")
  bps_csv <- file.path(outputs_dir, "bps_aoi_attributes.csv")
  if (!file.exists(bps_tif) || !file.exists(bps_csv)) {
    stop("Need outputs/bps_aoi.tif and bps_aoi_attributes.csv", call. = FALSE)
  }
  if (is.null(landscape_name) || !nzchar(landscape_name)) {
    cfg <- file.path(outdir, "config.yml")
    landscape_name <- "Landscape"
    if (file.exists(cfg)) {
      lines <- readLines(cfg, warn = FALSE)
      hit <- grep("^landscape_name:", lines, value = TRUE)
      if (length(hit)) {
        landscape_name <- sub("^landscape_name:\\s*", "", hit[[1]])
        landscape_name <- gsub("^['\"]|['\"]$", "", landscape_name)
      }
    }
  }
  aoi <- sf::st_read(file.path(outdir, "aoi", "boundary.shp"), quiet = TRUE)
  aoi_m <- sf::st_transform(aoi, terra::crs(terra::rast(bps_tif)))
  layout <- page_layout_for_aoi(aoi_m)
  tnc <- NULL
  tnc_hits <- list.files(
    file.path(outdir, "inputs"),
    pattern = "[Tt][Nn][Cc].*\\.shp$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(tnc_hits)) {
    tnc <- tryCatch(sf::st_read(tnc_hits[[1]], quiet = TRUE), error = function(e) NULL)
  }
  maps_dir <- ensure_dir(file.path(outputs_dir, "maps"))
  png <- file.path(maps_dir, "fri_map_draft.png")
  pdf <- file.path(maps_dir, "fri_map_draft.pdf")
  build_fri_print_map(
    bps_tif = bps_tif,
    bps_atts_csv = bps_csv,
    aoi_sf = aoi,
    title = "Historical Mean Fire Return Interval",
    subtitle = paste0(landscape_name, "  ·  under 100 years"),
    credit = "LANDFIRE LF2020 BpS, all-fire mean FRI. Red is a shorter interval and fades to white near 100 years. Intervals of 100 years or more, and water or non-burnable areas, are blank.",
    out_png = png,
    out_pdf = pdf,
    layout = layout,
    tnc_sf = tnc,
    max_years = 100,
    trans = "identity",
    colors = c("#9E1B1B", "#D24A3C", "#EE8B78", "#F7C9C0", "#FFFFFF")
  )
}
