# QGIS-friendly categorical map rasters + .qml styles (no VDep, no hexes).
# EVT / BpS / SClass: top 10 by area + light-grey Other
# EVC / EVH: accessibility bins (not raw 1%-meter codes)

OTHER_COLOR <- "#D0D0D0"
OTHER_LABEL <- "Other"

xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x
}

rgb_to_hex <- function(r, g, b) {
  sprintf("#%02X%02X%02X", as.integer(r), as.integer(g), as.integer(b))
}

read_atts <- function(path) {
  df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  names(df) <- toupper(names(df))
  if (!"VALUE" %in% names(df)) {
    stop("No VALUE column in ", path, call. = FALSE)
  }
  if (!"ACRES" %in% names(df)) df$ACRES <- NA_real_
  if (!"REL_PERCENT" %in% names(df)) df$REL_PERCENT <- NA_real_
  df
}

write_paletted_qml <- function(path, entries) {
  # entries: value, color (#RRGGBB), label
  lines <- c(
    "<!DOCTYPE qgis PUBLIC 'http://mrcc.com/qgis.dtd' 'SYSTEM'>",
    '<qgis version="3.34.0">',
    "  <pipe>",
    '    <rasterrenderer type="paletted" alphaBand="-1" band="1" opacity="1" nodataColor="">',
    "      <rasterTransparency/>",
    "      <colorPalette>"
  )
  for (i in seq_len(nrow(entries))) {
    lines <- c(lines, sprintf(
      '        <paletteEntry value="%s" color="%s" label="%s" alpha="255"/>',
      entries$value[[i]],
      entries$color[[i]],
      xml_escape(entries$label[[i]])
    ))
  }
  lines <- c(
    lines,
    "      </colorPalette>",
    "    </rasterrenderer>",
    "  </pipe>",
    "</qgis>"
  )
  writeLines(lines, path)
}

write_map_geotiff <- function(r, path) {
  if (file.exists(path)) unlink(path)
  terra::writeRaster(
    r,
    filename = path,
    overwrite = TRUE,
    datatype = "INT1U",
    gdal = c("COMPRESS=LZW", "TILED=YES")
  )
}

# Categorical LANDFIRE GeoTIFFs carry RAT/colortables; strip so reclass uses codes.
as_code_raster <- function(r) {
  r2 <- r
  try(terra::levels(r2) <- NULL, silent = TRUE)
  try(terra::coltab(r2) <- NULL, silent = TRUE)
  r2
}

reclass_codes <- function(r, from, to, others) {
  r2 <- as_code_raster(r)
  rcl <- cbind(from = as.numeric(from), to = as.numeric(to))
  # Drop duplicated from-rows (keep first)
  rcl <- rcl[!duplicated(rcl[, 1]), , drop = FALSE]
  terra::classify(r2, rcl, others = others)
}

# High-contrast, colorblind-friendly qualitative palette for top-10 categorical maps
# (EVT, BpS, FBFM13, FBFM40) where LANDFIRE's national RGBs can collide locally.
DISTINCT_PALETTE <- c(
  "#1B7837", "#D95F02", "#7570B3", "#E7298A", "#66A61E",
  "#E6AB02", "#A6761D", "#018571", "#CAB2D6", "#FB9A99"
)

assign_distinct_colors <- function(labels) {
  n <- length(labels)
  cols <- character(n)
  pal_i <- 1L
  for (i in seq_len(n)) {
    lb <- tolower(trimws(as.character(labels[[i]])))
    if (grepl("open water|\\bwater\\b|^nb8\\b", lb)) {
      cols[[i]] <- "#2B7BBA"
    } else if (grepl("developed|urban|roads|^nb1\\b", lb)) {
      cols[[i]] <- "#3B3B3B"
    } else if (grepl("barren|snow|ice|rock|quarr|^nb2\\b|^nb9\\b", lb)) {
      cols[[i]] <- "#9E9E9E"
    } else {
      cols[[i]] <- DISTINCT_PALETTE[((pal_i - 1L) %% length(DISTINCT_PALETTE)) + 1L]
      pal_i <- pal_i + 1L
    }
  }
  cols
}

# --- Top-10 + Other ----------------------------------------------------------

build_top10_map <- function(src_tif, atts, name_col, out_stem, qgis_dir,
                            top_n = 10L, use_distinct = FALSE) {
  if (!name_col %in% names(atts)) {
    stop("Missing name column ", name_col, call. = FALSE)
  }
  atts <- atts[!is.na(atts$VALUE), , drop = FALSE]
  atts <- atts[order(-atts$ACRES, atts$VALUE), , drop = FALSE]
  top <- utils::head(atts, top_n)
  n_top <- nrow(top)

  top_labels <- as.character(top[[name_col]])
  top_colors <- if (isTRUE(use_distinct)) {
    assign_distinct_colors(top_labels)
  } else {
    rgb_to_hex(top$R, top$G, top$B)
  }

  entries <- data.frame(
    value = seq_len(n_top),
    source_value = top$VALUE,
    label = top_labels,
    color = top_colors,
    acres = top$ACRES,
    rel_percent = top$REL_PERCENT,
    stringsAsFactors = FALSE
  )
  has_other <- nrow(atts) > n_top
  other_code <- n_top + 1L
  if (has_other) {
    other_acres <- sum(atts$ACRES[!(atts$VALUE %in% top$VALUE)], na.rm = TRUE)
    other_pct <- sum(atts$REL_PERCENT[!(atts$VALUE %in% top$VALUE)], na.rm = TRUE)
    entries <- rbind(
      entries,
      data.frame(
        value = other_code,
        source_value = NA_real_,
        label = OTHER_LABEL,
        color = OTHER_COLOR,
        acres = other_acres,
        rel_percent = round(other_pct, 1),
        stringsAsFactors = FALSE
      )
    )
  }

  r <- terra::rast(src_tif)
  from <- top$VALUE
  to <- seq_len(n_top)
  # Also map non-top codes explicitly so others= works cleanly
  other_vals <- setdiff(atts$VALUE, top$VALUE)
  if (has_other && length(other_vals)) {
    from <- c(from, other_vals)
    to <- c(to, rep(other_code, length(other_vals)))
  }
  mapped <- reclass_codes(
    r, from, to,
    others = if (has_other) other_code else NA
  )
  names(mapped) <- basename(out_stem)

  tif_path <- file.path(qgis_dir, paste0(out_stem, ".tif"))
  qml_path <- file.path(qgis_dir, paste0(out_stem, ".qml"))
  csv_path <- file.path(qgis_dir, paste0(out_stem, "_classes.csv"))

  write_map_geotiff(mapped, tif_path)
  write_paletted_qml(qml_path, entries[, c("value", "color", "label")])
  utils::write.csv(entries, csv_path, row.names = FALSE)

  invisible(list(tif = tif_path, qml = qml_path, classes = entries))
}

# --- EVC / EVH bins ----------------------------------------------------------

evc_bin_id <- function(value, classname) {
  cn <- classname %||% ""
  if (grepl("^Open Water$", cn, ignore.case = TRUE) || identical(as.integer(value), 11L)) return(1L)
  if (grepl("Developed", cn, ignore.case = TRUE)) return(2L)
  if (grepl("Agricult|NASS|Crop|Pasture|Hay", cn, ignore.case = TRUE)) return(3L)
  if (grepl("^Herb Cover", cn, ignore.case = TRUE)) return(4L)
  if (grepl("^Shrub Cover", cn, ignore.case = TRUE)) return(5L)
  if (grepl("^Tree Cover", cn, ignore.case = TRUE)) {
    pct <- suppressWarnings(as.numeric(sub(".*?(\\d+).*", "\\1", cn)))
    if (is.na(pct)) return(8L)
    if (pct <= 40) return(6L)
    if (pct <= 60) return(7L)
    return(8L)
  }
  9L # leftover → Other
}

evc_bin_table <- function() {
  data.frame(
    value = 1:9,
    label = c(
      "Open Water",
      "Developed",
      "Agriculture",
      "Herb cover",
      "Shrub cover",
      "Tree cover ≤40%",
      "Tree cover 41–60%",
      "Tree cover >60%",
      OTHER_LABEL
    ),
    color = c(
      "#0070FF",
      "#8A8A8A",
      "#E6C35C",
      "#C5E17A",
      "#B08968",
      "#C8E6C9",
      "#66BB6A",
      "#1B5E20",
      OTHER_COLOR
    ),
    stringsAsFactors = FALSE
  )
}

evh_bin_id <- function(value, classname) {
  cn <- classname %||% ""
  if (grepl("^Open Water$", cn, ignore.case = TRUE) || identical(as.integer(value), 11L)) return(1L)
  if (grepl("Developed", cn, ignore.case = TRUE)) return(2L)
  if (grepl("Agricult|NASS|Crop|Pasture|Hay", cn, ignore.case = TRUE)) return(3L)
  if (grepl("^Herb", cn, ignore.case = TRUE)) return(4L)
  if (grepl("^Shrub", cn, ignore.case = TRUE)) return(5L)
  if (grepl("^Tree Height", cn, ignore.case = TRUE)) {
    m <- suppressWarnings(as.numeric(sub(".*?(\\d+).*", "\\1", cn)))
    if (is.na(m)) return(9L)
    if (m < 5) return(6L)
    if (m <= 10) return(7L)
    if (m <= 20) return(8L)
    return(9L)
  }
  10L
}

evh_bin_table <- function() {
  data.frame(
    value = 1:10,
    label = c(
      "Open Water",
      "Developed",
      "Agriculture",
      "Herb",
      "Shrub",
      "Tree <5 m",
      "Tree 5–10 m",
      "Tree 10–20 m",
      "Tree >20 m",
      OTHER_LABEL
    ),
    color = c(
      "#0070FF",
      "#8A8A8A",
      "#E6C35C",
      "#C5E17A",
      "#B08968",
      "#E8F5E9",
      "#A5D6A7",
      "#66BB6A",
      "#1B5E20",
      OTHER_COLOR
    ),
    stringsAsFactors = FALSE
  )
}

build_binned_map <- function(src_tif, atts, bin_fun, bin_table, out_stem, qgis_dir) {
  name_col <- if ("CLASSNAMES" %in% names(atts)) "CLASSNAMES" else {
    stop("Expected CLASSNAMES in attributes for ", out_stem, call. = FALSE)
  }
  atts <- atts[!is.na(atts$VALUE), , drop = FALSE]
  bins <- vapply(
    seq_len(nrow(atts)),
    function(i) bin_fun(atts$VALUE[[i]], atts[[name_col]][[i]]),
    integer(1)
  )
  other_code <- max(bin_table$value)
  r <- terra::rast(src_tif)
  mapped <- reclass_codes(r, atts$VALUE, bins, others = other_code)
  names(mapped) <- basename(out_stem)

  # Drop unused legend rows (keeps QGIS legend short)
  present <- sort(unique(terra::values(mapped, mat = FALSE)))
  present <- present[!is.na(present)]
  entries <- bin_table[bin_table$value %in% present, , drop = FALSE]

  # Attach acres for the class CSV
  acres <- tapply(atts$ACRES, bins, sum, na.rm = TRUE)
  pct <- tapply(atts$REL_PERCENT, bins, sum, na.rm = TRUE)
  entries$acres <- as.numeric(acres[as.character(entries$value)])
  entries$rel_percent <- round(as.numeric(pct[as.character(entries$value)]), 1)
  entries$acres[is.na(entries$acres)] <- 0
  entries$rel_percent[is.na(entries$rel_percent)] <- 0

  tif_path <- file.path(qgis_dir, paste0(out_stem, ".tif"))
  qml_path <- file.path(qgis_dir, paste0(out_stem, ".qml"))
  csv_path <- file.path(qgis_dir, paste0(out_stem, "_classes.csv"))

  write_map_geotiff(mapped, tif_path)
  write_paletted_qml(qml_path, entries[, c("value", "color", "label")])
  utils::write.csv(entries, csv_path, row.names = FALSE)

  invisible(list(tif = tif_path, qml = qml_path, classes = entries))
}

write_qgis_readme <- function(qgis_dir) {
  lines <- c(
    "QGIS map kit (categorical display rasters)",
    "==========================================",
    "",
    "These layers are for mapping in QGIS. Full analysis rasters remain in ../",
    "(evt_aoi.tif, bps_aoi.tif, etc.). VDep is not included here.",
    "",
    "Layers",
    "------",
    "  evt_map.tif / .qml     Top 10 EVT by area; all other classes = light grey Other",
    "  bps_map.tif / .qml     Top 10 BpS by area; Other = light grey",
    "  scls_map.tif / .qml    Top 10 succession classes by area; Other = light grey",
    "  evc_map.tif / .qml     Cover binned (water / developed / ag / herb / shrub / tree cover classes)",
    "  evh_map.tif / .qml     Height binned (water / developed / ag / herb / shrub / tree height classes)",
    "  fbfm13_map.tif / .qml  Top 10 FBFM13 fuel models by area; Other = light grey",
    "  fbfm40_map.tif / .qml  Top 10 FBFM40 fuel models by area; Other = light grey",
    "",
    "Each *_map_classes.csv lists legend value, label, color, acres, and percent.",
    "",
    "How to use",
    "----------",
    "1. Add the .tif to QGIS (EPSG:5070).",
    "2. Layer Properties → Symbology → Style → Load Style… → choose the matching .qml",
    "   (or keep the .qml beside the .tif with the same basename; QGIS often auto-loads it).",
    "3. Renderer should be Paletted/Unique values with named legend entries.",
    "",
    "Why binned EVC/EVH?",
    "-------------------",
    "Raw cover/height codes are 1% or 1 m steps (dozens–hundreds of values).",
    "Bins keep legends readable while staying categorical."
  )
  writeLines(lines, file.path(qgis_dir, "QGIS_README.txt"))
}

#' Build QGIS categorical map rasters + styles under outputs/qgis/
run_qgis_map_kit <- function(outputs_dir) {
  suppressPackageStartupMessages({
    library(terra)
  })

  outputs_dir <- normalizePath(outputs_dir, winslash = "/", mustWork = TRUE)
  qgis_dir <- ensure_dir(file.path(outputs_dir, "qgis"))

  need <- c(
    evt = "evt_aoi.tif",
    bps = "bps_aoi.tif",
    scls = "scls_aoi.tif",
    evc = "evc_aoi.tif",
    evh = "evh_aoi.tif"
  )
  for (f in need) {
    p <- file.path(outputs_dir, f)
    if (!file.exists(p)) stop("Missing raster for QGIS kit: ", p, call. = FALSE)
  }

  evt_atts <- read_atts(file.path(outputs_dir, "evt_aoi_attributes.csv"))
  bps_atts <- read_atts(file.path(outputs_dir, "bps_aoi_attributes.csv"))
  scls_atts <- read_atts(file.path(outputs_dir, "scls_aoi_attributes.csv"))
  # Prefer longer succession labels when available
  if ("DESCRIPTION" %in% names(scls_atts) && "LABEL" %in% names(scls_atts)) {
    scls_atts$MAP_LABEL <- ifelse(
      !is.na(scls_atts$DESCRIPTION) & nzchar(scls_atts$DESCRIPTION),
      paste0(scls_atts$LABEL, " — ", scls_atts$DESCRIPTION),
      as.character(scls_atts$LABEL)
    )
  } else if ("LABEL" %in% names(scls_atts)) {
    scls_atts$MAP_LABEL <- as.character(scls_atts$LABEL)
  } else {
    scls_atts$MAP_LABEL <- as.character(scls_atts$VALUE)
  }

  evc_atts <- read_atts(file.path(outputs_dir, "evc_aoi_attributes.csv"))
  evh_atts <- read_atts(file.path(outputs_dir, "evh_aoi_attributes.csv"))

  message("Building QGIS map kit in ", qgis_dir)
  build_top10_map(
    file.path(outputs_dir, need[["evt"]]), evt_atts, "EVT_NAME",
    "evt_map", qgis_dir, use_distinct = TRUE
  )
  build_top10_map(
    file.path(outputs_dir, need[["bps"]]), bps_atts, "BPS_NAME",
    "bps_map", qgis_dir, use_distinct = TRUE
  )
  build_top10_map(
    file.path(outputs_dir, need[["scls"]]), scls_atts, "MAP_LABEL",
    "scls_map", qgis_dir
  )
  build_binned_map(
    file.path(outputs_dir, need[["evc"]]), evc_atts,
    evc_bin_id, evc_bin_table(), "evc_map", qgis_dir
  )
  build_binned_map(
    file.path(outputs_dir, need[["evh"]]), evh_atts,
    evh_bin_id, evh_bin_table(), "evh_map", qgis_dir
  )
  fbfm13_tif <- file.path(outputs_dir, "fbfm13_aoi.tif")
  fbfm13_csv <- file.path(outputs_dir, "fbfm13_aoi_attributes.csv")
  if (file.exists(fbfm13_tif) && file.exists(fbfm13_csv)) {
    fbfm13_atts <- read_atts(fbfm13_csv)
    build_top10_map(fbfm13_tif, fbfm13_atts, "FBFM13", "fbfm13_map", qgis_dir, use_distinct = TRUE)
  }
  fbfm40_tif <- file.path(outputs_dir, "fbfm40_aoi.tif")
  fbfm40_csv <- file.path(outputs_dir, "fbfm40_aoi_attributes.csv")
  if (file.exists(fbfm40_tif) && file.exists(fbfm40_csv)) {
    fbfm40_atts <- read_atts(fbfm40_csv)
    build_top10_map(fbfm40_tif, fbfm40_atts, "FBFM40", "fbfm40_map", qgis_dir, use_distinct = TRUE)
  }
  write_qgis_readme(qgis_dir)
  message("QGIS map kit ready: ", qgis_dir)
  invisible(qgis_dir)
}
