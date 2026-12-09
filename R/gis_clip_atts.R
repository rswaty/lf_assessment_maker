# Clip rasters, write attribute tables, build clean_vdep + landscape summary.

run_clip_and_attributes <- function(gis, inputs_dir, outputs_dir) {
  stopifnot(requireNamespace("foreign", quietly = TRUE))
  stopifnot(requireNamespace("readr", quietly = TRUE))
  stopifnot(requireNamespace("terra", quietly = TRUE))
  stopifnot(requireNamespace("dplyr", quietly = TRUE))
  stopifnot(requireNamespace("tidyr", quietly = TRUE))
  stopifnot(requireNamespace("tibble", quietly = TRUE))

  library(foreign)
  library(dplyr)
  library(tidyr)
  library(terra)
  library(tibble)

  ensure_dir(outputs_dir)

  shp <- gis$shp
  bps_conus_atts <- gis$bps_conus_atts
  evt_conus_atts <- gis$evt_conus_atts
  scl_conus_atts <- gis$scl_conus_atts
  vdep_conus_atts <- gis$vdep_conus_atts
  evc_conus_atts <- gis$evc_conus_atts
  evh_conus_atts <- gis$evh_conus_atts

  ref_con <- readr::read_csv(file.path(inputs_dir, "ref_con_long.csv"), show_col_types = FALSE)

  summarize_cats <- function(r, atts, value_col = "VALUE") {
    levels(r)[[1]] <- atts
    activeCat(r) <- value_col
    values(r, dataframe = TRUE, na.rm = TRUE) %>%
      table(dnn = value_col) %>%
      as.data.frame() %>%
      mutate(across(everything(), as.character)) %>%
      mutate(across(everything(), as.integer)) %>%
      left_join(cats(r)[[1]], by = value_col) %>%
      filter(Freq != 0) %>%
      mutate(
        ACRES = round((Freq * 900 / 4046.86), 0),
        REL_PERCENT = round((Freq / sum(Freq)), 3) * 100
      )
  }

  write_raster_bundle <- function(r, atts, stem) {
    tif <- file.path(outputs_dir, paste0(stem, ".tif"))
    writeRaster(
      r, tif,
      gdal = c("COMPRESS=NONE", "TFW=YES"),
      datatype = "INT2S",
      overwrite = TRUE
    )
    write.dbf(atts, paste0(tif, ".vat.dbf"))
    utils::write.csv(atts, file.path(outputs_dir, paste0(stem, "_attributes.csv")))
  }

  ## BpS ----
  message("Clipping BpS...")
  bps_aoi <- gis$bps_r %>% crop(shp) %>% mask(shp)
  names(bps_aoi) <- "VALUE"
  bps_aoi_atts <- summarize_cats(bps_aoi, bps_conus_atts, "VALUE") %>%
    arrange(desc(REL_PERCENT))
  write_raster_bundle(bps_aoi, bps_aoi_atts, "bps_aoi")

  summary_bps_name <- bps_aoi_atts %>%
    subset(BPS_NAME != "Open Water" & BPS_NAME != "Barren-Rock/Sand/Clay") %>%
    group_by(BPS_NAME) %>%
    summarise(bps_name_totals = sum(REL_PERCENT), .groups = "drop")

  top_groups <- summary_bps_name %>% filter(bps_name_totals >= 1)
  filtered_bps_name_groups <- bps_aoi_atts %>% filter(BPS_NAME %in% top_groups$BPS_NAME)

  bps_color_file <- filtered_bps_name_groups %>%
    add_column(z = 255) %>%
    dplyr::select(VALUE, R, G, B, z, BPS_NAME) %>%
    arrange(BPS_NAME)

  utils::write.table(
    bps_color_file,
    file = file.path(outputs_dir, "bps_color_file.txt"),
    sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE
  )

  ## EVT ----
  message("Clipping EVT...")
  evt_aoi <- gis$evt_r %>% crop(shp) %>% mask(shp)
  evt_aoi_atts <- summarize_cats(evt_aoi, evt_conus_atts, "VALUE")
  write_raster_bundle(evt_aoi, evt_aoi_atts, "evt_aoi")

  evt_color_file <- evt_aoi_atts %>%
    subset(EVT_NAME != "Open Water" & EVT_NAME != "Barren-Rock/Sand/Clay") %>%
    slice_max(order_by = REL_PERCENT, n = 10, with_ties = FALSE) %>%
    add_column(z = 255) %>%
    dplyr::select(VALUE, R, G, B, z, EVT_NAME)

  utils::write.table(
    evt_color_file,
    file = file.path(outputs_dir, "evt_color_file.txt"),
    sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE
  )

  ## EVC ----
  message("Clipping EVC...")
  evc_aoi <- gis$evc_r %>% crop(shp) %>% mask(shp)
  evc_aoi_atts <- summarize_cats(evc_aoi, evc_conus_atts, "Value")
  write_raster_bundle(evc_aoi, evc_aoi_atts, "evc_aoi")

  evc_color_file <- evc_aoi_atts %>%
    add_column(z = 255) %>%
    dplyr::select(Value, R, G, B, z, CLASSNAMES)

  utils::write.table(
    evc_color_file,
    file = file.path(outputs_dir, "evc_color_file.txt"),
    sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE
  )

  ## EVH ----
  message("Clipping EVH...")
  evh_aoi <- gis$evh_r %>% crop(shp) %>% mask(shp)
  evh_aoi_atts <- summarize_cats(evh_aoi, evh_conus_atts, "Value")
  write_raster_bundle(evh_aoi, evh_aoi_atts, "evh_aoi")

  evh_color_file <- evh_aoi_atts %>%
    add_column(z = 255) %>%
    dplyr::select(Value, R, G, B, z, CLASSNAMES)

  utils::write.table(
    evh_color_file,
    file = file.path(outputs_dir, "evh_color_file.txt"),
    sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE
  )

  ## SClass ----
  message("Clipping SClass...")
  scls_aoi <- gis$scls_r %>% crop(shp) %>% mask(shp)
  names(scls_aoi) <- "VALUE"
  scls_aoi_atts <- summarize_cats(scls_aoi, scl_conus_atts, "VALUE")
  write_raster_bundle(scls_aoi, scls_aoi_atts, "scls_aoi")

  ## Official LANDFIRE VDep ----
  message("Clipping LF VDep...")
  vdep_aoi <- gis$vdep_r %>% crop(shp) %>% mask(shp)
  names(vdep_aoi) <- "VALUE"
  vdep_aoi_atts <- summarize_cats(vdep_aoi, vdep_conus_atts, "VALUE") %>%
    arrange(desc(REL_PERCENT))
  write_raster_bundle(vdep_aoi, vdep_aoi_atts, "vdep_aoi")

  ## FBFM13 & FBFM40 ----
  if (!is.null(gis$fbfm13_r)) {
    message("Clipping FBFM13...")
    fbfm13_aoi <- gis$fbfm13_r %>% crop(shp) %>% mask(shp)
    names(fbfm13_aoi) <- "VALUE"
    fbfm13_aoi_atts <- summarize_cats(fbfm13_aoi, gis$fbfm13_conus_atts, "VALUE") %>%
      arrange(desc(REL_PERCENT))
    write_raster_bundle(fbfm13_aoi, fbfm13_aoi_atts, "fbfm13_aoi")
  }

  if (!is.null(gis$fbfm40_r)) {
    message("Clipping FBFM40...")
    fbfm40_aoi <- gis$fbfm40_r %>% crop(shp) %>% mask(shp)
    names(fbfm40_aoi) <- "VALUE"
    fbfm40_aoi_atts <- summarize_cats(fbfm40_aoi, gis$fbfm40_conus_atts, "VALUE") %>%
      arrange(desc(REL_PERCENT))
    write_raster_bundle(fbfm40_aoi, fbfm40_aoi_atts, "fbfm40_aoi")
  }

  # Pixel-weighted mean VDep (exclude nodata-ish extremes if present)
  vdep_vals <- values(vdep_aoi, mat = FALSE)
  vdep_vals <- vdep_vals[!is.na(vdep_vals) & vdep_vals >= 0 & vdep_vals <= 100]
  mean_vdep <- if (length(vdep_vals)) round(mean(vdep_vals), 1) else NA_real_

  # Map VDep to Vegetation Condition Class bins (standard LF thresholds)
  vcc_bins <- cut(
    vdep_vals,
    breaks = c(-Inf, 33, 66, Inf),
    labels = c("VCC I (0-33)", "VCC II (34-66)", "VCC III (67-100)"),
    right = TRUE
  )
  vcc_tab <- as.data.frame(table(vcc_bins), stringsAsFactors = FALSE)
  names(vcc_tab) <- c("VCC", "Freq")
  vcc_tab <- vcc_tab %>%
    mutate(
      ACRES = round((Freq * 900 / 4046.86), 0),
      REL_PERCENT = round((Freq / sum(Freq)), 3) * 100
    )
  utils::write.csv(vcc_tab, file.path(outputs_dir, "vcc_summary.csv"), row.names = FALSE)

  ## Succession-class VDEP table (ref vs current) ----
  message("Building succession-class departure table...")
  aoi_bps_models <- bps_aoi_atts$BPS_MODEL
  aoi_ref_con <- ref_con %>% dplyr::filter(model_code %in% aoi_bps_models)

  bps_codes <- gis$bps_r %>% crop(shp) %>% mask(shp)
  scls_codes <- gis$scls_r %>% crop(shp) %>% mask(shp)
  names(bps_codes) <- "bps_value"
  names(scls_codes) <- "scl_value"
  combine_raw <- terra::crosstab(c(bps_codes, scls_codes), long = TRUE, useNA = FALSE)
  if (!all(c("bps_value", "scl_value") %in% names(combine_raw))) {
    val_cols <- setdiff(names(combine_raw), "n")
    if (length(val_cols) < 2) {
      stop("Unexpected crosstab columns: ", paste(names(combine_raw), collapse = ", "), call. = FALSE)
    }
    names(combine_raw)[names(combine_raw) == val_cols[[1]]] <- "bps_value"
    names(combine_raw)[names(combine_raw) == val_cols[[2]]] <- "scl_value"
  }

  combine <- combine_raw %>%
    dplyr::left_join(
      scls_aoi_atts %>% dplyr::select(VALUE, LABEL),
      by = c("scl_value" = "VALUE")
    ) %>%
    dplyr::left_join(
      bps_conus_atts %>% dplyr::select(VALUE, BPS_MODEL, BPS_NAME),
      by = c("bps_value" = "VALUE")
    )

  test_bps_model <- combine |>
    group_by(BPS_MODEL, BPS_NAME, LABEL) |>
    summarize(sum_count = sum(n), .groups = "drop") |>
    filter(BPS_MODEL > 0)

  combine <- test_bps_model %>%
    dplyr::group_by(BPS_MODEL) %>%
    dplyr::mutate(total_bps_count = sum(sum_count, na.rm = TRUE)) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(current_percent = as.integer((sum_count / total_bps_count) * 100)) %>%
    tidyr::unite(col = model_label, c("BPS_MODEL", "LABEL"), sep = "_", remove = FALSE) %>%
    dplyr::left_join(ref_con, by = "model_label")

  clean_vdep <- aoi_ref_con |>
    dplyr::left_join(
      combine |> dplyr::select(model_label, current_percent),
      by = "model_label"
    ) |>
    mutate(current_percent = tidyr::replace_na(current_percent, 0))

  utils::write.csv(clean_vdep, file = file.path(outputs_dir, "clean_vdep.csv"))

  ## Landscape at-a-glance summary (Home page) ----
  total_acres <- sum(bps_aoi_atts$ACRES, na.rm = TRUE)
  top_bps <- bps_aoi_atts %>%
    filter(!BPS_NAME %in% c("Open Water", "Barren-Rock/Sand/Clay")) %>%
    slice_max(REL_PERCENT, n = 1, with_ties = FALSE)
  top_evt <- evt_aoi_atts %>%
    filter(!EVT_NAME %in% c("Open Water", "Barren-Rock/Sand/Clay")) %>%
    slice_max(REL_PERCENT, n = 1, with_ties = FALSE)

  fri <- bps_aoi_atts %>%
    filter(FRI_ALLFIR > 0, FRI_ALLFIR < 9000, !is.na(FRI_ALLFIR)) %>%
    mutate(w = ACRES)
  mean_fri <- if (nrow(fri)) round(sum(fri$FRI_ALLFIR * fri$w) / sum(fri$w), 0) else NA_real_

  # Conversion / structure from existing EVT attributes (no extra download)
  developed_pct <- evt_aoi_atts %>%
    filter(grepl("^Developed", EVT_PHYS %||% "", ignore.case = TRUE)) %>%
    summarise(p = sum(REL_PERCENT, na.rm = TRUE)) %>%
    pull(p)
  agriculture_pct <- evt_aoi_atts %>%
    filter(grepl("Agricult", EVT_PHYS %||% "", ignore.case = TRUE)) %>%
    summarise(p = sum(REL_PERCENT, na.rm = TRUE)) %>%
    pull(p)
  developed_pct <- if (length(developed_pct)) round(developed_pct, 1) else 0
  agriculture_pct <- if (length(agriculture_pct)) round(agriculture_pct, 1) else 0

  lf_pct <- function(pattern) {
    evt_aoi_atts %>%
      filter(grepl(pattern, EVT_LF %||% "", ignore.case = TRUE)) %>%
      summarise(p = sum(REL_PERCENT, na.rm = TRUE)) %>%
      pull(p) %>%
      { if (length(.)) round(.[1], 1) else 0 }
  }
  tree_pct <- lf_pct("^Tree$")
  shrub_pct <- lf_pct("^Shrub$")
  herb_pct <- lf_pct("^Herb")

  closed_pct <- evt_aoi_atts %>%
    filter(grepl("Closed tree canopy", EVT_CLASS %||% "", ignore.case = TRUE)) %>%
    summarise(p = sum(REL_PERCENT, na.rm = TRUE)) %>%
    pull(p)
  closed_pct <- if (length(closed_pct)) round(closed_pct, 1) else 0
  open_sparse_pct <- evt_aoi_atts %>%
    filter(grepl("Open tree canopy|Sparse tree canopy|Open Tree Canopy", EVT_CLASS %||% "", ignore.case = TRUE)) %>%
    summarise(p = sum(REL_PERCENT, na.rm = TRUE)) %>%
    pull(p)
  open_sparse_pct <- if (length(open_sparse_pct)) round(open_sparse_pct, 1) else 0

  summary_df <- tibble::tibble(
    metric = c(
      "total_acres",
      "n_bps",
      "top_bps",
      "top_bps_pct",
      "top_evt",
      "top_evt_pct",
      "mean_fri_years",
      "developed_pct",
      "agriculture_pct",
      "tree_pct",
      "shrub_pct",
      "herb_pct",
      "closed_canopy_pct",
      "open_sparse_canopy_pct",
      "bps_version",
      "veg_version"
    ),
    value = c(
      as.character(total_acres),
      as.character(n_distinct(bps_aoi_atts$BPS_NAME)),
      as.character(top_bps$BPS_NAME %||% NA),
      as.character(top_bps$REL_PERCENT %||% NA),
      as.character(top_evt$EVT_NAME %||% NA),
      as.character(top_evt$REL_PERCENT %||% NA),
      as.character(mean_fri),
      as.character(developed_pct),
      as.character(agriculture_pct),
      as.character(tree_pct),
      as.character(shrub_pct),
      as.character(herb_pct),
      as.character(closed_pct),
      as.character(open_sparse_pct),
      gis$product_manifest$bps %||% "LF2020_BPS",
      gis$product_manifest$evt %||% "LF2025_EVT"
    )
  )
  utils::write.csv(summary_df, file.path(outputs_dir, "landscape_summary.csv"), row.names = FALSE)

  invisible(list(
    bps_aoi_atts = bps_aoi_atts,
    evt_aoi_atts = evt_aoi_atts,
    clean_vdep = clean_vdep,
    landscape_summary = summary_df
  ))
}
