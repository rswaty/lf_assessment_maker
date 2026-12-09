# Download LANDFIRE stack (optional) and build attributed hex grid.
# Products: LF2020 BPS (current historical) + LF2025 vegetation / VDep.

# TRUE when the raster extent covers the AOI (1-pixel tolerance).
landfire_stack_covers_aoi <- function(tif_path, aoi_sf) {
  if (!file.exists(tif_path)) return(FALSE)
  r <- terra::rast(tif_path)
  aoi_v <- tryCatch(
    terra::project(terra::vect(aoi_sf), terra::crs(r)),
    error = function(e) NULL
  )
  if (is.null(aoi_v)) return(FALSE)
  e_a <- terra::ext(aoi_v)
  e_r <- terra::ext(r)
  res <- terra::res(r)
  e_a[1] >= e_r[1] - res[[1]] &&
    e_a[2] <= e_r[2] + res[[1]] &&
    e_a[3] >= e_r[3] - res[[2]] &&
    e_a[4] <= e_r[4] + res[[2]]
}

resolve_layer <- function(stacked, patterns, label) {
  nms <- names(stacked)
  for (pat in patterns) {
    hit <- grep(pat, nms, value = TRUE, ignore.case = TRUE)
    if (length(hit) >= 1) return(stacked[[hit[[1]]]])
  }
  stop(
    "Could not find ", label, " in LANDFIRE stack.\nPresent layers: ",
    paste(nms, collapse = ", "),
    call. = FALSE
  )
}

run_download_and_hex <- function(
    aoi_shp,
    landscape_name,
    inputs_dir,
    outputs_dir,
    email,
    acres_target = 10000,
    landfire_tif = NULL,
    skip_download = FALSE
) {
  stopifnot(requireNamespace("exactextractr", quietly = TRUE))
  stopifnot(requireNamespace("janitor", quietly = TRUE))
  stopifnot(requireNamespace("rlandfire", quietly = TRUE))
  stopifnot(requireNamespace("sf", quietly = TRUE))
  stopifnot(requireNamespace("terra", quietly = TRUE))
  stopifnot(requireNamespace("dplyr", quietly = TRUE))

  library(exactextractr)
  library(janitor)
  library(rlandfire)
  library(sf)
  library(terra)
  library(dplyr)
  library(tidyr)

  ensure_dir(inputs_dir)
  ensure_dir(outputs_dir)

  # Product suite written into outputs for the report
  product_manifest <- list(
    bps = "LF2020_BPS",
    evt = "LF2025_EVT",
    evc = "LF2025_EVC",
    evh = "LF2025_EVH",
    sclass = "LF2025_SClass",
    vdep = "LF2025_VDep",
    fbfm13 = "LF2025_FBFM13",
    fbfm40 = "LF2025_FBFM40",
    note = "BPS remains LF2020 (latest historical Biophysical Settings). Vegetation/SClass/VDep/FBFM use LF2025."
  )

  message("Landscape: ", landscape_name)
  shp <- st_read(aoi_shp, quiet = TRUE) %>%
    st_transform(crs = 5070) %>%
    st_make_valid() %>%
    st_union() %>%
    st_sf()

  bps_conus_atts <- read.csv(
    "https://landfire.gov/sites/default/files/CSV/LF2016/LF16_BPS.csv"
  )
  evt_conus_atts <- read.csv(
    "https://landfire.gov/sites/default/files/CSV/LF2025/LF2025_EVT.csv"
  )
  scl_conus_atts <- read.csv(
    "https://landfire.gov/sites/default/files/CSV/LF2025/LF2025_SClass.csv"
  )
  vdep_conus_atts <- read.csv(
    "https://landfire.gov/sites/default/files/CSV/LF2025/LF2025_VDep.csv"
  )
  fbfm13_conus_atts <- read.csv(
    "https://landfire.gov/sites/default/files/CSV/LF2025/LF2025_FBFM13.csv"
  )
  fbfm40_conus_atts <- read.csv(
    "https://landfire.gov/sites/default/files/CSV/LF2025/LF2025_FBFM40.csv"
  )

  # Accessible color ramps for EVC/EVH maps/charts (Value / CLASSNAMES)
  evc_conus_atts <- read.csv(file.path(inputs_dir, "LF22_EVC_230_acc.csv"))
  evh_conus_atts <- read.csv(file.path(inputs_dir, "LF22_EVH_230_acc.csv"))

  dest_tif <- file.path(inputs_dir, "landfire_data.tif")
  provided_stack <- !is.null(landfire_tif) && nzchar(landfire_tif)

  if (provided_stack) {
    landfire_tif <- normalizePath(landfire_tif, winslash = "/", mustWork = TRUE)
    if (!identical(normalizePath(landfire_tif), normalizePath(dest_tif, mustWork = FALSE))) {
      file.copy(landfire_tif, dest_tif, overwrite = TRUE)
      src_tfw <- paste0(tools::file_path_sans_ext(landfire_tif), ".tfw")
      src_aux <- paste0(landfire_tif, ".aux.xml")
      if (file.exists(src_tfw)) {
        file.copy(src_tfw, paste0(tools::file_path_sans_ext(dest_tif), ".tfw"), overwrite = TRUE)
      }
      if (file.exists(src_aux)) {
        file.copy(src_aux, paste0(dest_tif, ".aux.xml"), overwrite = TRUE)
      }
    }
  }

  # A stack clipped to an older, smaller AOI must not be reused after the boundary grows.
  if (file.exists(dest_tif) && !landfire_stack_covers_aoi(dest_tif, shp)) {
    if (skip_download || provided_stack) {
      stop(
        "LANDFIRE stack does not cover the full AOI: ", dest_tif,
        ". Omit --skip-download so a new stack can be downloaded, or pass a stack that includes the whole boundary.",
        call. = FALSE
      )
    }
    message("Existing LANDFIRE stack does not cover the AOI. Downloading a new stack...")
    unlink(c(
      dest_tif,
      paste0(tools::file_path_sans_ext(dest_tif), ".tfw"),
      paste0(dest_tif, ".aux.xml"),
      file.path(inputs_dir, "landfire_data.zip")
    ))
  }

  if (!file.exists(dest_tif)) {
    if (skip_download) {
      stop("No landfire_data.tif found and --skip-download was set", call. = FALSE)
    }
    if (!nzchar(email)) {
      stop("LANDFIRE email required. Pass --email or set LANDFIRE_EMAIL.", call. = FALSE)
    }
    message("Downloading LANDFIRE products via API (LF2020 BPS + LF2025 veg/VDep)...")
    aoi <- getAOI(shp)
    products <- c(
      product_manifest$bps,
      product_manifest$sclass,
      product_manifest$evc,
      product_manifest$evh,
      product_manifest$evt,
      product_manifest$vdep,
      product_manifest$fbfm13,
      product_manifest$fbfm40
    )
    save_file <- tempfile(fileext = ".zip")
    landfireAPIv2(
      products,
      aoi,
      projection = 5070,
      resolution = 30,
      path = save_file,
      email = email
    )

    dest_zip <- file.path(inputs_dir, "landfire_data.zip")
    file.rename(save_file, dest_zip)
    temp_dir <- tempfile()
    dir.create(temp_dir)
    on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
    utils::unzip(dest_zip, exdir = temp_dir)
    unzipped_files <- list.files(temp_dir, full.names = TRUE)
    for (file in unzipped_files) {
      file_name <- basename(file)
      file_extension <- sub("^[^.]*", "", file_name)
      new_file_path <- file.path(inputs_dir, paste0("landfire_data", file_extension))
      file.rename(file, new_file_path)
    }
  } else {
    message("Using existing LANDFIRE stack: ", dest_tif)
  }

  stacked_rasters <- rast(dest_tif)
  message("Stack layers: ", paste(names(stacked_rasters), collapse = ", "))

  bps_r <- resolve_layer(stacked_rasters, c("BPS"), "BPS")
  evt_r <- resolve_layer(stacked_rasters, c("EVT"), "EVT")
  evc_r <- resolve_layer(stacked_rasters, c("EVC"), "EVC")
  evh_r <- resolve_layer(stacked_rasters, c("EVH"), "EVH")
  scls_r <- resolve_layer(stacked_rasters, c("SClass", "SCLASS"), "SClass")
  vdep_r <- resolve_layer(stacked_rasters, c("VDep", "VDEP"), "VDep")
  fbfm13_r <- tryCatch(
    resolve_layer(stacked_rasters, c("FBFM13", "F13"), "FBFM13"),
    error = function(e) NULL
  )
  fbfm40_r <- tryCatch(
    resolve_layer(stacked_rasters, c("FBFM40", "F40"), "FBFM40"),
    error = function(e) NULL
  )

  m2_per_acre <- 4046.8564224
  A_m2 <- acres_target * m2_per_acre
  hex_side <- sqrt((2 * A_m2) / (3 * sqrt(3)))

  bb <- st_bbox(shp)
  pad <- 2 * hex_side
  bb_exp <- bb
  bb_exp[c("xmin", "ymin")] <- bb_exp[c("xmin", "ymin")] - pad
  bb_exp[c("xmax", "ymax")] <- bb_exp[c("xmax", "ymax")] + pad
  bb_sfc <- st_as_sfc(bb_exp, crs = st_crs(shp))

  hex_grid <- st_make_grid(
    bb_sfc,
    cellsize = c(1.5 * hex_side, sqrt(3) * hex_side),
    square = FALSE,
    what = "polygons"
  ) |>
    st_sf(geometry = _, crs = st_crs(shp)) |>
    mutate(hex_id = dplyr::row_number())

  hex_grid_full <- hex_grid[lengths(st_intersects(hex_grid, shp)) > 0, ] |>
    mutate(
      index = dplyr::row_number(),
      acres_est = as.numeric(st_area(geometry)) / m2_per_acre
    )

  message(sprintf(
    "Mean full hex area: %.1f acres (target = %.1f)",
    mean(hex_grid_full$acres_est, na.rm = TRUE),
    acres_target
  ))

  bps_majority_hex <- exact_extract(bps_r, hex_grid_full, "majority", append_cols = "index") %>%
    left_join(
      dplyr::select(bps_conus_atts, VALUE, BPS_MODEL, BPS_NAME, FRI_ALLFIR),
      by = c("majority" = "VALUE")
    ) %>%
    rename(bps_value = majority) |>
    clean_names()

  evt_majority_hex <- exact_extract(evt_r, hex_grid_full, "majority", append_cols = "index") %>%
    left_join(
      dplyr::select(evt_conus_atts, VALUE, EVT_NAME, EVT_PHYS),
      by = c("majority" = "VALUE")
    ) |>
    rename(evt_value = majority) |>
    clean_names()

  evc_majority_hex <- exact_extract(evc_r, hex_grid_full, "majority", append_cols = "index") %>%
    left_join(
      dplyr::select(evc_conus_atts, Value, CLASSNAMES),
      by = c("majority" = "Value")
    ) |>
    rename(evc_value = majority, evc_labels = CLASSNAMES) |>
    clean_names()

  evh_majority_hex <- exact_extract(evh_r, hex_grid_full, "majority", append_cols = "index") %>%
    left_join(
      dplyr::select(evh_conus_atts, Value, CLASSNAMES),
      by = c("majority" = "Value")
    ) |>
    rename(evh_value = majority, evh_labels = CLASSNAMES) |>
    clean_names()

  vdep_majority_hex <- exact_extract(vdep_r, hex_grid_full, "majority", append_cols = "index") %>%
    rename(vdep_value = majority) |>
    clean_names()

  hexs <- hex_grid_full %>%
    left_join(bps_majority_hex, by = "index") %>%
    left_join(evt_majority_hex, by = "index") %>%
    left_join(evc_majority_hex, by = "index") %>%
    left_join(evh_majority_hex, by = "index") %>%
    left_join(vdep_majority_hex, by = "index")

  if (!is.null(fbfm13_r)) {
    fbfm13_majority_hex <- exact_extract(fbfm13_r, hex_grid_full, "majority", append_cols = "index") %>%
      left_join(
        dplyr::select(fbfm13_conus_atts, VALUE, FBFM13),
        by = c("majority" = "VALUE")
      ) %>%
      rename(fbfm13_value = majority, fbfm13_name = FBFM13) |>
      clean_names()
    hexs <- left_join(hexs, fbfm13_majority_hex, by = "index")
  }

  if (!is.null(fbfm40_r)) {
    fbfm40_majority_hex <- exact_extract(fbfm40_r, hex_grid_full, "majority", append_cols = "index") %>%
      left_join(
        dplyr::select(fbfm40_conus_atts, VALUE, FBFM40),
        by = c("majority" = "VALUE")
      ) %>%
      rename(fbfm40_value = majority, fbfm40_name = FBFM40) |>
      clean_names()
    hexs <- left_join(hexs, fbfm40_majority_hex, by = "index")
  }

  hexs <- hexs |>
    clean_names() %>%
    # Water-dominated hexes should not show high VDep
    mutate(
      vdep_value = dplyr::if_else(
        (!is.na(bps_name) & grepl("water", bps_name, ignore.case = TRUE)) |
          (!is.na(evt_name) & grepl("water", evt_name, ignore.case = TRUE)) |
          (!is.na(fri_allfir) & fri_allfir == -9999),
        NA_real_,
        vdep_value
      )
    )

  hex_path <- file.path(outputs_dir, "landfire_hexes.gpkg")
  unlink(hex_path)
  st_write(hexs, hex_path, delete_layer = TRUE, quiet = TRUE)

  shp_blob <- shp |>
    st_transform(4326) |>
    st_make_valid()
  blob_path <- file.path(outputs_dir, "shp_blob.gpkg")
  unlink(blob_path)
  st_write(shp_blob, blob_path, delete_layer = TRUE, quiet = TRUE)

  yaml_lines <- c(
    paste0("bps: ", product_manifest$bps),
    paste0("evt: ", product_manifest$evt),
    paste0("evc: ", product_manifest$evc),
    paste0("evh: ", product_manifest$evh),
    paste0("sclass: ", product_manifest$sclass),
    paste0("vdep: ", product_manifest$vdep),
    paste0("fbfm13: ", product_manifest$fbfm13),
    paste0("fbfm40: ", product_manifest$fbfm40),
    paste0("note: \"", product_manifest$note, "\"")
  )
  writeLines(yaml_lines, file.path(outputs_dir, "product_manifest.yml"))

  list(
    shp = shp,
    stacked_rasters = stacked_rasters,
    bps_r = bps_r,
    evt_r = evt_r,
    evc_r = evc_r,
    evh_r = evh_r,
    scls_r = scls_r,
    vdep_r = vdep_r,
    fbfm13_r = fbfm13_r,
    fbfm40_r = fbfm40_r,
    bps_conus_atts = bps_conus_atts,
    evt_conus_atts = evt_conus_atts,
    scl_conus_atts = scl_conus_atts,
    vdep_conus_atts = vdep_conus_atts,
    evc_conus_atts = evc_conus_atts,
    evh_conus_atts = evh_conus_atts,
    fbfm13_conus_atts = fbfm13_conus_atts,
    fbfm40_conus_atts = fbfm40_conus_atts,
    product_manifest = product_manifest,
    hex_path = hex_path
  )
}
