# Shared helpers for lf_assessment_maker

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || (is.character(x) && !nzchar(x))) y else x

parse_args <- function(args = commandArgs(trailingOnly = TRUE)) {
  out <- list(
    aoi = NULL,
    name = NULL,
    outdir = NULL,
    email = Sys.getenv("LANDFIRE_EMAIL", unset = ""),
    shared = NULL,
    template = NULL,
    landfire_tif = NULL,
    acres_target = 10000,
    skip_download = FALSE,
    skip_gis = FALSE,
    render = TRUE,
    help = FALSE
  )

  i <- 1
  while (i <= length(args)) {
    key <- args[[i]]
    if (key %in% c("-h", "--help")) {
      out$help <- TRUE
      i <- i + 1
      next
    }
    if (!startsWith(key, "--")) {
      stop("Unexpected argument: ", key, call. = FALSE)
    }
    flag <- substring(key, 3)
    if (flag %in% c("skip-download", "skip-gis", "render", "no-render")) {
      if (flag == "no-render") out$render <- FALSE
      if (flag == "render") out$render <- TRUE
      if (flag == "skip-download") out$skip_download <- TRUE
      if (flag == "skip-gis") out$skip_gis <- TRUE
      i <- i + 1
      next
    }
    if (i == length(args)) stop("Missing value for ", key, call. = FALSE)
    val <- args[[i + 1]]
    field <- gsub("-", "_", flag)
    if (!field %in% names(out)) stop("Unknown flag: ", key, call. = FALSE)
    if (field == "acres_target") val <- as.numeric(val)
    out[[field]] <- val
    i <- i + 2
  }
  out
}

print_usage <- function() {
  cat(
    "Usage:\n",
    "  Rscript R/run_assessment.R --aoi path/to/aoi.zip --name \"Landscape Name\" --outdir assessments/slug\n\n",
    "Flags:\n",
    "  --aoi            Shapefile zip (or path to .shp)\n",
    "  --name           Landscape display name\n",
    "  --outdir         Assessment working directory\n",
    "  --email          LANDFIRE API email (or set LANDFIRE_EMAIL)\n",
    "  --shared         Shared lookup directory (default: ./shared)\n",
    "  --template       Quarto template directory (default: ./template)\n",
    "  --landfire-tif   Reuse an existing stacked LANDFIRE GeoTIFF\n",
    "  --acres-target   Target hex area in acres (default: 10000)\n",
    "  --skip-download  Do not call LANDFIRE API; require existing tif\n",
    "  --skip-gis       Skip GIS; only stage site + optional render\n",
    "  --no-render      Skip quarto render\n",
    "  --help           Show this help\n",
    sep = ""
  )
}

repo_root <- function() {
  # Prefer project root when running from repo; fall back to getwd()
  here <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (dir.exists(file.path(here, "R")) && dir.exists(file.path(here, "template"))) {
    return(here)
  }
  # when sourced as R/run_assessment.R from elsewhere
  script <- sys.frames()[[1]]$ofile
  if (!is.null(script)) {
    return(normalizePath(file.path(dirname(script), ".."), winslash = "/", mustWork = TRUE))
  }
  here
}

ensure_dir <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

find_shp <- function(dir) {
  shps <- list.files(dir, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)
  if (length(shps) == 0) stop("No .shp found under ", dir, call. = FALSE)
  if (length(shps) > 1) {
    message("Multiple shapefiles found; using first: ", shps[[1]])
  }
  shps[[1]]
}

unpack_aoi <- function(aoi_path, aoi_dir) {
  aoi_path <- normalizePath(aoi_path, winslash = "/", mustWork = TRUE)
  if (dir.exists(aoi_dir)) unlink(aoi_dir, recursive = TRUE)
  ensure_dir(aoi_dir)

  if (grepl("\\.zip$", aoi_path, ignore.case = TRUE)) {
    utils::unzip(aoi_path, exdir = aoi_dir)
  } else if (grepl("\\.shp$", aoi_path, ignore.case = TRUE)) {
    base <- tools::file_path_sans_ext(aoi_path)
    for (ext in c(".shp", ".shx", ".dbf", ".prj", ".cpg", ".sbn", ".sbx")) {
      src <- paste0(base, ext)
      if (file.exists(src)) file.copy(src, file.path(aoi_dir, basename(src)), overwrite = TRUE)
    }
  } else {
    stop("--aoi must be a .zip or .shp path", call. = FALSE)
  }

  src_shp <- find_shp(aoi_dir)
  # Normalize names to boundary.* for Quarto
  src_base <- tools::file_path_sans_ext(src_shp)
  for (ext in c(".shp", ".shx", ".dbf", ".prj", ".cpg", ".sbn", ".sbx")) {
    src <- paste0(src_base, ext)
    if (file.exists(src)) {
      file.rename(src, file.path(aoi_dir, paste0("boundary", ext)))
    }
  }
  file.path(aoi_dir, "boundary.shp")
}

stage_shared_inputs <- function(shared_dir, inputs_dir) {
  ensure_dir(inputs_dir)
  needed <- c(
    "LF22_EVC_230_acc.csv",
    "LF22_EVH_230_acc.csv",
    "ref_con_long.csv",
    "bps_model_number_name.csv",
    "scls_descriptions.csv",
    "evc_group_acc.csv",
    "evh_group_acc.csv",
    "conus_mapzones_102611.shp",
    "conus_mapzones_102611.shx",
    "conus_mapzones_102611.dbf",
    "conus_mapzones_102611.prj"
  )
  for (f in needed) {
    src <- file.path(shared_dir, f)
    if (!file.exists(src)) {
      # mapzones optional extras
      if (grepl("conus_mapzones", f) && !grepl("\\.shp$", f)) next
      stop("Missing shared input: ", src, call. = FALSE)
    }
    file.copy(src, file.path(inputs_dir, f), overwrite = TRUE)
  }
  # optional spatial index sidecars
  for (ext in c(".sbn", ".sbx", ".shp.xml")) {
    src <- file.path(shared_dir, paste0("conus_mapzones_102611", ext))
    if (file.exists(src)) file.copy(src, file.path(inputs_dir, basename(src)), overwrite = TRUE)
  }
}

build_data_zip <- function(outdir) {
  outdir <- normalizePath(outdir, winslash = "/", mustWork = TRUE)
  downloads <- ensure_dir(file.path(outdir, "downloads"))
  zip_path <- file.path(downloads, "assessment_data.zip")
  if (file.exists(zip_path)) unlink(zip_path)

  manifest <- c(
    "LANDFIRE-Powered Landscape Assessment — data package",
    paste0("Created: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    "",
    "Contents:",
    "  aoi/            Assessment boundary shapefile",
    "  outputs/        Clipped rasters, attribute tables, hexes, summaries",
    "  outputs/qgis/   Categorical map rasters + .qml styles for QGIS (see QGIS_README.txt)",
    "  outputs/maps/   Print-ready PNG (300 dpi) + PDF maps (same legends as qgis/)",
    "  config.yml      Quarto/runtime paths and landscape name",
    "  meta.yml        Assessment metadata (if present)",
    "",
    "Source products: landfire.gov"
  )
  writeLines(manifest, file.path(outdir, "DOWNLOAD_README.txt"))

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(outdir)

  members <- c("aoi", "outputs", "DOWNLOAD_README.txt")
  if (file.exists("config.yml")) members <- c(members, "config.yml")
  if (file.exists("meta.yml")) members <- c(members, "meta.yml")
  missing <- members[!file.exists(members)]
  if (length(missing)) {
    stop("Cannot build data zip; missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }

  # zip relative to assessment root so paths inside archive are clean
  status <- utils::zip(
    zipfile = file.path("downloads", "assessment_data.zip"),
    files = members,
    flags = "-r9X"
  )
  if (!identical(status, 0L) && !file.exists(zip_path)) {
    stop("Failed to create ", zip_path, call. = FALSE)
  }
  message("Data package: ", zip_path, " (",
          round(file.info(zip_path)$size / (1024^2), 1), " MB)")
  normalizePath(zip_path, winslash = "/", mustWork = TRUE)
}

stage_quarto_site <- function(template_dir, outdir, landscape_name) {
  files <- c(
    "_quarto.yml", "index.qmd", "past.qmd", "present.qmd", "departure.qmd",
    "data.qmd", "about.qmd", "_theme.R",
    "styles.css", "styles-flatly.css", "styles-darkly.css"
  )
  for (f in files) {
    src <- file.path(template_dir, f)
    if (!file.exists(src)) stop("Missing template file: ", src, call. = FALSE)
    file.copy(src, file.path(outdir, f), overwrite = TRUE)
  }
  assets_src <- file.path(template_dir, "assets")
  assets_dst <- file.path(outdir, "assets")
  if (dir.exists(assets_dst)) unlink(assets_dst, recursive = TRUE)
  if (dir.exists(assets_src)) {
    file.copy(assets_src, outdir, recursive = TRUE, overwrite = TRUE)
  }

  # Tiny config sourced by Quarto pages (keeps paths stable per assessment)
  writeLines(
    c(
      paste0("landscape_name <- ", deparse(landscape_name)),
      "aoi_shp <- \"aoi/boundary.shp\"",
      "hexes_gpkg <- \"outputs/landfire_hexes.gpkg\"",
      "outputs_dir <- \"outputs\"",
      "inputs_dir <- \"inputs\""
    ),
    file.path(outdir, "_config.R")
  )

  invisible(TRUE)
}

yaml_quote <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  paste0("\"", x, "\"")
}

write_config <- function(outdir, landscape_name, aoi_shp) {
  path <- file.path(outdir, "config.yml")
  if (requireNamespace("yaml", quietly = TRUE)) {
    yaml::write_yaml(
      list(
        landscape_name = landscape_name,
        aoi_shp = "aoi/boundary.shp",
        hexes_gpkg = "outputs/landfire_hexes.gpkg",
        outputs_dir = "outputs",
        inputs_dir = "inputs"
      ),
      path
    )
  } else {
    writeLines(
      c(
        paste0("landscape_name: ", yaml_quote(landscape_name)),
        "aoi_shp: \"aoi/boundary.shp\"",
        "hexes_gpkg: \"outputs/landfire_hexes.gpkg\"",
        "outputs_dir: \"outputs\"",
        "inputs_dir: \"inputs\""
      ),
      path
    )
  }
  path
}

read_assessment_config <- function(path = "config.yml") {
  if (requireNamespace("yaml", quietly = TRUE)) {
    return(yaml::read_yaml(path))
  }
  # Minimal fallback parser for our simple config.yml
  lines <- readLines(path, warn = FALSE)
  out <- list()
  for (line in lines) {
    if (!grepl(":", line, fixed = TRUE)) next
    parts <- strsplit(line, ":", fixed = TRUE)[[1]]
    key <- trimws(parts[[1]])
    val <- trimws(paste(parts[-1], collapse = ":"))
    val <- gsub("^\"|\"$", "", val)
    out[[key]] <- val
  }
  out
}
