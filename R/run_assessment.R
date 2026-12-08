#!/usr/bin/env Rscript

# Local entrypoint:
#   Rscript R/run_assessment.R \
#     --aoi assessments/two_hearted_river/aoi.zip \
#     --name "Two Hearted River Watershed" \
#     --outdir assessments/two_hearted_river \
#     --email you@example.com

suppressPackageStartupMessages({
  # Intentionally light here; GIS libs load inside GIS functions
})

args_raw <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args_raw, value = TRUE)
script_path <- if (length(file_arg)) {
  normalizePath(sub("^--file=", "", file_arg[[1]]), winslash = "/")
} else {
  normalizePath("R/run_assessment.R", winslash = "/")
}
r_dir <- dirname(script_path)
root <- normalizePath(file.path(r_dir, ".."), winslash = "/")

source(file.path(r_dir, "utils.R"))
source(file.path(r_dir, "gis_download_hex.R"))
source(file.path(r_dir, "gis_clip_atts.R"))
source(file.path(r_dir, "gis_qgis_styles.R"))
source(file.path(r_dir, "gis_print_maps.R"))

opts <- parse_args(commandArgs(trailingOnly = TRUE))
if (isTRUE(opts$help)) {
  print_usage()
  quit(save = "no", status = 0)
}

if (is.null(opts$aoi) || is.null(opts$name) || is.null(opts$outdir)) {
  print_usage()
  stop("--aoi, --name, and --outdir are required", call. = FALSE)
}

shared_dir <- opts$shared %||% file.path(root, "shared")
template_dir <- opts$template %||% file.path(root, "template")
outdir <- ensure_dir(opts$outdir)
aoi_dir <- file.path(outdir, "aoi")
inputs_dir <- file.path(outdir, "inputs")
outputs_dir <- file.path(outdir, "outputs")

message("Repo root: ", root)
message("Assessment outdir: ", outdir)

aoi_shp <- unpack_aoi(opts$aoi, aoi_dir)
stage_shared_inputs(shared_dir, inputs_dir)
write_config(outdir, opts$name, aoi_shp)
stage_quarto_site(template_dir, outdir, opts$name)

if (!isTRUE(opts$skip_gis)) {
  gis <- run_download_and_hex(
    aoi_shp = aoi_shp,
    landscape_name = opts$name,
    inputs_dir = inputs_dir,
    outputs_dir = outputs_dir,
    email = opts$email %||% "",
    acres_target = opts$acres_target %||% 10000,
    landfire_tif = opts$landfire_tif,
    skip_download = isTRUE(opts$skip_download)
  )
  run_clip_and_attributes(gis, inputs_dir, outputs_dir)
  message("GIS outputs written to ", outputs_dir)
} else {
  message("Skipping GIS (--skip-gis)")
}

# QGIS categorical map kit + print-ready maps (uses clipped rasters + attribute CSVs)
if (dir.exists(outputs_dir) &&
    file.exists(file.path(outputs_dir, "evt_aoi.tif")) &&
    file.exists(file.path(outputs_dir, "evt_aoi_attributes.csv"))) {
  run_qgis_map_kit(outputs_dir)
  run_print_maps(outdir, landscape_name = opts$name)
} else {
  message("Skipping QGIS map kit / print maps (clipped EVT outputs not found)")
}

# Always refresh the downloadable data package when outputs exist
if (dir.exists(outputs_dir) && length(list.files(outputs_dir)) > 0) {
  build_data_zip(outdir)
} else {
  message("No outputs yet; skipping downloads/assessment_data.zip")
}

if (isTRUE(opts$render)) {
  quarto_bin <- Sys.which("quarto")
  if (!nzchar(quarto_bin)) {
    candidates <- c(
      path.expand("~/.local/quarto-1.7.32/bin/quarto"),
      path.expand("~/.local/bin/quarto"),
      "/opt/quarto/bin/quarto"
    )
    hit <- candidates[file.exists(candidates)]
    if (length(hit)) quarto_bin <- hit[[1]]
  }
  if (!nzchar(quarto_bin) || !file.exists(quarto_bin)) {
    warning("quarto not found on PATH; site staged but not rendered", call. = FALSE)
  } else {
    message("Rendering Quarto site...")
    status <- system2(
      quarto_bin,
      args = c("render", outdir),
      stdout = TRUE,
      stderr = TRUE
    )
    cat(paste(status, collapse = "\n"), "\n")
    if (!is.null(attr(status, "status")) && attr(status, "status") != 0) {
      stop("quarto render failed", call. = FALSE)
    }
    message("Rendered site in ", file.path(outdir, "docs"))

    # Publish under docs/<slug>/ for GitHub Pages
    # (https://<user>.github.io/<repo>/<slug>/)
    pub <- publish_assessment_pages(
      outdir,
      repo_root = root,
      slug = opts$slug,
      landscape_name = opts$name
    )
    message("Published under docs/", pub$slug, "/")
  }
} else {
  message("Skipping render (--no-render). Quarto files staged in ", outdir)
}

message("Done. Open ", file.path(outdir, "docs", "index.html"), " after render.")
