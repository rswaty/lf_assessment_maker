# Shared helpers for lf_assessment_maker

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) return(y)
  # Vector-safe: dplyr passes whole columns into this operator.
  if (is.character(x)) {
    if (length(x) == 1L) {
      if (is.na(x) || !nzchar(x)) return(y)
      return(x)
    }
    blank <- is.na(x) | !nzchar(x)
    if (any(blank)) x[blank] <- if (length(y) == 0) "" else y[[1]]
  }
  x
}

parse_args <- function(args = commandArgs(trailingOnly = TRUE)) {
  out <- list(
    aoi = NULL,
    name = NULL,
    outdir = NULL,
    slug = NULL,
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
    "  --slug           URL slug for GitHub Pages (docs/<slug>/); default from meta.yml\n",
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
    "data.qmd", "about.qmd", "_theme.R", "_overlays.R",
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

#' URL-safe assessment slug (for GitHub Pages path docs/<slug>/).
sanitize_slug <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x <- gsub("_+", "_", x)
  if (!nzchar(x)) stop("Empty assessment slug", call. = FALSE)
  x
}

#' Resolve slug from meta.yml, optional override, or outdir basename.
assessment_slug <- function(outdir, slug = NULL) {
  if (!is.null(slug) && nzchar(slug)) return(sanitize_slug(slug))
  meta_path <- file.path(outdir, "meta.yml")
  if (file.exists(meta_path)) {
    meta <- read_assessment_config(meta_path)
    if (!is.null(meta$slug) && nzchar(as.character(meta$slug))) {
      return(sanitize_slug(meta$slug))
    }
  }
  sanitize_slug(basename(normalizePath(outdir, winslash = "/", mustWork = FALSE)))
}

ensure_meta_slug <- function(outdir, landscape_name, slug) {
  meta_path <- file.path(outdir, "meta.yml")
  slug <- sanitize_slug(slug)
  if (file.exists(meta_path)) {
    meta <- read_assessment_config(meta_path)
  } else {
    meta <- list()
  }
  meta$landscape_name <- meta$landscape_name %||% landscape_name
  meta$slug <- slug
  if (requireNamespace("yaml", quietly = TRUE)) {
    yaml::write_yaml(meta, meta_path)
  } else {
    lines <- vapply(names(meta), function(k) {
      paste0(k, ": ", yaml_quote(as.character(meta[[k]])))
    }, character(1))
    writeLines(lines, meta_path)
  }
  invisible(slug)
}

#' Build hub index at docs/index.html listing published assessments.
write_pages_hub <- function(pages_root) {
  pages_root <- ensure_dir(pages_root)
  dirs <- list.dirs(pages_root, full.names = TRUE, recursive = FALSE)
  rows <- list()
  for (d in dirs) {
    idx <- file.path(d, "index.html")
    if (!file.exists(idx)) next
    slug <- basename(d)
    # Prefer assessment meta if present alongside publish
    name <- slug
    meta_candidates <- c(
      file.path(dirname(pages_root), "assessments", slug, "meta.yml"),
      file.path(d, "meta.yml")
    )
    # Also scan assessments/*/meta.yml for matching slug
    assess_root <- file.path(dirname(pages_root), "assessments")
    if (dir.exists(assess_root)) {
      for (m in list.files(assess_root, pattern = "^meta\\.yml$", recursive = TRUE, full.names = TRUE)) {
        meta <- tryCatch(read_assessment_config(m), error = function(e) NULL)
        if (is.null(meta)) next
        if (identical(sanitize_slug(meta$slug %||% ""), slug)) {
          name <- as.character(meta$landscape_name %||% name)
          break
        }
      }
    }
    for (m in meta_candidates) {
      if (!file.exists(m)) next
      meta <- tryCatch(read_assessment_config(m), error = function(e) NULL)
      if (!is.null(meta$landscape_name)) name <- as.character(meta$landscape_name)
    }
    rows[[length(rows) + 1L]] <- sprintf(
      '    <li><a href="%s/">%s</a> <span class="slug">/%s/</span></li>',
      slug, htmltools_escape(name), slug
    )
  }
  items <- if (length(rows)) paste(rows, collapse = "\n") else
    '    <li><em>No assessments published yet.</em></li>'

  html <- paste0(
    "<!DOCTYPE html>\n",
    "<html lang=\"en\">\n<head>\n",
    "  <meta charset=\"utf-8\">\n",
    "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n",
    "  <title>LANDFIRE Landscape Assessments</title>\n",
    "  <style>\n",
    "    :root { --ink:#1c2421; --muted:#5c6b64; --spruce:#1b3d34; --line:#d8e0db; --bg:#f6f7f5; }\n",
    "    body { font-family: system-ui, sans-serif; color: var(--ink); background: var(--bg);\n",
    "           max-width: 40rem; margin: 3rem auto; padding: 0 1.25rem; line-height: 1.5; }\n",
    "    h1 { color: var(--spruce); font-size: 1.75rem; margin-bottom: 0.35rem; }\n",
    "    p { color: var(--muted); }\n",
    "    ul { list-style: none; padding: 0; margin: 1.5rem 0; }\n",
    "    li { background: #fff; border: 1px solid var(--line); border-radius: 10px;\n",
    "         padding: 0.85rem 1rem; margin: 0.6rem 0; }\n",
    "    a { color: var(--spruce); font-weight: 600; text-decoration: none; }\n",
    "    a:hover { text-decoration: underline; }\n",
    "    .slug { color: var(--muted); font-size: 0.85rem; margin-left: 0.35rem; }\n",
    "  </style>\n",
    "</head>\n<body>\n",
    "  <h1>LANDFIRE Landscape Assessments</h1>\n",
    "  <p>Select an assessment. Each landscape has a stable URL under this site.</p>\n",
    "  <ul>\n", items, "\n  </ul>\n",
    "</body>\n</html>\n"
  )
  writeLines(html, file.path(pages_root, "index.html"), useBytes = TRUE)
  # Help GitHub Pages treat this as a static site
  writeLines("", file.path(pages_root, ".nojekyll"))
  invisible(file.path(pages_root, "index.html"))
}

htmltools_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

#' Copy rendered assessment site into repo-root docs/<slug>/ for GitHub Pages.
publish_assessment_pages <- function(outdir, repo_root = NULL, slug = NULL,
                                     landscape_name = NULL) {
  outdir <- normalizePath(outdir, winslash = "/", mustWork = TRUE)
  repo_root <- repo_root %||% {
    if (dir.exists(file.path(getwd(), "docs")) || dir.exists(file.path(getwd(), "R"))) {
      normalizePath(getwd(), winslash = "/")
    } else {
      normalizePath(file.path(outdir, "..", ".."), winslash = "/")
    }
  }
  site_src <- file.path(outdir, "docs")
  if (!dir.exists(site_src) || !file.exists(file.path(site_src, "index.html"))) {
    stop("No rendered site at ", site_src, "; run with render first", call. = FALSE)
  }
  slug <- assessment_slug(outdir, slug)
  if (is.null(landscape_name) || !nzchar(landscape_name)) {
    meta <- tryCatch(read_assessment_config(file.path(outdir, "meta.yml")), error = function(e) list())
    landscape_name <- meta$landscape_name %||% basename(outdir)
  }
  ensure_meta_slug(outdir, landscape_name = landscape_name, slug = slug)

  pages_root <- ensure_dir(file.path(repo_root, "docs"))
  dest <- file.path(pages_root, slug)
  if (dir.exists(dest)) unlink(dest, recursive = TRUE)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)

  # Copy site contents into docs/<slug>/
  ok <- file.copy(list.files(site_src, full.names = TRUE), dest, recursive = TRUE, overwrite = TRUE)
  if (any(!ok)) warning("Some files failed to copy into ", dest, call. = FALSE)

  # Drop accidental nested assessment trees if present
  junk <- file.path(dest, "assessments")
  if (dir.exists(junk)) unlink(junk, recursive = TRUE)

  # The data zip is hosted on GitHub Releases, not in git: keep it out of docs/
  zip_copy <- file.path(dest, "downloads", "assessment_data.zip")
  if (file.exists(zip_copy)) unlink(zip_copy)

  # Remove obsolete root-level site files from earlier single-assessment publishes
  keep <- c(slug, "index.html", ".nojekyll")
  for (nm in list.files(pages_root, all.files = TRUE, no.. = TRUE)) {
    if (nm %in% keep) next
    # Keep other assessment slug directories (dirs that contain index.html)
    p <- file.path(pages_root, nm)
    if (dir.exists(p) && file.exists(file.path(p, "index.html"))) next
    unlink(p, recursive = TRUE)
  }

  write_pages_hub(pages_root)
  message(
    "Published Pages site: ", dest, "\n",
    "  URL path: /", slug, "/\n",
    "  Hub: ", file.path(pages_root, "index.html")
  )
  invisible(list(slug = slug, dest = dest, hub = file.path(pages_root, "index.html")))
}
