# Optional TNC property boundaries for assessment maps.
# Drawn as a dark grey line on a thicker white casing so the outline
# stays visible on the topo basemap and on colored hexes.

lf_tnc_group <- "TNC properties"

lf_read_tnc <- function(inputs_dir = "inputs") {
  if (!dir.exists(inputs_dir)) return(NULL)
  hits <- list.files(
    inputs_dir,
    pattern = "[Tt][Nn][Cc].*\\.shp$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (!length(hits)) return(NULL)
  tnc <- tryCatch(sf::st_read(hits[[1]], quiet = TRUE), error = function(e) NULL)
  if (is.null(tnc) || !nrow(tnc)) return(NULL)
  tnc <- sf::st_zm(tnc, drop = TRUE, what = "ZM")
  sf::st_transform(sf::st_make_valid(tnc), 4326)
}

lf_tnc_labels <- function(tnc) {
  for (col in c("PUBLIC_NA", "MA_NAME", "NAME", "name")) {
    if (col %in% names(tnc)) {
      lab <- as.character(tnc[[col]])
      lab[!nzchar(lab) | is.na(lab)] <- "TNC property"
      return(lab)
    }
  }
  rep("TNC property", nrow(tnc))
}

lf_with_tnc_group <- function(groups, tnc) {
  if (is.null(tnc) || !nrow(tnc)) groups else c(groups, lf_tnc_group)
}

# White casing first, then the dark grey line, both in one toggle group.
lf_add_tnc <- function(map, tnc) {
  if (is.null(tnc) || !nrow(tnc)) return(map)
  labs <- lf_tnc_labels(tnc)
  lab_opts <- leaflet::labelOptions(
    style = list("font-weight" = "normal", padding = "3px 8px"),
    textsize = "15px",
    direction = "auto"
  )
  map %>%
    leaflet::addPolygons(
      data = tnc,
      fill = FALSE,
      color = "#FFFFFF",
      weight = 6,
      opacity = 1,
      group = lf_tnc_group,
      options = leaflet::pathOptions(pane = "overlayPane")
    ) %>%
    leaflet::addPolygons(
      data = tnc,
      fill = FALSE,
      color = "#3A3A3A",
      weight = 2.5,
      opacity = 1,
      label = labs,
      labelOptions = lab_opts,
      group = lf_tnc_group,
      options = leaflet::pathOptions(pane = "overlayPane")
    )
}
