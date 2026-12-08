# lf_assessment_maker

Local-first tool that turns an AOI shapefile into a Monongahela-style LANDFIRE Quarto website (Home / Past / Present / Departure / Data / About).

## Quick start (local)

From the repo root:

```bash
export PATH="$HOME/.local/quarto-1.7.32/bin:$PATH"

Rscript R/run_assessment.R \
  --aoi assessments/two_hearted_river/aoi.zip \
  --name "Two Hearted River Watershed" \
  --outdir assessments/two_hearted_river \
  --email you@example.com
```

Reuse an existing LANDFIRE stack (skips the slow API download):

```bash
Rscript R/run_assessment.R \
  --aoi assessments/two_hearted_river/aoi.zip \
  --name "Two Hearted River Watershed" \
  --outdir assessments/two_hearted_river \
  --landfire-tif path/to/landfire_data.tif \
  --skip-download
```

Rendered site (local): `assessments/two_hearted_river/docs/index.html`  
Published Pages site: `docs/<slug>/` (e.g. `docs/two_hearted/`) →  
`https://rswaty.github.io/lf_assessment_maker/two_hearted/`  
Hub: `https://rswaty.github.io/lf_assessment_maker/`  
Data zip (also linked from the Data page): `assessments/two_hearted_river/downloads/assessment_data.zip`  
Set `slug:` in `meta.yml` (or `--slug`) for the URL path.

GIS / Quarto-only:

```bash
Rscript R/run_assessment.R ... --no-render   # GIS + zip only
Rscript R/run_assessment.R ... --skip-gis    # restage site + zip + render
```

## AOI upload contract

```text
assessments/<slug>/
  aoi.zip      # .shp .shx .dbf .prj
  meta.yml     # landscape_name: "..."
```

## Layout

| Path | Role |
|------|------|
| `R/run_assessment.R` | CLI entrypoint |
| `R/gis_download_hex.R` | LANDFIRE download + hex attribution |
| `R/gis_clip_atts.R` | Clip rasters, attribute tables, VDEP |
| `template/` | Quarto website template |
| `shared/` | Lookup CSVs + mapzones used by every assessment |
| `assessments/two_hearted_river/` | Current test landscape (MI HUC10) |

## Requirements

R packages: `sf`, `terra`, `exactextractr`, `rlandfire`, `tidyverse`, `janitor`, `foreign`, `leaflet`, `leaflet.providers`, `tmap`, `DT`, `scales`, `RColorBrewer`, `yaml` (optional)

Also: [Quarto](https://quarto.org/) on `PATH` (this machine also has `~/.local/quarto-1.7.32/bin/quarto`), and a LANDFIRE email (`--email` or `LANDFIRE_EMAIL`).
