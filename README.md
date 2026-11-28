# JDSF Map App

Shiny map app for the Jackson Demonstration State Forest inventory data.

## Repository contents

- `app.R` — Shiny application.
- `data/` — the forest boundary, CFI and FRI inventory GeoPackages, CFI plot visits, and optional road and watercourse geodatabases.
- `www/` — the logo and local JDSF recreation map tiles used by the app.

## Run locally

Install the app's R package dependencies, then run from this directory:

```r
install.packages(c(
  "shiny", "sf", "leaflet", "ggplot2", "tidyr", "plotly", "dplyr",
  "units", "leaflet.extras", "htmltools", "jsonlite", "httr",
  "htmlwidgets", "scales"
))
shiny::runApp()
```

The USGS Topo basemap and CAL FIRE THP layers are fetched from their public web services.
