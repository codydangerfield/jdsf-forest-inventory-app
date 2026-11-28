# JDSF Forest Inventory App

An interactive Shiny dashboard for exploring forest inventory data from Jackson Demonstration State Forest (JDSF). Use the hosted app in a browser, or download this repository and run the app locally in R or RStudio.

## Open the app

- **Hosted app:** [JDSF Forest Inventory Viewer](https://u455bi-cody-dangerfield.shinyapps.io/JDSF_ForestInventoryViewer/)
- **Run locally:** clone or download this repository and follow [the local setup steps](#run-locally).

## What the app does

Choose the Continuous Forest Inventory (CFI) or Forest Resource Inventory (FRI), then explore the inventory spatially and through summary views.

- **Spatial View:** map inventory plots and choose a basemap. Set an area of interest by drawing a polygon, uploading a boundary (zipped shapefile, GeoPackage, or GeoJSON), or selecting a CAL FIRE Timber Harvest Plan by project name or HD number. Roads and watercourses are optional map layers.
- **Stand Table:** select an inventory year, species or species group, tree metric, and minimum DBH. View per-acre values by 2-inch DBH class and export the stand table as CSV.
- **AOI Summary:** review the active boundary’s acreage and plot count, plus estimates for the full active selection and its species or group breakdown. The summary includes trees per acre, basal area, board feet per acre, standard errors, and QMD; export it as CSV.
- **Temporal Trends:** compare annual inventory measurements for the active area, choose a species or group and DBH threshold, inspect values on hover, and export the trend data as CSV.
- **About:** read details about the inventory sources, sampling designs, and estimates.

CFI contains permanent plots measured periodically from 1959 through 2020. FRI contains forest-wide inventories from 2005 and 2017. The trend controls enforce a minimum DBH of 7 inches for CFI and 5 inches for FRI.

## Screenshots

### Spatial View

![Spatial View with inventory plots, JDSF boundary, basemap selector, and AOI controls](images/UI_spatial_view.png)

<details>
<summary>Area-of-interest options</summary>

Draw a polygon on the map:

![Drawing a custom AOI polygon](images/UI_spatial_view_draw_AOI.png)

Upload a boundary file:

![Uploading an AOI boundary file](images/UI_spatial_view_upload_AOI.png)

Select a CAL FIRE Timber Harvest Plan:

![Selecting a THP as the active AOI](images/UI_spatial_view_THPS_AOI.png)

</details>

### Stand Table and AOI Summary

<img src="images/UI_Stand_Table_Inputs.png" width="25%" alt="Stand Table controls">

![Stand Table chart by DBH class](images/UI_Stand_Table_Barchart.png)

![AOI Summary with estimates and standard errors](images/UI_Stand_Table_AOI_Summary.png)

### Temporal Trends

![Temporal trends charts](images/UI_Temporal_Trends.png)

## Run locally

### 1. Download the repository

With Git:

```sh
git clone https://github.com/codydangerfield/jdsf-forest-inventory-app.git
cd jdsf-forest-inventory-app
```

Or use GitHub’s **Code → Download ZIP** button, then extract the ZIP. In RStudio, open the downloaded folder as the working directory.

### 2. Install the R packages

Run this once in R or RStudio:

```r
install.packages(c(
  "shiny", "sf", "leaflet", "ggplot2", "tidyr", "plotly", "dplyr",
  "units", "leaflet.extras", "htmltools", "jsonlite", "httr",
  "htmlwidgets", "scales"
))
```

### 3. Start the app

From the repository folder, run:

```r
shiny::runApp()
```

The app reads its inventory and spatial data from `data/` and serves its bundled recreation-map tiles and logo from `www/`. Internet access is needed for online basemaps, CAL FIRE Timber Harvest Plan services, and hosted canopy-height tiles.

## Repository contents

```text
app.R
data/
  CFI_PLOT_VISITS.csv
  JDSF_Boundary_WGS84.gpkg
  JDSF_CFI_Master.gpkg
  JDSF_FRI_MASTER.gpkg
  JDSF_Roads.gdb/
  JDSF_Watercourses.gdb/
images/                         # README screenshots
www/
  MTS_Logo.webp
  recmap/{zoom}/{x}/{y}.png     # Bundled JDSF recreation-map tiles
```
