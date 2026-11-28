# JDSF Inventory Dashboard
# The app keeps spatial plot locations separate from inventory measurements.
# Spatial selection chooses plot IDs; tree layers supply measurements. CFI
# plot-year visit records provide year-specific denominators, including visits
# where no tree rows exist (recorded true-zero plots).
library(shiny)
library(sf)
library(leaflet)
library(ggplot2)
library(tidyr)
library(plotly)
library(dplyr)

# Optional but recommended for deployment stability:
library(units)          # Used for units::set_units()
library(leaflet.extras) # Used for leaflet.extras::addDrawToolbar()

# --- 1. DATA PREPARATION ---
# Load core data once at startup. Larger optional map overlays are read only
# when selected and then cached for reuse by app sessions.
# Prefer ordinary numeric output in labels/tables and cap AOI upload size to
# keep in-memory Shiny processing bounded.
options(scipen = 999)
options(shiny.maxRequestSize = 30 * 1024^2)

# The forest boundary defines the default area, map outline, and geometry used
# when querying CAL FIRE timber harvest plans.
JDSF <- st_read(file.path("data", "JDSF_Boundary_WGS84.gpkg"), layer = "JDSF_Boundary_WGS84")

road_type_colors <- c(
  "Secondary Road" = "#FF0000",
  "Permanent" = "#000000",
  "Seasonal" = "#A0522D",
  "Temporary" = "#FFA77F",
  "Historic Road" = "#B2B2B2"
)

get_road_color <- function(type) {
  colors <- unname(road_type_colors[as.character(type)])
  colors[is.na(colors)] <- "#888888"
  colors
}

get_road_dash <- function(type) {
  type <- as.character(type)
  dashes <- rep(NA_character_, length(type))
  dashes[which(type == "Seasonal")] <- "6, 4"
  dashes[which(type == "Temporary")] <- "3, 3"
  dashes[which(type == "Historic Road")] <- "1, 3"
  dashes
}

# Cache optional map overlays only after the first request for each layer.
map_overlay_cache <- new.env(parent = emptyenv())

load_jdsf_map_overlay <- function(name) {
  if (!exists(name, envir = map_overlay_cache, inherits = FALSE)) {
    layer <- switch(name,
      roads = {
        roads <- st_read(
          dsn = file.path("data", "JDSF_Roads.gdb"),
          layer = "JDSF_Roads",
          quiet = TRUE
        ) |>
          st_transform(4326)
        roads$RD_TYPE <- trimws(as.character(roads$RD_TYPE))
        roads
      },
      watercourses = {
        watercourses <- st_read(
          dsn = file.path("data", "JDSF_Watercourses.gdb"),
          layer = "JDSF_Watercourses",
          quiet = TRUE
        ) |>
          st_transform(4326)
        if (!"NAME" %in% names(watercourses)) watercourses$NAME <- NA_character_
        if (!"WTR_CLASS" %in% names(watercourses)) watercourses$WTR_CLASS <- NA_character_
        watercourses$NAME <- as.character(watercourses$NAME)
        watercourses$WTR_CLASS <- as.character(watercourses$WTR_CLASS)
        watercourses
      },
      watercourse_buffers = st_read(
        dsn = file.path("data", "JDSF_Watercourses.gdb"),
        layer = "JDSF_Watercourse_Buffers",
        quiet = TRUE
      ),
      stop("Unknown JDSF map overlay: ", name)
    )
    assign(name, layer, envir = map_overlay_cache)
  }

  get(name, envir = map_overlay_cache, inherits = FALSE)
}

add_jdsf_map_overlay <- function(map, group) {
  if (identical(group, "JDSF Roads")) {
    roads <- load_jdsf_map_overlay("roads")
    if (nrow(roads) > 0) {
      map <- map %>% addPolylines(
        data = roads,
        color = ~get_road_color(RD_TYPE),
        dashArray = ~get_road_dash(RD_TYPE),
        weight = 2.5, opacity = 0.9,
        options = pathOptions(pane = "roads_pane"),
        group = group
      )
    }
  } else if (identical(group, "Watercourses")) {
    watercourses <- load_jdsf_map_overlay("watercourses")
    if (nrow(watercourses) > 0) {
      watercourse_names <- as.character(watercourses$NAME)
      watercourse_classes <- as.character(watercourses$WTR_CLASS)
      watercourse_names[is.na(watercourse_names) | !nzchar(trimws(watercourse_names))] <- "Not available"
      watercourse_classes[is.na(watercourse_classes) | !nzchar(trimws(watercourse_classes))] <- "Not available"
      watercourse_popup <- paste0(
        "<strong>NAME:</strong> ", htmltools::htmlEscape(watercourse_names),
        "<br><strong>WTR_CLASS:</strong> ", htmltools::htmlEscape(watercourse_classes)
      )
      map <- map %>% addPolylines(
        data = watercourses,
        color = "#005CE6", weight = 2, opacity = 0.9,
        popup = watercourse_popup,
        options = pathOptions(pane = "watercourses_pane"),
        group = group
      )
    }
  } else if (identical(group, "Watercourse Buffers")) {
    buffers <- load_jdsf_map_overlay("watercourse_buffers")
    if (nrow(buffers) > 0) {
      map <- map %>% addPolygons(
        data = buffers,
        fillColor = "#005CE6", fillOpacity = 0.5,
        color = "#005CE6", weight = 1, opacity = 1,
        options = pathOptions(pane = "watercourse_buffer_pane"),
        group = group
      )
    }
  }

  map
}


# CFI point locations support mapping and AOI selection. The tree layer holds
# measured values by plot and year; the separate visit table below records the
# plot-year sampling frame, including plots without tree measurements.
cfi_pts <- st_read(file.path("data", "JDSF_CFI_Master.gpkg"), layer = "JDSF_CFI_PLOT")
cfi_trees <- st_read(file.path("data", "JDSF_CFI_Master.gpkg"), layer = "JDSF_CFI_TREE")

# This packaged CSV is the app-ready extract of Plots.xlsx at plot-year grain;
# refresh it when the source workbook changes. Standardize the join key and
# remove duplicate plot-year rows so they cannot inflate annual denominators.
cfi_plot_visits <- read.csv(file.path("data", "CFI_PLOT_VISITS.csv"), stringsAsFactors = FALSE) |>
  transmute(plot_id = trimws(as.character(plot_id)), Year = as.integer(Year)) |>
  filter(!is.na(plot_id), nzchar(plot_id), !is.na(Year)) |>
  distinct(plot_id, Year)

# FRI points define the spatial sampling locations, while FRI tree rows supply
# measurements. These two 2017 locations are outside JDSF and are excluded
# from the spatial selection set and its resulting averages.
fri_pts <- st_read(file.path("data", "JDSF_FRI_MASTER.gpkg"), layer = "JDSF_FRI_MASTER_PLOT") |>
  filter(!plot_id %in% c("FRI_2017_063-24", "FRI_2017_069-63"))
fri_trees <- st_read(file.path("data", "JDSF_FRI_MASTER.gpkg"), layer = "JDSF_FRI_MASTER_TREE") |>
  rename(Dbh = DBH)

# The FRI/CFI crosswalk retains young- and old-growth Redwood and Douglas-fir
# names, while the stand-table selector also offers those species as groups.
coast_redwood_names <- c(
  "Coast Redwood",
  "Young-Growth Coast Redwood",
  "Old-Growth Coast Redwood"
)
douglas_fir_names <- c(
  "Douglas-fir",
  "Young-Growth Douglas-fir",
  "Old-Growth Douglas-fir"
)
conifer_common_names <- c(
  coast_redwood_names,
  douglas_fir_names,
  "Bishop Pine",
  "Bolander Pine",
  "California Nutmeg",
  "Cypress",
  "Grand Fir",
  "Monterey Cypress",
  "Monterey Pine",
  "Other Conifers",
  "Pacific Yew",
  "Ponderosa Pine",
  "Pygmy Cypress",
  "Shore Pine",
  "Sitka Spruce",
  "Western Hemlock"
)
hardwood_common_names <- c(
  "Bigleaf Maple",
  "California Bay / Pepperwood",
  "California Live Oak",
  "Chinquapin",
  "Eucalyptus",
  "Live Oak",
  "Other Hardwoods",
  "Pacific Madrone",
  "Red Alder",
  "Tanoak",
  "Waxmyrtle",
  "Willow"
)

# Cache both inventory point layers in one projected geometry collection so
# each THP query can use a single spatial-intersection check.
inventory_plot_points <- c(
  st_geometry(st_transform(cfi_pts, 3310)),
  st_geometry(st_transform(fri_pts, 3310))
)
jdsf_boundary_3310 <- st_union(
  st_geometry(st_transform(st_make_valid(JDSF), 3310))
)

# Measure area in an equal-area CRS, then convert square meters to acres for
# scaling per-acre estimates to the full forest or user-selected AOI.
jdsf_acres <- JDSF |>
  st_transform(3310) |>
  st_area() |>
  sum() |>
  units::set_units(acre) |>
  as.numeric()

calfire_thp_services <- c(
  "Proposed Harvest Plans" = paste0(
    "https://services1.arcgis.com/jUJYIo9tSA7EHvfZ/arcgis/rest/services/",
    "CAL_FIRE_Proposed_Harvest_Services_view/FeatureServer/0"
  ),
  "Recent Harvest Plans (~Past 15 Years)" = paste0(
    "https://services1.arcgis.com/jUJYIo9tSA7EHvfZ/arcgis/rest/services/",
    "CAL_FIRE_Timber_Harvest_Plans_Service_view_Public/FeatureServer/0"
  ),
  "Historical Harvest Plans (~15+ Years Old)" = paste0(
    "https://services1.arcgis.com/jUJYIo9tSA7EHvfZ/arcgis/rest/services/",
    "CAL_FIRE_Timber_Harvest_Plans_Service_view_Public/FeatureServer/2"
  )
)



# Convert a valid local polygon to ArcGIS's WGS84 ring format before submitting
# the forest boundary to the CAL FIRE FeatureServer spatial query endpoint.
as_esri_polygon <- function(x) {
  x <- st_transform(st_make_valid(x), 4326)
  polygons <- st_cast(st_geometry(x), "POLYGON", warn = FALSE)
  rings <- unlist(
    lapply(polygons, function(polygon) {
      lapply(polygon, function(ring) unname(as.matrix(ring)))
    }),
    recursive = FALSE
  )
  
  jsonlite::toJSON(
    list(rings = rings, spatialReference = list(wkid = 4326)),
    auto_unbox = TRUE,
    digits = 16
  )
}

fetch_jdsf_thps <- function(thp_type) {
  # Query the chosen public service for intersecting THPs, validate its
  # response, and normalize approval dates and IDs for UI selection/popups.
  if (!thp_type %in% names(calfire_thp_services)) {
    stop("Select a valid Timber Harvest Plan type.")
  }
  
  # POST avoids putting the detailed JDSF polygon in a very long URL.
  response <- httr::POST(
    url = paste0(calfire_thp_services[[thp_type]], "/query"),
    body = list(
      f = "geojson",
      where = "1=1",
      geometry = as_esri_polygon(JDSF),
      geometryType = "esriGeometryPolygon",
      inSR = 4326,
      spatialRel = "esriSpatialRelIntersects",
      outFields = "*",
      returnGeometry = "true",
      resultRecordCount = 2000
    ),
    encode = "form",
    httr::timeout(30)
  )
  httr::stop_for_status(response, "retrieve Timber Harvest Plans from CAL FIRE")
  
  response_text <- httr::content(response, as = "text", encoding = "UTF-8")
  response_json <- jsonlite::fromJSON(response_text, simplifyVector = FALSE)
  if (!is.null(response_json$error)) {
    error_message <- response_json$error$message
    stop(if (is.null(error_message)) {
      "CAL FIRE returned an error while retrieving Timber Harvest Plans."
    } else {
      error_message
    })
  }
  
  temp_file <- tempfile(fileext = ".geojson")
  on.exit(unlink(temp_file), add = TRUE)
  writeLines(response_text, temp_file, useBytes = TRUE)
  thps <- st_make_valid(st_read(temp_file, quiet = TRUE))
  
  if (nrow(thps) == 0) {
    stop("CAL FIRE returned no Timber Harvest Plans intersecting JDSF.")
  }
  
  # Retain an exact local intersection check in case the service's spatial
  # predicate includes a feature that merely touches its query envelope.
  thps <- thps[lengths(st_intersects(thps, st_make_valid(JDSF))) > 0, ]
  if (nrow(thps) == 0) {
    stop("No Timber Harvest Plans returned by CAL FIRE intersect JDSF.")
  }
  
  required_fields <- c("PROJECT_NAME", "HD_NUM")
  missing_fields <- setdiff(required_fields, names(thps))
  if (length(missing_fields) > 0) {
    stop(paste("CAL FIRE service did not provide required field(s):", paste(missing_fields, collapse = ", ")))
  }
  
  thps$PROJECT_NAME <- trimws(as.character(thps$PROJECT_NAME))
  thps$HD_NUM <- trimws(as.character(thps$HD_NUM))
  
  if ("APPROVED" %in% names(thps)) {
    approved <- thps$APPROVED
    approved_date <- if (inherits(approved, "POSIXt")) {
      as.Date(approved)
    } else if (is.numeric(approved)) {
      as.Date(as.POSIXct(approved / 1000, origin = "1970-01-01", tz = "UTC"))
    } else {
      as.Date(substr(as.character(approved), 1, 10))
    }
    thps$APPROVED_DATE <- ifelse(is.na(approved_date), NA_character_, format(approved_date, "%Y-%m-%d"))
  } else {
    thps$APPROVED_DATE <- NA_character_
  }
  
  thps$.thp_id <- as.character(seq_len(nrow(thps)))
  thps
}

thp_values_intersecting_plots_with_centroid_in_jdsf <- function(thps) {
  # First use plot locations to shortlist THP features, then retain only
  # shortlisted features whose original geometry centroid is inside JDSF.
  thps_projected <- st_transform(thps, 3310)
  intersects_plot <- lengths(st_intersects(
    thps_projected,
    inventory_plot_points
  )) > 0
  eligible_features <- logical(nrow(thps))
  candidate_rows <- which(intersects_plot)
  if (length(candidate_rows) > 0) {
    candidate_centroids <- st_centroid(st_geometry(
      thps_projected[candidate_rows, , drop = FALSE]
    ))
    eligible_features[candidate_rows] <- lengths(st_intersects(
      candidate_centroids,
      jdsf_boundary_3310
    )) > 0
  }
  
  eligible_values <- lapply(c("PROJECT_NAME", "HD_NUM"), function(field) {
    field_values <- trimws(as.character(thps[[field]]))
    sort(unique(field_values[
      eligible_features & !is.na(field_values) & nzchar(field_values)
    ]))
  })
  
  names(eligible_values) <- c("PROJECT_NAME", "HD_NUM")
  eligible_values
}

read_aoi_file <- function(upload) {
  # Copy uploads to a temporary location so zipped shapefiles and single-file
  # formats can be read consistently. Return one valid polygon for selection.
  ext <- tolower(tools::file_ext(upload$name))
  temp_dir <- file.path(tempdir(), paste0("aoi_filter_", as.integer(Sys.time())))
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
  
  if (ext == "zip") {
    unzip(upload$datapath, exdir = temp_dir)
    candidates <- list.files(
      temp_dir,
      pattern = "\\.(shp|gpkg|geojson|json)$",
      full.names = TRUE,
      recursive = TRUE,
      ignore.case = TRUE
    )
  } else if (ext %in% c("gpkg", "geojson", "json")) {
    local_file <- file.path(temp_dir, upload$name)
    file.copy(upload$datapath, local_file, overwrite = TRUE)
    candidates <- local_file
  } else {
    stop("Upload a zipped shapefile, GeoPackage, GeoJSON, or JSON AOI.")
  }
  
  if (length(candidates) == 0) {
    stop("No readable spatial layer was found in the upload.")
  }
  
  aoi <- st_read(candidates[1], quiet = TRUE)
  if (is.na(st_crs(aoi))) {
    stop("The AOI has no coordinate reference system. Please define its CRS before uploading.")
  }
  
  aoi <- st_make_valid(aoi)
  geom_types <- unique(as.character(st_geometry_type(aoi)))
  
  if (!all(geom_types %in% c("POLYGON", "MULTIPOLYGON"))) {
    aoi <- st_collection_extract(aoi, "POLYGON", warn = FALSE)
  }
  
  aoi |>
    st_union() |>
    st_as_sf() |>
    st_set_crs(st_crs(aoi))
}

read_drawn_aoi <- function(feature) {
  # Leaflet sends drawn boundaries as GeoJSON. Ensure a CRS and valid polygon
  # geometry, then union features to produce one analysis boundary.
  if (is.null(feature)) {
    stop("Draw a boundary on the map or upload a boundary file first.")
  }
  
  temp_file <- tempfile(fileext = ".geojson")
  writeLines(jsonlite::toJSON(feature, auto_unbox = TRUE, null = "null"), temp_file)
  
  aoi <- st_read(temp_file, quiet = TRUE)
  if (is.na(st_crs(aoi))) {
    st_crs(aoi) <- 4326
  }
  
  aoi <- st_make_valid(aoi)
  geom_types <- unique(as.character(st_geometry_type(aoi)))
  
  if (!all(geom_types %in% c("POLYGON", "MULTIPOLYGON"))) {
    aoi <- st_collection_extract(aoi, "POLYGON", warn = FALSE)
  }
  
  if (nrow(aoi) == 0 || all(st_is_empty(aoi))) {
    stop("The drawn feature does not contain a polygon boundary.")
  }
  
  aoi |>
    st_union() |>
    st_as_sf() |>
    st_set_crs(st_crs(aoi))
}


# --- 2. UI ---
# Define the fixed dashboard layout. Server-rendered controls/status messages
# fill the dynamic UI slots, and tab IDs drive the conditional sidebar controls.
ui <- fluidPage(
  # CSS handles presentation only; it does not alter spatial selection or
  # inventory calculations.
  tags$head(
    tags$style(HTML("
      .container-fluid { padding-top: 5px !important; }
      .well { padding: 15px !important; margin-bottom: 10px !important; }
      .sidebar-panel { min-height: 90vh; display: flex; flex-direction: column; }
      .clear-boundary-control { margin-top: auto; padding-top: 16px; }
      .aoi-upload-group .shiny-input-container { margin-bottom: 0 !important; }
      .aoi-upload-group .help-block { margin: 4px 0 0 !important; }
      #upload_progress { display: none !important; }
      #upload_progress.active[style*=\"visibility: visible\"] { display: block !important; }
      .aoi-option { border: 1px solid #cbd5e0; border-radius: 4px; margin: 5px 0; padding: 8px 10px; background: #fff; }
      .aoi-option > summary { cursor: pointer; color: #2c3e50; font-weight: 700; }
      .aoi-option[open] > summary { margin-bottom: 8px; }
      .aoi-option .shiny-input-container { margin-bottom: 5px; }
      .tab-content { height: 90vh; overflow-y: auto; } /* Ensure proper scrolling */
      .tab-pane { padding-bottom: 60px !important; } /* Global bottom padding for all tabs */
      .no-plots-tab-error {
        color: rgba(153, 0, 0, 0.9);
        background-color: rgba(220, 53, 69, 0.12);
        border: 1px solid rgba(220, 53, 69, 0.3);
        border-left: 4px solid rgba(220, 53, 69, 0.65);
        border-radius: 4px;
        padding: 10px 12px;
        margin: 4px 0 12px;
      }
      body { overflow-x: hidden; }
      .total-box { background-color: #f8f9fa; padding: 15px; border-radius: 5px; border-left: 5px solid #2c3e50; margin-top: 10px; }
      .upload-status { background-color: #ebf8ff; border-left: 5px solid #3182ce; padding: 10px 12px; margin: 10px 0; font-size: 0.95em; }
      .upload-status strong { display: block; color: #2b6cb0; margin-bottom: 2px; }
      .about-panel { max-width: 920px; padding: 12px 4px 80px 4px; color: #243447; line-height: 1.55; } /* Increased bottom padding to 80px */
      .about-panel h3 { color: #2c3e50; font-weight: 700; margin-top: 4px; }
      .about-panel h4 { color: #2c3e50; font-weight: 700; margin-top: 22px; }
      .about-panel ul { padding-left: 20px; }
      .about-panel li { margin-bottom: 7px; }
      .about-callout { background-color: #f8f9fa; border-left: 5px solid #2c3e50; padding: 14px 16px; margin: 16px 0; border-radius: 5px; }
      
      /* --- BUTTON STYLES (Blue & Slate) --- */
      .btn-custom-primary {
        background-color: #2c3e50 !important;
        color: white !important;
        border: none !important;
        border-radius: 4px !important;
        font-weight: 600 !important;
        transition: all 0.2s ease-in-out !important;
        box-shadow: 0 2px 4px rgba(49, 130, 206, 0.3) !important;
      }
      .btn-custom-primary:hover {
        background-color: #1a252f !important;
        transform: translateY(-1px) !important;
        box-shadow: 0 4px 6px rgba(49, 130, 206, 0.4) !important;
      }
      .btn-custom-secondary {
        background-color: #718096 !important;
        color: white !important;
        border: none !important;
        border-radius: 4px !important;
        font-weight: 600 !important;
        transition: all 0.2s ease-in-out !important;
        box-shadow: 0 2px 4px rgba(113, 128, 150, 0.3) !important;
      }
      .btn-custom-secondary:hover {
        background-color: #4a5568 !important;
        transform: translateY(-1px) !important;
        box-shadow: 0 4px 6px rgba(113, 128, 150, 0.4) !important;
      }
    "))
  ),
  
  # The left column contains dataset and boundary controls. The right column
  # contains the map, trend chart, stand table, and explanatory About page.
  fluidRow(
    column(width = 3,
           h4("JDSF Forest Inventory Dashboard", style = "font-weight: bold; color: #2c3e50; margin-top: 5px;"),
           wellPanel(
             class = "sidebar-panel",
             conditionalPanel(
               condition = "input.main_tabs == 'spatial_tab'",
               helpText("Select an inventory dataset and area of interest. By default, all JDSF plots are included.")
             ),
             
             selectInput("dataset_select", "Inventory Dataset:", choices = c("CFI", "FRI")),
             
             
             # Boundary controls are shown on the map tab because the selected
             # AOI determines which spatial plots feed both analytical views.
             conditionalPanel(
               condition = "input.main_tabs == 'spatial_tab'",
               h5("Area of Interest:", style = "font-weight: bold;"),
               helpText("Boundary can be uploaded, drawn on the map, or selected from CAL FIRE Timber Harvest Plans."),
               
               tags$details(
                 class = "aoi-option",
                 name = "aoi_options",
                 tags$summary("Upload a Boundary"),
                 div(
                   class = "aoi-upload-group",
                   fileInput("upload", "Boundary file", accept = c(".zip", ".gpkg", ".geojson", ".json")),
                   helpText("Accepts zipped shapefiles, geopackages, and geojsons")
                 )
               ),
               tags$details(
                 class = "aoi-option",
                 name = "aoi_options",
                 tags$summary("Draw a Boundary"),
                 helpText("Use the polygon tool on the map. Finishing the polygon filters plots automatically.")
               ),
               tags$details(
                 class = "aoi-option",
                 name = "aoi_options",
                 tags$summary("Select a Timber Harvest Plan"),
                 selectInput(
                   "thp_type",
                   "Plan type",
                   choices = c("Select a THP type" = "", names(calfire_thp_services)),
                   selected = ""
                 ),
                 selectizeInput(
                   "thp_select",
                   "Project name or HD number",
                   choices = NULL,
                   options = list(placeholder = "Select a THP to filter plots")
                 ),
                 uiOutput("thp_status"),
                 uiOutput("thp_approved_status")
               )
             ),
             uiOutput("aoi_upload_status"),
             
             # Stand-table controls choose the measurement year, species group,
             # measured attribute, and tree-size cutoff for this summary.
             conditionalPanel(
               condition = "input.main_tabs == 'stand_tab'",
               hr(style = "margin-top: 10px; margin-bottom: 10px;"),
               selectInput("year_select", "Stand Table Year", choices = NULL),
               
               # Dynamic Species Selector Element
               uiOutput("species_filter_ui"),
               
               selectInput("stand_var", "Stand Table Attribute", 
                           choices = c("Trees Per Acre" = "TPA", 
                                       "Basal Area" = "BA_ACRE", 
                                       "Board Feet" = "BdFt_ACRE")),
               numericInput("min_dbh", "Minimum DBH (inches):", value = 0, min = 0, step = 1)
             ),
             
             # Trend DBH control is separate because trends use a shared size
             # threshold and do not use the stand table's species filter.
             conditionalPanel(
               condition = "input.main_tabs == 'trend_tab'",
               hr(style = "margin-top: 10px; margin-bottom: 10px;"),
               uiOutput("trend_species_ui"),
               uiOutput("trend_dbh_ui")
             ),
             
             div(
               class = "clear-boundary-control",
               actionButton("clear_btn", "Clear Boundary Geometry", class = "btn-custom-secondary", width = "100%")
             )
           )
    ),
    
    column(width = 9,
           tabsetPanel(id = "main_tabs", 
                       # Each tab binds a server output to a view; export buttons
                       # use the same reactive calculations shown in the view.
                       tabPanel("Spatial View", value = "spatial_tab",
                                leafletOutput("map", height = "86vh")
                       ),
                       tabPanel("Stand Table", value = "stand_tab", 
                                uiOutput("stand_no_plots_error"),
                                fluidRow(
                                  column(width = 12,
                                         div(style = "margin-bottom: 10px; text-align: right;",
                                             downloadButton("download_stand_table_csv", "Export Stand Table CSV")
                                         )
                                  ),
                                  column(width = 12, plotlyOutput("stand_table_plot", height = "65vh")),
                                  column(width = 12, div(style = "padding-bottom: 60px;", uiOutput("aoi_totals_table")))
                                )
                       ),
                       tabPanel("Temporal Trends", value = "trend_tab",
                                uiOutput("trend_no_plots_error"),
                                div(style = "margin-bottom: 10px; text-align: right;",
                                    downloadButton("download_trend_csv", "Export Temporal Trends CSV")
                                ),
                                plotlyOutput("trend_plot", height = "110vh")
                                
                       ),
                       tabPanel("About", value = "about_tab",
                                div(class = "about-panel",
                                    h3("About the JDSF Inventory Dashboard"),
                                    
                                    div(class = "about-callout",
                                        strong("What it does"),
                                        p("This application helps explore forest inventory information for Jackson Demonstration State Forest (JDSF). It summarizes inventory plot and tree records so users can view mapped plots, inspect changes over time, and generate stand table estimates for the full forest or for a user-defined area of interest. The dashboard provides estimates for forest attributes such as trees per acre, basal area, and board feet. Results can be reviewed spatially, compared through time, filtered by species and diameter, and exported for further analysis."),
                                    ),
                                    h4("Inventory Data Sources"),
                                    p("The app supports two JDSF inventory datasets provided by CAL FIRE, with additional filtering and data processing applied for dashboard visualization and analysis:"),
                                    tags$ul(
                                      tags$li(
                                        strong("CFI - Continuous Forest Inventory: "),
                                        "Permanent plots remeasured periodically from 1959 through 2020. Plot designs evolved over time: prior to 1989, plots were square nested fixed-radius designs with 1/20th-acre subplots (3\" min DBH) inside 1/2-acre main plots (11\" min DBH). Post-1989, plots transitioned to circular nested designs with 1/20th-acre subplots (7\" min DBH) inside 1/5th-acre main plots (11\" min DBH)."
                                      ),
                                      br(),
                                      tags$li(
                                        strong("FRI - Forest Resource Inventory: "),
                                        "Two independent forest-wide inventories completed in 2005 and 2017. Data were collected using variable-radius plot sampling with 20 and 40 Basal Area Factor (BAF) prisms and a 5-inch minimum DBH."
                                      )
                                    ),
                                    
                                    h4("Forest-wide and User Boundary Estimates"),
                                    p("By default, summaries represent Jackson Demonstration State Forest as a whole. Uploading a boundary file or finishing a polygon drawn on the map automatically filters the analysis to inventory plots intersecting that boundary."),
                                    p("When a boundary is applied, the app recalculates estimates for the selected area of interest and reports attributes using the boundary acreage. This allows the same inventory data to support both forest-wide summaries and more focused estimates for user-specified project areas, planning units, or other custom boundaries."),
                                    
                                    h4("Optional Timber Harvest Plan Boundaries"),
                                    p("Users may also use an intersecting CAL FIRE Timber Harvest Plan (THP) as an optional area of interest. Choose a THP type, then select a project name or HD number to automatically filter plots to the matching plan boundary. Available THP boundaries appear on the map after a type is selected."),
                                    p("The app queries these public CAL FIRE feature services:"),
                                    tags$ul(
                                      tags$li(tags$a(
                                        href = "https://services1.arcgis.com/jUJYIo9tSA7EHvfZ/arcgis/rest/services/CAL_FIRE_Proposed_Harvest_Services_view/FeatureServer/0",
                                        target = "_blank", rel = "noopener",
                                        "Proposed THPs"
                                      )),
                                      tags$li(tags$a(
                                        href = "https://services1.arcgis.com/jUJYIo9tSA7EHvfZ/arcgis/rest/services/CAL_FIRE_Timber_Harvest_Plans_Service_view_Public/FeatureServer/0",
                                        target = "_blank", rel = "noopener",
                                        "Recent Harvest Plans"
                                      )),
                                      tags$li(tags$a(
                                        href = "https://services1.arcgis.com/jUJYIo9tSA7EHvfZ/arcgis/rest/services/CAL_FIRE_Timber_Harvest_Plans_Service_view_Public/FeatureServer/2",
                                        target = "_blank", rel = "noopener",
                                        "Historical THPs"
                                      ))
                                    ),
                                    
                                    h4("Main Views"),
                                    tags$ul(
                                      tags$li(strong("Spatial View: "), "map inventory plots and define or upload a boundary for filtering."),
                                      tags$li(strong("Temporal Trends: "), "compare inventory attributes over time for the selected inventory source and boundary."),
                                      tags$li(strong("Stand Table: "), "summarize attributes by diameter class, species, year, and selected boundary.")
                                    ),
                                    
                                    hr(style = "margin-top: 25px; margin-bottom: 20px; border-top: 1px solid #e2e8f0;"),
                                    
                                    # --- Authors & Funding Section ---
                                    fluidRow(
                                      column(width = 5,
                                             h4("Authors"),
                                             p(strong("Cody Dangerfield")),
                                             p("Email: ", tags$a(href = "mailto:codydangerfield@gmail.com", "codydangerfield@gmail.com")),
                                             p(strong("JP O'Brien")),
                                             p("Email: ", tags$a(href = "mailto:jpobrien49@gmail.com", "jpobrien49@gmail.com"))
                                      ),
                                      column(width = 7,
                                             h4("Funding & Support"),
                                             div(style = "display: flex; align-items: center; gap: 15px; background-color: #f8f9fa; border-left: 4px solid #2c3e50; padding: 12px 15px; border-radius: 4px;",
                                                 img(src = "MTS_Logo.webp", height = "75px", alt = "Mendocino Trail Stewards Logo", style = "object-fit: contain;"),
                                                 p(style = "margin: 0; font-size: 0.95em; color: #333333;",
                                                   "Development of this application was funded by the ",
                                                   strong("Mendocino Trail Stewards (MTS)"), 
                                                   " to support open forest data accessibility and community engagement in Jackson Demonstration State Forest."
                                                 )
                                             )
                                      )
                                    )
                                )
                       )
           )
    )
  )
)

# --- 3. SERVER ---
server <- function(input, output, session) {
  
  # Per-session state: the selected dataset, current spatial cohort, AOI, map
  # extent, and fetched THPs. reactiveVal() lets dependent outputs refresh only
  # when the relevant choice or geometry changes.
  active_pts       <- reactiveVal(cfi_pts)
  active_trees     <- reactiveVal(cfi_trees)
  active_plot_ids <- reactiveVal(character(0))
  uploaded_aoi    <- reactiveVal(NULL) 
  selected_thp_aoi <- reactiveVal(NULL)
  drawn_aoi_feature <- reactiveVal(NULL)
  active_aoi_source <- reactiveVal(NULL)
  active_aoi_summary <- reactiveVal(NULL)
  pending_aoi_bounds <- reactiveVal(NULL)
  thp_features <- reactiveVal(NULL)
  thp_selection_options <- reactiveVal(NULL)
  map_base_groups <- c(
    "Esri World Imagery", "Canopy Height Model (CHM)", "USGS Topo", "OpenStreetMap",
    "JDSF Base Map (Official)"
  )
  selected_map_base <- reactiveVal(map_base_groups[[1]])
  map_overlay_enabled <- reactiveValues(
    roads = FALSE,
    watercourses = FALSE,
    watercourse_buffers = FALSE
  )

  observeEvent(input$map_lazy_overlay, {
    overlay_event <- input$map_lazy_overlay
    if (is.null(overlay_event$name) || length(overlay_event$name) != 1) return()

    group <- as.character(overlay_event$name)
    overlay_key <- switch(group,
      "JDSF Roads" = "roads",
      "Watercourses" = "watercourses",
      "Watercourse Buffers" = "watercourse_buffers",
      NULL
    )
    if (is.null(overlay_key)) return()

    if (isTRUE(overlay_event$visible)) {
      tryCatch({
        leafletProxy("map", session = session) |>
          add_jdsf_map_overlay(group = group)
        map_overlay_enabled[[overlay_key]] <- TRUE
      }, error = function(err) {
        map_overlay_enabled[[overlay_key]] <- FALSE
        leafletProxy("map", session = session) %>%
          hideGroup(group) %>%
          clearGroup(group)
        showNotification(
          paste("Could not load", group, ":", conditionMessage(err)),
          type = "error", duration = 8
        )
      })
    } else {
      map_overlay_enabled[[overlay_key]] <- FALSE
      leafletProxy("map", session = session) %>% clearGroup(group)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$map_groups, {
    visible_bases <- intersect(map_base_groups, input$map_groups)
    if (length(visible_bases) == 1) {
      selected_map_base(visible_bases[[1]])
    }
  }, ignoreInit = TRUE)
  
  # Use JDSF acreage by default; when an AOI is active, recompute its area in
  # an equal-area CRS so expanded totals use the same physical units.
  active_acreage <- reactive({
    if (!is.null(uploaded_aoi())) {
      projected_aoi <- st_transform(uploaded_aoi(), 3310)
      total_area_m2 <- sum(st_area(projected_aoi))
      as.numeric(units::set_units(total_area_m2, acre))
    } else {
      jdsf_acres
    }
  })
  
  # Provide a stable label for exports: use the selected boundary's name when
  # an AOI is active, otherwise identify the default forest-wide analysis.
  active_aoi_name <- reactive({
    summary <- active_aoi_summary()
    if (is.null(summary)) "JDSF" else summary$name
  })
  
  # Match the AOI title text used by the stand table and its exports.
  active_aoi_display_name <- reactive({
    aoi_title <- active_aoi_name()
    if (identical(active_aoi_source(), "upload")) {
      aoi_title <- tools::file_path_sans_ext(basename(aoi_title))
    } else if (identical(active_aoi_source(), "thp")) {
      selection_options <- thp_selection_options()
      if (!is.null(selection_options) && !is.null(input$thp_select)) {
        selected_index <- match(input$thp_select, selection_options$id)
        if (!is.na(selected_index)) {
          selected_value <- as.character(selection_options$value[[selected_index]])
          if (!is.na(selected_value) && nzchar(selected_value)) {
            aoi_title <- selected_value
          }
        }
      }
      if (identical(aoi_title, active_aoi_name())) {
        aoi_title <- sub("^THP (Project: |HD number: )", "", aoi_title)
        aoi_title <- sub(" \\([0-9]+ features?\\)$", "", aoi_title)
      }
    }
    aoi_title
  })
  
  no_plots_error_message <- "Timber Harvest Plan filter failed: The selected boundary does not intersect any inventory plots."
  no_plots_selected <- reactive({
    !is.null(active_aoi_summary()) && length(active_plot_ids()) == 0L
  })
  no_plots_tab_error <- function() {
    if (!no_plots_selected()) return(NULL)
    div(
      class = "no-plots-tab-error",
      role = "alert",
      strong("Error: "), no_plots_error_message
    )
  }
  
  apply_area_of_interest <- function(aoi, aoi_name, source, success_message) {
    # Every AOI choice starts from the full active inventory points so a new
    # boundary replaces the previous filter instead of narrowing it further.
    pts_sf <- st_as_sf(active_pts())
    aoi_check <- if (st_crs(aoi) != st_crs(pts_sf)) {
      st_transform(aoi, st_crs(pts_sf))
    } else {
      aoi
    }
    plots_in_subset <- pts_sf[aoi_check, ]
    if (nrow(plots_in_subset) == 0 && !identical(source, "thp")) {
      stop("The selected boundary does not intersect any inventory plots.")
    }
    
    selected_plot_ids <- unique(as.character(plots_in_subset$plot_id))
    aoi_wgs84 <- st_transform(aoi, 4326)
    uploaded_aoi(aoi)
    selected_thp_aoi(if (identical(source, "thp")) aoi else NULL)
    active_plot_ids(selected_plot_ids)
    active_aoi_source(source)
    if (!identical(source, "thp")) {
      updateSelectizeInput(session, "thp_select", selected = character(0), server = FALSE)
    }
    active_aoi_summary(list(
      name = aoi_name,
      acres = active_acreage(),
      plots = length(selected_plot_ids)
    ))
    pending_aoi_bounds(st_bbox(aoi_wgs84))
    if (identical(source, "thp") && length(selected_plot_ids) == 0L) {
      # Keep the selected THP geometry active so the map can show where there
      # are no plots, while preserving the established THP filter error.
      showNotification(no_plots_error_message, type = "error", duration = 8)
    } else {
      showNotification(success_message, type = "message")
    }
  }
  
  # Switch the active point/tree layers together so map selection, summaries,
  # and year choices always refer to the same inventory. FRI/CFI tree tables
  # have different year field capitalization, so detect the field name.
  observeEvent(input$dataset_select, {
    if(input$dataset_select == "CFI") {
      active_pts(cfi_pts)
      active_trees(cfi_trees)
    } else {
      active_pts(fri_pts)
      active_trees(fri_trees)
    }
    
    year_col <- if("Year" %in% names(active_trees())) "Year" else "year"
    # Populate the stand-year control from years available in the selected
    # tree inventory, with the newest measurement first.
    years <- sort(unique(active_trees()[[year_col]]), decreasing = TRUE)
    
    updateSelectInput(session, "year_select", choices = years)
  })
  
  # Keep the analysis cohort synchronized with the current point layer and AOI.
  # sf's spatial row filter selects plots intersecting the polygon; with no AOI,
  # every plot in the active spatial layer is eligible.
  observe({
    req(active_pts())
    pts_sf <- st_as_sf(active_pts())
    
    if (!is.null(uploaded_aoi())) {
      aoi <- uploaded_aoi()
      if (st_crs(aoi) != st_crs(pts_sf)) aoi <- st_transform(aoi, st_crs(pts_sf))
      plots_in_subset <- pts_sf[aoi, ]
      selected_ids <- unique(as.character(plots_in_subset$plot_id))
      active_plot_ids(selected_ids)
      
      summary <- isolate(active_aoi_summary())
      if (!is.null(summary)) {
        summary$plots <- length(selected_ids)
        active_aoi_summary(summary)
      }
    } else {
      active_plot_ids(unique(as.character(pts_sf$plot_id)))
    }
  })
  
  output$aoi_upload_status <- renderUI({
    # Show the active boundary and its current plot count so users can confirm
    # which area/cohort the downstream summaries will use.
    summary <- active_aoi_summary()
    if (is.null(summary)) return(NULL)
    
    div(class = "upload-status",
        strong("Active AOI filter"),
        span(paste0(
          summary$name, " - ",
          format(round(summary$acres, 1), big.mark = ","), " acres - ",
          format(summary$plots, big.mark = ","), " plots selected"
        ))
    )
  })
  
  output$thp_status <- renderUI({
    # Report the number of THP features available for immediate selection.
    thps <- thp_features()
    if (is.null(thps)) return(NULL)
    
    div(class = "upload-status",
        strong("CAL FIRE Timber Harvest Plans"),
        span(paste0(input$thp_type, ": ", nrow(thps), " matching feature(s) intersect JDSF. Selecting a project name or HD number filters plots automatically.")))
  })
  
  output$thp_approved_status <- renderUI({
    # Display the approval date for the selected project or HD number; one
    # selection can correspond to multiple plan polygons and dates.
    thps <- thp_features()
    selection_options <- thp_selection_options()
    req(thps, selection_options, input$thp_select)
    
    selected_option <- selection_options[selection_options$id == input$thp_select, , drop = FALSE]
    if (nrow(selected_option) != 1) return(NULL)
    
    selected_values <- thps[[selected_option$field[[1]]]]
    selected_thps <- thps[!is.na(selected_values) & selected_values == selected_option$value[[1]], ]
    approved_dates <- sort(unique(selected_thps$APPROVED_DATE[!is.na(selected_thps$APPROVED_DATE)]))
    date_text <- if (length(approved_dates) == 0) {
      "Not available for this plan type or selected THP."
    } else {
      paste(approved_dates, collapse = ", ")
    }
    
    div(class = "upload-status",
        strong("Approved date"),
        span(date_text))
  })
  
  # Enforce the dataset-specific minimum DBH in the control itself and render
  # the input only when the trend tab is active.
  output$trend_dbh_ui <- renderUI({
    req(input$dataset_select)
    # Respect each inventory's minimum DBH convention so trends do not imply
    # coverage below the supported measurement threshold.
    common_min <- if(input$dataset_select == "CFI") 7 else 5
    
    numericInput("trend_min_dbh", 
                 label = paste0("Trend Min DBH (Enforced \u2265 ", common_min, " in.):"), 
                 value = common_min, 
                 min = common_min, 
                 step = 1)
  })
  
  # Keep trend species choices tied to species recorded in the active inventory.
  output$trend_species_ui <- renderUI({
    req(active_trees())
    df <- active_trees()
    if (!"COMMON_NAME" %in% names(df)) return(NULL)
    
    all_raw <- unique(as.character(df$COMMON_NAME))
    all_raw <- all_raw[!is.na(all_raw) & nzchar(trimws(all_raw))]
    has_conifers <- any(all_raw %in% conifer_common_names)
    has_hardwoods <- any(all_raw %in% hardwood_common_names)
    has_redwood <- any(all_raw %in% coast_redwood_names)
    has_douglas_fir <- any(all_raw %in% douglas_fir_names)
    
    choices <- c("All Species" = "ALL")
    if (has_conifers) choices <- c(choices, "All Conifers" = "CONIFERS")
    if (has_hardwoods) choices <- c(choices, "All Hardwoods" = "HARDWOODS")
    if (has_redwood && has_douglas_fir) {
      choices <- c(choices, "Coast Redwood + Douglas-fir" = "RW_DF")
    }
    if (has_redwood) choices <- c(choices, "Coast Redwood" = "Coast Redwood")
    if (has_douglas_fir) choices <- c(choices, "Douglas-fir" = "Douglas-fir")
    rem_species <- sort(setdiff(all_raw, c("Coast Redwood", "Douglas-fir")))
    choices <- c(choices, stats::setNames(rem_species, rem_species))
    
    current_selection <- if (!is.null(input$trend_species_select) &&
                             input$trend_species_select %in% unname(choices)) {
      input$trend_species_select
    } else {
      "ALL"
    }
    
    selectInput(
      "trend_species_select",
      "Trend Species",
      choices = choices,
      selected = current_selection
    )
  })
  
  trend_species_display_name <- function(selection) {
    switch(
      selection,
      ALL = "All Species",
      CONIFERS = "All Conifers",
      HARDWOODS = "All Hardwoods",
      RW_DF = "Coast Redwood + Douglas-fir",
      selection
    )
  }
  
  # Rebuild species choices for the selected inventory and year. Group choices
  # appear only when that inventory-year contains species in the group.
  output$species_filter_ui <- renderUI({
    req(active_trees(), input$stand_var)
    df <- active_trees()
    
    year_col <- if ("Year" %in% names(df)) {
      "Year"
    } else if ("year" %in% names(df)) {
      "year"
    } else {
      NULL
    }
    if (!is.null(year_col) && !is.null(input$year_select)) {
      df <- df[as.character(df[[year_col]]) == as.character(input$year_select), ]
    }
    
    all_raw <- unique(df$COMMON_NAME)
    all_raw <- all_raw[!is.na(all_raw) & all_raw != ""]
    
    has_conifers <- any(all_raw %in% conifer_common_names)
    has_hardwoods <- any(all_raw %in% hardwood_common_names)
    has_redwood <- any(all_raw %in% coast_redwood_names)
    has_douglas_fir <- any(all_raw %in% douglas_fir_names)
    
    species_choices <- c("All Species" = "ALL")
    if (has_conifers) species_choices <- c(species_choices, "All Conifers" = "CONIFERS")
    if (has_hardwoods) species_choices <- c(species_choices, "All Hardwoods" = "HARDWOODS")
    if (has_redwood && has_douglas_fir) {
      species_choices <- c(species_choices, "Coast Redwood + Douglas-fir" = "RW_DF")
    }
    if (has_redwood) species_choices <- c(species_choices, "Coast Redwood" = "Coast Redwood")
    if (has_douglas_fir) species_choices <- c(species_choices, "Douglas-fir" = "Douglas-fir")
    
    # Keep each observed common name selectable as well as the aggregate groups.
    rem_species <- sort(setdiff(all_raw, c("Coast Redwood", "Douglas-fir")))
    species_choices <- c(species_choices, rem_species)
    
    default_selection <- if (input$stand_var == "BdFt_ACRE" && has_redwood && has_douglas_fir) {
      "RW_DF"
    } else {
      "ALL"
    }
    current_selection <- if (!is.null(input$species_select) && input$species_select %in% unname(species_choices)) {
      input$species_select
    } else {
      default_selection
    }
    selectInput("species_select", "Species Selection", choices = species_choices, selected = current_selection)
  })
  
  observeEvent(input$upload, {
    if (is.null(input$upload)) return()
    tryCatch({
      aoi <- read_aoi_file(input$upload)
      apply_area_of_interest(
        aoi,
        input$upload$name,
        source = "upload",
        success_message = "Uploaded boundary applied; plots filtered."
      )
    }, error = function(e) {
      showNotification(paste("Boundary upload failed:", e$message), type = "error", duration = 8)
    })
  }, ignoreInit = TRUE)
  
  load_jdsf_thps <- function(thp_type, show_success = TRUE) {
    # Shared THP loader for the type selector. Keep the returned features and
    # create search options only for project names and HD numbers with plan
    # features that intersect a CFI/FRI plot and have a centroid inside JDSF.
    tryCatch({
      withProgress(message = "Retrieving CAL FIRE Timber Harvest Plans", value = 0, {
        incProgress(0.2, detail = "Querying plans that intersect JDSF...")
        thps <- fetch_jdsf_thps(thp_type)
        incProgress(0.6, detail = "Filtering available plans...")
        eligible_values <- thp_values_intersecting_plots_with_centroid_in_jdsf(thps)
        incProgress(0.2, detail = "Preparing plan search...")
      })
      
      project_values <- eligible_values$PROJECT_NAME
      hd_values <- eligible_values$HD_NUM
      available_rows <- thps$PROJECT_NAME %in% project_values |
        thps$HD_NUM %in% hd_values
      available_thps <- thps[available_rows, , drop = FALSE]
      thp_features(available_thps)
      date_suffix <- function(field, values) {
        # Include approval dates in labels to help distinguish a project/HD
        # value that matches multiple plan polygons or records.
        vapply(values, function(value) {
          matching_dates <- sort(unique(thps$APPROVED_DATE[
            !is.na(thps[[field]]) & thps[[field]] == value & !is.na(thps$APPROVED_DATE)
          ]))
          if (length(matching_dates) == 0) {
            " (Approved: not available)"
          } else {
            paste0(" (Approved: ", paste(matching_dates, collapse = ", "), ")")
          }
        }, character(1))
      }
      selection_options <- rbind(
        data.frame(
          id = paste0("project_", seq_along(project_values)),
          field = rep("PROJECT_NAME", length(project_values)),
          value = project_values,
          label = paste0("Project: ", project_values, date_suffix("PROJECT_NAME", project_values)),
          stringsAsFactors = FALSE
        ),
        data.frame(
          id = paste0("hd_", seq_along(hd_values)),
          field = rep("HD_NUM", length(hd_values)),
          value = hd_values,
          label = paste0("HD number: ", hd_values, date_suffix("HD_NUM", hd_values)),
          stringsAsFactors = FALSE
        )
      )
      thp_selection_options(selection_options)
      
      updateSelectizeInput(
        session,
        "thp_select",
        choices = stats::setNames(selection_options$id, selection_options$label),
        selected = character(0),
        server = FALSE
      )
      if (show_success) {
        showNotification("Timber Harvest Plans intersecting JDSF are ready to search.", type = "message")
      }
    }, error = function(e) {
      thp_features(NULL)
      thp_selection_options(NULL)
      updateSelectizeInput(session, "thp_select", choices = character(0), server = FALSE)
      showNotification(paste("Unable to load CAL FIRE Timber Harvest Plans:", e$message), type = "error", duration = 10)
    })
  }
  
  clear_boundary_geometry <- function(reset_thp_type = FALSE) {
    uploaded_aoi(NULL)
    selected_thp_aoi(NULL)
    drawn_aoi_feature(NULL)
    active_aoi_source(NULL)
    active_aoi_summary(NULL)
    pending_aoi_bounds(NULL)
    thp_features(NULL)
    thp_selection_options(NULL)
    if (reset_thp_type) {
      updateSelectInput(session, "thp_type", selected = "")
    }
    updateSelectizeInput(
      session,
      "thp_select",
      choices = character(0),
      selected = character(0),
      server = FALSE
    )
    leafletProxy("map") %>%
      clearGroup("Drawn AOI") %>%
      clearGroup("User AOI")
  }
  
  observeEvent(input$thp_type, {
    # A new THP type invalidates the current boundary and plan options. Clear
    # them first, then load plans for the newly selected type if one was chosen.
    clear_boundary_geometry()
    if (is.null(input$thp_type) || input$thp_type == "") {
      return()
    }
    load_jdsf_thps(input$thp_type, show_success = FALSE)
  }, ignoreInit = TRUE)
  
  observeEvent(input$thp_select, {
    selection_id <- input$thp_select
    if (is.null(selection_id) || length(selection_id) != 1L ||
        is.na(selection_id) || !nzchar(selection_id)) return()
    
    # Selecting a project name or HD number immediately applies the union of
    # every matching THP polygon as the active area of interest.
    tryCatch({
      thps <- thp_features()
      selection_options <- thp_selection_options()
      if (is.null(thps) || is.null(selection_options)) {
        stop("Load the JDSF Timber Harvest Plans and select a plan first.")
      }
      
      selected_option <- selection_options[selection_options$id == selection_id, , drop = FALSE]
      if (nrow(selected_option) != 1) {
        stop("The selected Timber Harvest Plan is no longer available. Reload the plans and try again.")
      }
      
      selected_values <- thps[[selected_option$field[[1]]]]
      selected_thp <- thps[!is.na(selected_values) & selected_values == selected_option$value[[1]], ]
      if (nrow(selected_thp) == 0) {
        stop("No Timber Harvest Plan features matched the selected value. Reload the plans and try again.")
      }
      aoi <- selected_thp |>
        st_make_valid() |>
        st_union() |>
        st_make_valid() |>
        st_as_sf() |>
        st_set_crs(st_crs(selected_thp))
      selection_label <- if (identical(selected_option$field[[1]], "PROJECT_NAME")) {
        paste0("Project: ", selected_option$value[[1]])
      } else {
        paste0("HD number: ", selected_option$value[[1]])
      }
      aoi_name <- paste0("THP ", selection_label, " (", nrow(selected_thp), " feature", if (nrow(selected_thp) == 1) "" else "s", ")")
      # A new THP replaces the previous AOI completely, including a drawn
      # boundary, so switching plans cannot leave an old geometry active.
      uploaded_aoi(NULL)
      selected_thp_aoi(NULL)
      drawn_aoi_feature(NULL)
      active_aoi_source(NULL)
      active_aoi_summary(NULL)
      pending_aoi_bounds(NULL)
      active_plot_ids(unique(as.character(active_pts()$plot_id)))
      # The map rerenders from the new AOI state below. Clearing the User AOI
      # group through a proxy here can race with that render and erase the
      # selected THP after it has been added to the group.
      apply_area_of_interest(
        aoi,
        aoi_name,
        source = "thp",
        success_message = "Timber Harvest Plan selected; plots filtered."
      )
    }, error = function(e) {
      showNotification(paste("Timber Harvest Plan filter failed:", e$message), type = "error", duration = 8)
    })
  }, ignoreInit = TRUE)
  
  observeEvent(input$map_draw_new_feature, {
    feature <- input$map_draw_new_feature
    drawn_aoi_feature(feature)
    tryCatch({
      aoi <- read_drawn_aoi(feature)
      apply_area_of_interest(
        aoi,
        "Drawn boundary",
        source = "draw",
        success_message = "Drawn boundary finished; plots filtered."
      )
    }, error = function(e) {
      showNotification(paste("Drawn boundary filter failed:", e$message), type = "error", duration = 8)
    })
  })
  
  observeEvent(input$map_draw_edited_features, {
    # Apply edits to the active AOI, regardless of whether it started as an
    # upload, a drawing, or a selected THP, so the plot cohort follows the shape.
    edited <- input$map_draw_edited_features
    if (is.null(edited$features) || length(edited$features) == 0) return()
    
    current_source <- active_aoi_source()
    current_summary <- active_aoi_summary()
    if (is.null(current_source) || is.null(current_summary)) return()
    
    drawn_aoi_feature(edited)
    tryCatch({
      aoi <- read_drawn_aoi(edited)
      apply_area_of_interest(
        aoi,
        current_summary$name,
        source = current_source,
        success_message = "Edited boundary applied; plots filtered."
      )
    }, error = function(e) {
      showNotification(paste("Boundary edit failed:", e$message), type = "error", duration = 8)
    })
  })
  
  output$stand_no_plots_error <- renderUI({
    no_plots_tab_error()
  })
  output$trend_no_plots_error <- renderUI({
    no_plots_tab_error()
  })
  
  observeEvent(input$map_draw_deleted_features, {
    # The editable group contains only the active analysis boundary. Deleting
    # it clears the filter regardless of whether it came from an upload, draw,
    # or THP selection, then restores the full plot cohort.
    deleted <- input$map_draw_deleted_features
    if (is.null(deleted$features) || length(deleted$features) == 0) return()
    
    deleted_source <- active_aoi_source()
    uploaded_aoi(NULL)
    selected_thp_aoi(NULL)
    drawn_aoi_feature(NULL)
    active_aoi_source(NULL)
    active_aoi_summary(NULL)
    pending_aoi_bounds(NULL)
    if (identical(deleted_source, "thp")) {
      updateSelectizeInput(session, "thp_select", selected = character(0), server = FALSE)
    }
  })
  
  # Clear the AOI and all THP search state, restoring the whole-forest cohort.
  # Also remove matching Leaflet overlays so the visible map matches the data.
  observeEvent(input$clear_btn, {
    clear_boundary_geometry(reset_thp_type = TRUE)
  })
  
  observeEvent(pending_aoi_bounds(), {
    # Wait until Shiny has flushed the UI before changing the Leaflet viewport;
    # then clear the pending extent so it does not repeatedly re-zoom the map.
    bbox <- pending_aoi_bounds()
    req(bbox)
    
    session$onFlushed(function() {
      leafletProxy("map") %>%
        fitBounds(
          bbox[[1]], bbox[[2]], bbox[[3]], bbox[[4]],
          options = list(maxZoom = 17)
        )
      pending_aoi_bounds(NULL)
    }, once = TRUE)
  })
  
  # Restrict tree measurements to the spatially selected plot IDs. Year-specific
  # CFI visit filtering is applied later so the same selected cohort can be
  # summarized differently for each inventory year.
  filtered_data <- reactive({
    req(length(active_plot_ids()) > 0)
    active_trees() %>% filter(plot_id %in% active_plot_ids())
  })
  
  # Render the active inventory, forest boundary, optional AOI, and THPs.
  # The JDSF boundary and inventory plot locations are already in WGS84, so
  # use them directly and fit the map to the selected plots or full forest.
  output$map <- renderLeaflet({
    r2_tile_url <- "https://pub-8e1803413bfe458abe908f6f8c6ae1ed.r2.dev/{z}/{x}/{y}.png"
    
    jdsf_display <- JDSF
    jdsf_bbox <- st_bbox(JDSF)
    
    pts_to_display <- active_pts() %>%
      filter(plot_id %in% active_plot_ids())
    aoi_to_display <- uploaded_aoi()
    if (!is.null(aoi_to_display)) {
      aoi_to_display <- st_transform(aoi_to_display, 4326)
    }
    selected_thp_to_display <- selected_thp_aoi()
    if (!is.null(selected_thp_to_display)) {
      selected_thp_to_display <- st_transform(selected_thp_to_display, 4326)
    }
    thp_to_display <- thp_features()
    if (!is.null(thp_to_display) && nrow(thp_to_display) > 0) {
      thp_to_display <- st_transform(thp_to_display, 4326)
    }
    roads_enabled <- isTRUE(isolate(map_overlay_enabled$roads))
    watercourses_enabled <- isTRUE(isolate(map_overlay_enabled$watercourses))
    watercourse_buffers_enabled <- isTRUE(isolate(map_overlay_enabled$watercourse_buffers))
    aoi_summary <- active_aoi_summary()
    aoi_popup_html <- if (is.null(aoi_summary)) {
      "<strong>Active AOI</strong>"
    } else {
      paste0(
        "<strong>Active AOI:</strong> ", htmltools::htmlEscape(aoi_summary$name),
        "<br><strong>Total acres:</strong> ",
        format(round(aoi_summary$acres, 1), big.mark = ","),
        "<br><strong>Plots selected:</strong> ",
        format(aoi_summary$plots, big.mark = ",")
      )
    }
    
    # Keep the selected-plot extent for its button, while the automatic view
    # frames the active polygon whenever an AOI is applied.
    if (nrow(pts_to_display) > 0) {
      pts_bbox <- st_bbox(pts_to_display)
    } else {
      pts_bbox <- jdsf_bbox
    }
    view_bbox <- if (!is.null(aoi_to_display)) {
      st_bbox(aoi_to_display)
    } else {
      pts_bbox
    }
    
    # Add selectable basemaps first; overlay groups are added afterward.
    m <- leaflet(options = leafletOptions(zoomControl = TRUE)) %>%
      addProviderTiles("Esri.WorldImagery", group = "Esri World Imagery") %>%
      addTiles(
        urlTemplate = r2_tile_url,
        options = tileOptions(minZoom = 12, maxZoom = 17, tms = TRUE),
        group = "Canopy Height Model (CHM)"
      ) %>%
      addTiles(
        urlTemplate = "https://basemap.nationalmap.gov/arcgis/rest/services/USGSTopo/MapServer/tile/{z}/{y}/{x}",
        attribution = "Tiles courtesy of USGS The National Map",
        group = "USGS Topo"
      ) %>%
      addProviderTiles("OpenStreetMap", group = "OpenStreetMap") %>%
      addTiles(
        urlTemplate = "recmap/{z}/{x}/{y}.png",
        group = "JDSF Base Map (Official)",
        options = tileOptions(minZoom = 8, maxZoom = 16)
      )
    
    # The hosted CHM tiles use these inferno RGB colors for heights clamped
    # from 0-200 ft. A custom vertical ramp puts the maximum at the top.
    chm_colors <- grDevices::hcl.colors(256, "inferno")
    chm_legend_html <- htmltools::HTML(paste0(
      '<div id="chm-inferno-legend-content" style="display:none;">',
      '<div style="font-weight:bold; margin-bottom:5px; white-space:nowrap;">Canopy Height (ft)</div>',
      '<div style="display:flex; align-items:stretch; gap:6px;">',
      '<div style="height:120px; width:18px; border:1px solid #999; background:linear-gradient(to top, ',
      paste(chm_colors, collapse = ", "),
      ');"></div>',
      '<div style="height:120px; display:flex; flex-direction:column; justify-content:space-between; line-height:1;">',
      '<span>&gt;200</span><span>150</span><span>100</span><span>50</span><span>0</span>',
      '</div></div></div>'
    ))
    m <- m %>% addControl(
      html = chm_legend_html,
      position = "topright",
      layerId = "chm-inferno-legend-control",
      className = "info legend"
    )
    
    
    # Separate panes control drawing order so AOIs and plans remain visible
    # above the forest outline regardless of the order layers are added.
    m <- m %>% 
      addMapPane("boundary_pane", zIndex = 450) %>% 
      addMapPane("roads_pane", zIndex = 452) %>%
      addMapPane("watercourse_buffer_pane", zIndex = 449) %>%
      addMapPane("watercourses_pane", zIndex = 452) %>%
      addMapPane("thp_pane", zIndex = 455) %>%
      addMapPane("aoi_pane", zIndex = 460) %>%
      addPolygons(
        data = jdsf_display, 
        fill = FALSE, color = "black", weight = 2,
        options = pathOptions(pane = "boundary_pane"),
        group = "JDSF Boundary"
      )

    # Register empty groups so the layer-control checkboxes are available
    # without sending the optional geometries to the browser at startup.
    m <- m %>%
      addCircleMarkers(
        lng = -180, lat = 0, radius = 0, opacity = 0, fillOpacity = 0,
        stroke = FALSE,
        options = pathOptions(pane = "roads_pane", interactive = FALSE),
        group = "JDSF Roads"
      ) %>%
      addCircleMarkers(
        lng = -180, lat = 0, radius = 0, opacity = 0, fillOpacity = 0,
        stroke = FALSE,
        options = pathOptions(pane = "watercourse_buffer_pane", interactive = FALSE),
        group = "Watercourse Buffers"
      ) %>%
      addCircleMarkers(
        lng = -180, lat = 0, radius = 0, opacity = 0, fillOpacity = 0,
        stroke = FALSE,
        options = pathOptions(pane = "watercourses_pane", interactive = FALSE),
        group = "Watercourses"
      )

    if (roads_enabled) m <- add_jdsf_map_overlay(m, "JDSF Roads")
    if (watercourse_buffers_enabled) m <- add_jdsf_map_overlay(m, "Watercourse Buffers")
    if (watercourses_enabled) m <- add_jdsf_map_overlay(m, "Watercourses")
    
    road_legend_colors <- unname(road_type_colors)
    road_legend_labels <- c(
      "Secondary Road",
      "Permanent",
      "Seasonal",
      "Temporary",
      "Historic Road"
    )
    road_legend_dashes <- c("", "", "6, 4", "3, 3", "1, 4")
    road_legend_colors <- c(road_legend_colors, "#888888")
    road_legend_labels <- c(road_legend_labels, "Other / not specified (solid)")
    road_legend_dashes <- c(road_legend_dashes, "")
    road_legend_rows_html <- vapply(seq_along(road_legend_labels), function(i) {
      color <- road_legend_colors[[i]]
      label <- htmltools::htmlEscape(road_legend_labels[[i]])
      if (identical(road_legend_labels[[i]], "Historic Road")) {
        marker <- paste0(
          '<span style="display:inline-block;width:3px;height:3px;border-radius:50%;',
          'background-color:', color, ';vertical-align:middle;margin-right:4px"></span>',
          '<span style="display:inline-block;width:3px;height:3px;border-radius:50%;',
          'background-color:', color, ';vertical-align:middle;margin-right:4px"></span>',
          '<span style="display:inline-block;width:3px;height:3px;border-radius:50%;',
          'background-color:', color, ';vertical-align:middle;margin-right:4px"></span>',
          '<span style="display:inline-block;width:3px;height:3px;border-radius:50%;',
          'background-color:', color, ';vertical-align:middle;margin-right:4px"></span>',
          '<span style="display:inline-block;width:3px;height:3px;border-radius:50%;',
          'background-color:', color, ';vertical-align:middle;margin-right:4px"></span>',
          '<span style="display:inline-block;width:3px;height:3px;border-radius:50%;',
          'background-color:', color, ';vertical-align:middle;margin-right:4px"></span>'
        )
      } else if (nzchar(road_legend_dashes[[i]])) {
        dash_parts <- as.numeric(strsplit(gsub(" ", "", road_legend_dashes[[i]]), ",", fixed = TRUE)[[1]])
        dash_background <- paste0(
          "repeating-linear-gradient(to right, ", color, " 0px, ", color, " ",
          dash_parts[[1]], "px, transparent ", dash_parts[[1]], "px, transparent ",
          sum(dash_parts), "px)"
        )
        marker <- paste0(
          '<span style="display:inline-block;width:38px;height:3px;background-image:',
          dash_background, ';vertical-align:middle;margin-right:7px"></span>'
        )
      } else {
        marker <- paste0(
          '<span style="display:inline-block;width:38px;border-top:3px solid ', color,
          ';vertical-align:middle;margin-right:7px"></span>'
        )
      }
      paste0('<div style="white-space:nowrap;line-height:20px">', marker, label, '</div>')
    }, character(1))
    road_legend_html <- htmltools::HTML(paste0(
      '<div style="font-weight:bold;margin-bottom:4px">Road type</div>',
      paste(road_legend_rows_html, collapse = "")
    ))
    
    m <- m %>% addControl(
      html = road_legend_html,
      position = "bottomleft",
      layerId = "jdsf-roads-legend-control",
      className = "info legend"
    )
    
    # Map points for the selected spatial cohort. FRI has a year field and gets
    # a categorical legend; CFI locations are stable points without one color
    # per remeasurement year, so they use a single symbol color.
    if (nrow(pts_to_display) > 0) {
      yr_col <- if ("year" %in% names(pts_to_display)) "year" else if ("Year" %in% names(pts_to_display)) "Year" else NULL
      
      if (!is.null(yr_col)) {
        popup_content <- ~paste("Plot ID:", plot_id, "<br>Year:", get(yr_col))
        
        # Convert the year column to a factor for categorical mapping
        year_factor <- as.factor(pts_to_display[[yr_col]])
        
        # Create a categorical color palette
        pal <- colorFactor(palette = c("#E41A1C", "#377EB8"), domain = year_factor)
        
        m <- m %>% 
          addCircleMarkers(
            data = pts_to_display,
            radius = 6, color = "black", 
            fillColor = ~pal(as.factor(get(yr_col))), # Apply categorical colors
            fillOpacity = 1, stroke = TRUE, weight = 2,
            group = "Inventory Plots", popup = popup_content
          ) %>%
          addLegend(
            position = "bottomright",
            pal = pal,
            values = year_factor, # Pass the factor to generate distinct categories in the legend
            title = "Inventory Year",
            opacity = 1,
            group = "Inventory Plots"
          )
      } else {
        # If no year exists: default to solid red
        popup_content <- ~paste("Plot ID:", plot_id)
        
        m <- m %>% addCircleMarkers(
          data = pts_to_display,
          radius = 6, color = "black", fillColor = "red",
          fillOpacity = 1, stroke = TRUE, weight = 2,
          group = "Inventory Plots", popup = popup_content
        )
      }
    }
    
    # 4. Add the available CAL FIRE Timber Harvest Plans once they have been
    # retrieved. Selecting a THP type makes these boundaries visible before
    # the user chooses an individual plan.
    if (!is.null(thp_to_display) && nrow(thp_to_display) > 0) {
      thp_display <- thp_to_display
      approved_display <- ifelse(
        is.na(thp_display$APPROVED_DATE),
        "Not available",
        thp_display$APPROVED_DATE
      )
      thp_popup <- paste0(
        "<strong>Project:</strong> ", thp_display$PROJECT_NAME,
        "<br><strong>HD number:</strong> ", thp_display$HD_NUM,
        "<br><strong>Approved:</strong> ", approved_display
      )
      m <- m %>% addPolygons(
        data = thp_display,
        fillColor = "white", fillOpacity = 0.12,
        color = "white", weight = 1, opacity = 0.8,
        popup = thp_popup,
        options = pathOptions(pane = "thp_pane"),
        group = "Timber Harvest Plans"
      )
    }
    
    # Draw the selected AOI above the available-plan layer. A nearly transparent
    # fill makes its acreage popup available across the polygon interior.
    if (!is.null(selected_thp_to_display)) {
      selected_thp_to_display$aoi_popup <- aoi_popup_html
      m <- m %>% addPolygons(
        data = selected_thp_to_display,
        fill = TRUE, fillColor = "yellow", fillOpacity = 0.001,
        color = "yellow", weight = 3, opacity = 1,
        popup = ~aoi_popup,
        options = pathOptions(pane = "aoi_pane"), group = "User AOI"
      )
    } else if (!is.null(aoi_to_display)) {
      # Other active AOIs use the User AOI overlay group.
      aoi_to_display$aoi_popup <- aoi_popup_html
      m <- m %>% addPolygons(
        data = aoi_to_display,
        fill = TRUE, fillColor = "yellow", fillOpacity = 0.001,
        color = "yellow", weight = 3, opacity = 1,
        popup = ~aoi_popup,
        options = pathOptions(pane = "aoi_pane"), group = "User AOI"
      )
    }
    
    # Let users switch basemaps and toggle overlays while preserving the
    # selected basemap across map re-renders.
    chosen_base <- isolate(selected_map_base())
    overlays_to_hide <- c(
      if (!roads_enabled) "JDSF Roads",
      if (!watercourse_buffers_enabled) "Watercourse Buffers",
      if (!watercourses_enabled) "Watercourses"
    )
    m <- m %>%
      hideGroup(setdiff(map_base_groups, chosen_base)) %>%
      showGroup(chosen_base)
    if (length(overlays_to_hide) > 0) m <- m %>% hideGroup(overlays_to_hide)
    if (!is.null(aoi_to_display)) {
      # The active boundary should stay visible when its geometry is selected
      # or edited, even if the User AOI overlay was previously toggled off.
      m <- m %>% showGroup("User AOI")
    }
    
    m <- m %>% addLayersControl(
      position = "topleft",
      baseGroups = map_base_groups,
      overlayGroups = c("JDSF Boundary", "JDSF Roads", "Inventory Plots", "Timber Harvest Plans", "User AOI"
                        , "Watercourse Buffers", "Watercourses"
      ),
      options = layersControlOptions(collapsed = TRUE)
    )
    
    # Keep the active analysis boundary in the same group as newly drawn
    # features, allowing Leaflet Draw to edit or delete uploaded, drawn, and
    # selected THP geometries through the same controls.
    if (requireNamespace("leaflet.extras", quietly = TRUE)) {
      m <- m %>% leaflet.extras::addDrawToolbar(
        targetGroup = "User AOI", 
        position = "topleft",
        singleFeature = TRUE,
        polygonOptions = leaflet.extras::drawPolygonOptions(),
        rectangleOptions = FALSE,
        polylineOptions = FALSE, circleOptions = FALSE, markerOptions = FALSE,
        circleMarkerOptions = FALSE, editOptions = leaflet.extras::editToolbarOptions()
      )
    }
    
    # Provide one-click extents for the whole forest and current plot cohort.
    
    # Bottom Left: Full Zoom (JDSF Boundary)
    m <- m %>% addEasyButton(easyButton(
      position = "bottomleft",
      icon = "fa-globe",
      title = "Full Zoom (JDSF Boundary)",
      onClick = JS(sprintf(
        "function(btn, map) { map.fitBounds([[%f, %f], [%f, %f]], {maxZoom: 17}); }",
        jdsf_bbox["ymin"], jdsf_bbox["xmin"], jdsf_bbox["ymax"], jdsf_bbox["xmax"]
      ))
    ))
    
    # Bottom Right: Zoom to Selected Plots
    m <- m %>% addEasyButton(easyButton(
      position = "bottomright",
      icon = "fa-crosshairs",
      title = "Zoom to Selected Plots",
      onClick = JS(sprintf(
        "function(btn, map) { map.fitBounds([[%f, %f], [%f, %f]], {maxZoom: 17}); }",
        pts_bbox["ymin"], pts_bbox["xmin"], pts_bbox["ymax"], pts_bbox["xmax"]
      ))
    ))
    
    # Set the initial viewport after all layers and controls are assembled.
    m <- m %>% fitBounds(
      lng1 = as.numeric(view_bbox["xmin"]), lat1 = as.numeric(view_bbox["ymin"]),
      lng2 = as.numeric(view_bbox["xmax"]), lat2 = as.numeric(view_bbox["ymax"]),
      options = list(maxZoom = 17)
    )
    initial_base_json <- jsonlite::toJSON(chosen_base, auto_unbox = TRUE)
    initial_roads_visible_json <- jsonlite::toJSON(roads_enabled, auto_unbox = TRUE)
    m <- htmlwidgets::onRender(
      m,
      htmlwidgets::JS(paste0(
        "function(el, x) {",
        "var map = this;",
        "var legend = el.querySelector('#chm-inferno-legend-content');",
        "if (legend) {",
        "var chmBase = 'Canopy Height Model (CHM)';",
        "function updateLegend(baseName) { legend.style.display = baseName === chmBase ? 'block' : 'none'; }",
        "updateLegend(", initial_base_json, ");",
        "map.on('baselayerchange', function(event) { updateLegend(event.name); });",
        "}",
        "var roadLegend = el.querySelector('#jdsf-roads-legend-control');",
        "function setRoadLegendVisible(visible) { if (roadLegend) roadLegend.style.display = visible ? 'block' : 'none'; }",
        "setRoadLegendVisible(", initial_roads_visible_json, ");",
        "function reportLazyOverlay(event, visible) {",
        "if (['JDSF Roads', 'Watercourses', 'Watercourse Buffers'].indexOf(event.name) !== -1 && window.Shiny && Shiny.setInputValue) {",
        "Shiny.setInputValue('map_lazy_overlay', {name: event.name, visible: visible, nonce: Date.now()}, {priority: 'event'});",
        "}",
        "}",
        "map.on('overlayadd', function(event) {",
        "if (event.name === 'JDSF Roads') setRoadLegendVisible(true);",
        "reportLazyOverlay(event, true);",
        "});",
        "map.on('overlayremove', function(event) {",
        "if (event.name === 'JDSF Roads') setRoadLegendVisible(false);",
        "reportLazyOverlay(event, false);",
        "});",
        "}"
      ))
    )
    
    m
  })
  # --- 3.6 Trend Shared Reactive Processing Pipeline ---
  processed_trend_data <- reactive({
    # Return one row per observed inventory year. The visit table, rather than
    # tree-row counts, defines CFI's denominator so zero-tree visits remain in
    # the sample and years with no visit records do not enter the trend.
    req(input$trend_min_dbh, input$trend_species_select)
    df <- filtered_data()
    
    if("year" %in% names(df)) df <- df %>% rename(Year = year)
    
    common_min <- if(input$dataset_select == "CFI") 7 else 5
    chosen_trend_min <- max(input$trend_min_dbh, common_min)
    
    if (input$dataset_select == "CFI") {
      selected_visits <- cfi_plot_visits %>%
        filter(plot_id %in% active_plot_ids())
      plot_counts <- selected_visits %>%
        group_by(Year) %>%
        summarize(n_plots_year = n_distinct(plot_id), .groups = "drop")
      # Keep numerator and denominator aligned: discard tree rows whose
      # plot-year is absent from the selected visit records.
      df <- semi_join(df, selected_visits, by = c("plot_id", "Year"))
    } else {
      pts_df <- active_pts()
      if ("year" %in% names(pts_df)) pts_df <- pts_df %>% rename(Year = year)
      
      if ("Year" %in% names(pts_df)) {
        plot_counts <- pts_df %>%
          st_drop_geometry() %>%
          filter(plot_id %in% active_plot_ids()) %>%
          group_by(Year) %>%
          summarize(n_plots_year = n_distinct(plot_id), .groups = "drop")
      } else {
        plot_counts <- tibble(
          Year = sort(unique(df$Year)),
          n_plots_year = length(unique(active_plot_ids()))
        )
      }
    }
    
    if (input$trend_species_select == "CONIFERS") {
      df <- df %>% filter(COMMON_NAME %in% conifer_common_names)
    } else if (input$trend_species_select == "HARDWOODS") {
      df <- df %>% filter(COMMON_NAME %in% hardwood_common_names)
    } else if (input$trend_species_select == "RW_DF") {
      df <- df %>% filter(COMMON_NAME %in% c(coast_redwood_names, douglas_fir_names))
    } else if (input$trend_species_select == "Coast Redwood") {
      df <- df %>% filter(COMMON_NAME %in% coast_redwood_names)
    } else if (input$trend_species_select == "Douglas-fir") {
      df <- df %>% filter(COMMON_NAME %in% douglas_fir_names)
    } else if (input$trend_species_select != "ALL") {
      df <- df %>% filter(COMMON_NAME == input$trend_species_select)
    }
    
    # Sum plot-level per-acre tree attributes, then join onto the visit-year
    # frame. Missing tree totals become zero for a recorded zero-tree visit.
    data <- df %>%
      filter(Dbh >= chosen_trend_min) %>% 
      group_by(Year) %>%
      summarize(
        tpa_total = sum(TPA, na.rm = TRUE),
        ba_total = sum(BA_ACRE, na.rm = TRUE),
        bdft_total = sum(BdFt_ACRE, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      right_join(plot_counts, by = "Year") %>%
      mutate(
        tpa_total = replace_na(tpa_total, 0),
        ba_total = replace_na(ba_total, 0),
        bdft_total = replace_na(bdft_total, 0),
        # Dividing by visits (not tree rows or all mapped points) averages the
        # plot contributions over the sample actually observed that year.
        `Trees Per Acre` = tpa_total / n_plots_year,
        `Basal Area (ft²)` = ba_total / n_plots_year,
        `Board Feet` = bdft_total / n_plots_year,
        `QMD (in.)` = if_else(
          `Trees Per Acre` > 0 & `Basal Area (ft²)` >= 0,
          sqrt(`Basal Area (ft²)` / (0.005454 * `Trees Per Acre`)),
          NA_real_
        )
      ) %>%
      select(Year, n_plots_year, `Trees Per Acre`, `Basal Area (ft²)`, `Board Feet`, `QMD (in.)`) %>%
      arrange(Year)
  })
  
  # Plot each metric on its own scale. Explicit grouping keeps points connected
  # within a metric even though per-year tooltip text changes with plot counts.
  output$trend_plot <- renderPlotly({
    trend_data <- processed_trend_data()
    req(nrow(trend_data) > 0)
    
    chosen_trend_min <- max(input$trend_min_dbh, if(input$dataset_select == "CFI") 7 else 5)
    trend_species_label <- trend_species_display_name(input$trend_species_select)
    trend_years <- sort(unique(trend_data$Year[is.finite(trend_data$Year)]))
    trend_year_label <- if (length(trend_years) == 0) {
      "Years unavailable"
    } else if (length(trend_years) == 1) {
      as.character(trend_years[[1]])
    } else {
      paste0(min(trend_years), "–", max(trend_years))
    }
    data <- trend_data %>%
      pivot_longer(-c(Year, n_plots_year)) %>%
      mutate(
        plot_count_label = paste0("Plots with recorded visits: ", n_plots_year),
        tooltip_label = paste0(
          "Year: ", Year, "<br>", name, ": ",
          format(round(value, 2), big.mark = ",", nsmall = 2, trim = TRUE),
          "<br>", plot_count_label
        )
      )
    format_trend_y_labels <- function(values) {
      finite_breaks <- sort(unique(values[is.finite(values)]))
      min_spacing <- if (length(finite_breaks) > 1) {
        min(diff(finite_breaks))
      } else {
        Inf
      }
      accuracy <- if (is.finite(min_spacing) && min_spacing < 1) {
        10 ^ floor(log10(min_spacing))
      } else {
        1
      }
      scales::label_number(accuracy = accuracy, big.mark = ",")(values)
    }
    
    p <- ggplot(data, aes(x = Year, y = value, color = name,
                          group = 1, text = tooltip_label)) +
      geom_line(linewidth = 1) + geom_point(size = 2) +
      facet_wrap(~name, scales = "free_y", ncol = 1) +
      theme_minimal() +
      scale_x_continuous(
        breaks = unique(data$Year),
        expand = expansion(mult = c(0.08, 0.04))
      ) +
      scale_y_continuous(labels = format_trend_y_labels) +
      labs(
        title = paste0(
          "Temporal Trends: ", active_aoi_display_name(), " | ",
          input$dataset_select, " ", trend_year_label, " | ",
          trend_species_label, " (DBH \u2265 ", chosen_trend_min, " in.)"
        ),
        y = "Annual Value (per acre; QMD in.)",
        color = NULL
      ) +
      theme(
        strip.text = element_text(size = 12, face = "bold"),
        plot.title = element_text(margin = margin(b = 20)),
        panel.spacing = grid::unit(0.25, "lines"),
        axis.title.y = element_text(margin = margin(t = 0, r = 25, b = 0, l = 0)),
        legend.position = "none"
      )

    ggplotly(p, tooltip = "text") %>%
      plotly::style(hovertemplate = "%{text}<extra></extra>") %>%
      layout(
        margin = list(l = 100, r = 20, b = 25, t = 70),
        yaxis = list(title = list(standoff = 30))
      )
  })
  
  output$download_trend_csv <- downloadHandler(
    # Export the exact processed annual values shown in the chart, rounded for
    # a compact handoff to spreadsheet/GIS workflows.
    filename = function() {
      safe_species <- gsub("[^A-Za-z0-9_-]+", "_", trend_species_display_name(input$trend_species_select))
      paste0("temporal_trends_", input$dataset_select, "_", safe_species, "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      # Include the filter settings and boundary context so the CSV remains
      # interpretable after it is separated from the interactive dashboard.
      effective_min_dbh <- max(
        input$trend_min_dbh,
        if (input$dataset_select == "CFI") 7 else 5
      )
      export_data <- processed_trend_data() %>%
        mutate(
          Dataset = input$dataset_select,
          AOI_Name = active_aoi_name(),
          AOI_Acres = active_acreage(),
          Trend_Species = trend_species_display_name(input$trend_species_select),
          Trend_Minimum_DBH_inches = effective_min_dbh
        ) %>%
        select(
          Dataset, AOI_Name, AOI_Acres, Trend_Species, Trend_Minimum_DBH_inches,
          Year, n_plots_year, `Trees Per Acre`, `Basal Area (ft²)`, `Board Feet`, `QMD (in.)`
        ) %>%
        mutate(across(where(is.numeric), ~ round(., 2)))
      
      write.csv(export_data, file, row.names = FALSE)
    }
  )
  
  
  
  # --- 3.7 Stand Table Shared Reactive Processing Pipeline ---
  processed_stand_data <- reactive({
    # Build the selected-year stand table and its landscape summary from the
    # same plot cohort so displayed counts and per-acre values stay consistent.
    req(input$year_select, input$stand_var, input$min_dbh, input$species_select)
    
    df <- filtered_data()
    if("year" %in% names(df)) df <- df %>% rename(Year = year)
    
    pts_df <- active_pts()
    if ("year" %in% names(pts_df)) pts_df <- pts_df %>% rename(Year = year)
    if ("Year" %in% names(pts_df)) pts_df <- pts_df %>% rename(Year = Year)
    
    if (input$dataset_select == "FRI") {
      # FRI point records are year-specific, so count the selected spatial
      # plots present in the chosen inventory year.
      cohort_plots_in_aoi <- pts_df %>% 
        filter(plot_id %in% active_plot_ids(), Year == input$year_select) %>% 
        pull(plot_id) %>% 
        unique()
      cohort_plot_ids <- cohort_plots_in_aoi
      n_plots <- length(cohort_plot_ids)
      n_unvisited_plots <- 0L
    } else {
      # CFI plot locations persist across remeasurements; use the visit table
      # to count only selected plots actually visited in this year. A visit
      # with no tree rows remains in the denominator as a true zero.
      selected_visits <- cfi_plot_visits %>%
        filter(plot_id %in% active_plot_ids(), Year == as.integer(input$year_select))
      visited_plot_ids <- unique(selected_visits$plot_id)
      cohort_plot_ids <- visited_plot_ids
      n_plots <- length(cohort_plot_ids)
      # This count explains why the annual CFI denominator may be smaller than
      # the number of mapped plots selected in the AOI.
      n_unvisited_plots <- max(0L, length(unique(active_plot_ids())) - n_plots)
      # Keep tree totals limited to the exact plot-year cohort being averaged.
      df <- semi_join(df, selected_visits, by = c("plot_id", "Year"))
    }
    
    # Without any observed plots, an average has no valid denominator.
    if (n_plots == 0) return(NULL)
    
    # Filter measurements to the chosen year/DBH. Plot counts are independent
    # of these tree filters, and all species remain available for AOI detail rows.
    year_data_all <- df %>%
      filter(Year == input$year_select, Dbh >= input$min_dbh)
    year_data_all <- semi_join(year_data_all, tibble(plot_id = cohort_plot_ids), by = "plot_id")
    year_data <- year_data_all
    
    if (input$species_select == "RW_DF") {
      year_data <- year_data %>% 
        filter(COMMON_NAME %in% c(coast_redwood_names, douglas_fir_names))
    } else if (input$species_select == "CONIFERS") {
      year_data <- year_data %>%
        filter(COMMON_NAME %in% conifer_common_names)
    } else if (input$species_select == "HARDWOODS") {
      year_data <- year_data %>%
        filter(COMMON_NAME %in% hardwood_common_names)
    } else if (input$species_select == "Coast Redwood") {
      year_data <- year_data %>%
        filter(COMMON_NAME %in% coast_redwood_names)
    } else if (input$species_select == "Douglas-fir") {
      year_data <- year_data %>%
        filter(COMMON_NAME %in% douglas_fir_names)
    } else if (input$species_select != "ALL") {
      year_data <- year_data %>% 
        filter(COMMON_NAME == input$species_select)
    }
    
    # Preserve the plot denominator even when no tree rows match. This is how
    # a documented clearcut/zero-tree visit produces a valid zero estimate.
    acres <- active_acreage()
    
    available_species <- sort(unique(as.character(year_data_all$COMMON_NAME)))
    available_species <- available_species[!is.na(available_species) & nzchar(trimws(available_species))]
    if (input$species_select == "ALL") {
      selected_species_names <- available_species
      selection_label <- "All Species"
    } else if (input$species_select == "CONIFERS") {
      selected_species_names <- intersect(available_species, conifer_common_names)
      selection_label <- "All Conifers"
    } else if (input$species_select == "HARDWOODS") {
      selected_species_names <- intersect(available_species, hardwood_common_names)
      selection_label <- "All Broadleaf"
    } else if (input$species_select == "RW_DF") {
      selected_species_names <- intersect(available_species, c(coast_redwood_names, douglas_fir_names))
      selection_label <- "Coast Redwood + Douglas-fir"
    } else if (input$species_select == "Coast Redwood") {
      selected_species_names <- intersect(available_species, coast_redwood_names)
      selection_label <- "Coast Redwood"
    } else if (input$species_select == "Douglas-fir") {
      selected_species_names <- intersect(available_species, douglas_fir_names)
      selection_label <- "Douglas-fir"
    } else {
      selected_species_names <- intersect(available_species, input$species_select)
      selection_label <- input$species_select
    }
    
    summary_metric_vars <- c("TPA", "BA_ACRE", "BdFt_ACRE")
    plot_species_totals <- year_data_all %>%
      group_by(plot_id, COMMON_NAME) %>%
      summarize(across(all_of(summary_metric_vars), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
    selected_plot_totals <- year_data %>%
      group_by(plot_id) %>%
      summarize(across(all_of(summary_metric_vars), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
    
    summarize_species_set <- function(species_names, include_unclassified = FALSE) {
      category_totals <- plot_species_totals %>%
        filter(COMMON_NAME %in% species_names)
      if (include_unclassified) {
        category_totals <- bind_rows(
          category_totals,
          plot_species_totals %>% filter(is.na(COMMON_NAME) | !nzchar(trimws(COMMON_NAME)))
        )
      }
      category_totals %>%
        group_by(plot_id) %>%
        summarize(across(all_of(summary_metric_vars), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
    }
    
    make_summary_row <- function(label, category_plot_totals, level = 0, bold = FALSE) {
      plot_totals <- tibble(plot_id = cohort_plot_ids) %>%
        left_join(category_plot_totals, by = "plot_id") %>%
        mutate(across(all_of(summary_metric_vars), ~ tidyr::replace_na(.x, 0)))
      metric_estimates <- vapply(summary_metric_vars, function(metric) mean(plot_totals[[metric]]), numeric(1))
      metric_ses <- vapply(summary_metric_vars, function(metric) {
        if (n_plots > 1) stats::sd(plot_totals[[metric]]) / sqrt(n_plots) else NA_real_
      }, numeric(1))
      qmd_estimate <- if (metric_estimates[["TPA"]] > 0 && metric_estimates[["BA_ACRE"]] >= 0) {
        sqrt(metric_estimates[["BA_ACRE"]] / (0.005454 * metric_estimates[["TPA"]]))
      } else {
        NA_real_
      }
      tibble(
        label = label,
        level = level,
        bold = bold,
        TPA = metric_estimates[["TPA"]],
        TPA_se = metric_ses[["TPA"]],
        TPA_expanded = metric_estimates[["TPA"]] * acres,
        TPA_se_expanded = metric_ses[["TPA"]] * acres,
        BA_ACRE = metric_estimates[["BA_ACRE"]],
        BA_ACRE_se = metric_ses[["BA_ACRE"]],
        BA_ACRE_expanded = metric_estimates[["BA_ACRE"]] * acres,
        BA_ACRE_se_expanded = metric_ses[["BA_ACRE"]] * acres,
        BdFt_ACRE = metric_estimates[["BdFt_ACRE"]],
        BdFt_ACRE_se = metric_ses[["BdFt_ACRE"]],
        BdFt_ACRE_expanded = metric_estimates[["BdFt_ACRE"]] * acres,
        BdFt_ACRE_se_expanded = metric_ses[["BdFt_ACRE"]] * acres,
        QMD = qmd_estimate
      )
    }
    
    species_display_name <- function(name) {
      if (name == "Coast Redwood") {
        "Coast Redwood (growth unspecified)"
      } else if (name == "Douglas-fir") {
        "Douglas-fir (growth unspecified)"
      } else {
        name
      }
    }
    make_species_rows <- function(species_names, level = 1) {
      lapply(species_names, function(species_name) {
        make_summary_row(
          species_display_name(species_name),
          plot_species_totals %>%
            filter(COMMON_NAME == species_name) %>%
            select(plot_id, all_of(summary_metric_vars)),
          level = level
        )
      })
    }
    
    # Keep the active selection total first, then add relevant group/species
    # estimates. Each row gets its own plot-level SE rather than summing SEs.
    summary_rows <- list(
      make_summary_row(paste0(selection_label, " (Total)"), selected_plot_totals, bold = TRUE)
    )
    if (input$species_select == "ALL") {
      present_conifers <- intersect(available_species, conifer_common_names)
      present_broadleaf <- intersect(available_species, hardwood_common_names)
      other_species <- setdiff(available_species, c(conifer_common_names, hardwood_common_names))
      unclassified_data <- plot_species_totals %>%
        filter(is.na(COMMON_NAME) | !nzchar(trimws(COMMON_NAME)))
      
      if (length(present_conifers) > 0) {
        summary_rows <- c(summary_rows, list(make_summary_row("Conifers (Subtotal)", summarize_species_set(present_conifers), level = 0, bold = TRUE)))
        summary_rows <- c(summary_rows, make_species_rows(present_conifers))
      }
      if (length(present_broadleaf) > 0) {
        summary_rows <- c(summary_rows, list(make_summary_row("Broadleaf (Subtotal)", summarize_species_set(present_broadleaf), level = 0, bold = TRUE)))
        summary_rows <- c(summary_rows, make_species_rows(present_broadleaf))
      }
      if (length(other_species) > 0 || nrow(unclassified_data) > 0) {
        summary_rows <- c(summary_rows, list(make_summary_row("Other / Unclassified (Subtotal)", summarize_species_set(other_species, include_unclassified = TRUE), level = 0, bold = TRUE)))
        summary_rows <- c(summary_rows, make_species_rows(other_species))
        if (nrow(unclassified_data) > 0) {
          summary_rows <- c(summary_rows, list(make_summary_row(
            "Unclassified species",
            unclassified_data %>%
              group_by(plot_id) %>%
              summarize(across(all_of(summary_metric_vars), ~ sum(.x, na.rm = TRUE)), .groups = "drop"),
            level = 1
          )))
        }
      }
    } else if (input$species_select == "CONIFERS") {
      summary_rows <- c(summary_rows, make_species_rows(selected_species_names))
    } else if (input$species_select == "HARDWOODS") {
      summary_rows <- c(summary_rows, make_species_rows(selected_species_names))
    } else if (input$species_select == "Coast Redwood" || input$species_select == "Douglas-fir") {
      ordered_growth_names <- c(
        paste0("Young-Growth ", input$species_select),
        paste0("Old-Growth ", input$species_select),
        input$species_select
      )
      summary_rows <- c(summary_rows, make_species_rows(intersect(ordered_growth_names, selected_species_names)))
    } else if (input$species_select == "RW_DF") {
      for (group in list(
        list(label = "Coast Redwood", names = intersect(available_species, coast_redwood_names)),
        list(label = "Douglas-fir", names = intersect(available_species, douglas_fir_names))
      )) {
        if (length(group$names) > 0) {
          summary_rows <- c(summary_rows, list(make_summary_row(
            paste0(group$label, " (Subtotal)"),
            summarize_species_set(group$names),
            level = 0,
            bold = TRUE
          )))
          ordered_names <- c(
            paste0("Young-Growth ", group$label),
            paste0("Old-Growth ", group$label),
            group$label
          )
          summary_rows <- c(summary_rows, make_species_rows(intersect(ordered_names, group$names)))
        }
      }
    }
    summary_rows <- dplyr::bind_rows(summary_rows)
    selected_summary <- summary_rows[1, ]
    selected_metric <- input$stand_var
    selected_metric_se <- paste0(selected_metric, "_se")
    selected_metric_expanded <- paste0(selected_metric, "_expanded")
    selected_metric_se_expanded <- paste0(selected_metric, "_se_expanded")
    
    if (nrow(year_data) == 0) {
      return(list(
        data = tibble(), 
        acres = acres, 
        n_plots = n_plots, 
        n_unvisited_plots = n_unvisited_plots,
        grand_total_per_acre = selected_summary[[selected_metric]],
        grand_total_expanded = selected_summary[[selected_metric_expanded]],
        se_per_acre = selected_summary[[selected_metric_se]],
        se_expanded = selected_summary[[selected_metric_se_expanded]],
        no_matching_trees = TRUE,
        summary_rows = summary_rows,
        max_bin = 40
      ))
    }
    
    # Keep the selected estimate and SE sourced from the first AOI summary row.
    target_var <- sym(input$stand_var)
    global_per_acre <- selected_summary[[selected_metric]]
    global_expanded <- selected_summary[[selected_metric_expanded]]
    se_per_acre <- selected_summary[[selected_metric_se]]
    se_expanded <- selected_summary[[selected_metric_se_expanded]]
    
    max_dbh <- max(year_data$Dbh, na.rm = TRUE)
    max_bin <- ceiling(max_dbh / 2) * 2
    if (max_bin < 40) max_bin = 40 
    
    # Use 2-inch DBH bins (1-<3, 3-<5, etc.); complete() later adds empty bins
    # so all stand tables share a continuous diameter-class axis.
    breaks_seq <- seq(1, max_bin + 1, by = 2)
    labels_seq <- seq(2, max_bin, by = 2)
    
    st_data <- year_data %>%
      mutate(DBH_Class = cut(Dbh, 
                             breaks = breaks_seq, 
                             labels = labels_seq, 
                             right = FALSE)) %>%
      group_by(DBH_Class) %>%
      summarize(PerAcreValue = sum(!!target_var, na.rm = TRUE) / n_plots, .groups = "drop") %>%
      filter(!is.na(DBH_Class)) %>%
      mutate(DBH_Class = as.numeric(as.character(DBH_Class))) %>%
      tidyr::complete(DBH_Class = seq(2, max_bin, by = 2), fill = list(PerAcreValue = 0)) %>%
      mutate(DBH_Range = paste0(DBH_Class - 1, ".0 - ", DBH_Class + 0.99, "\""))
    
    list(
      data = st_data, 
      acres = acres, 
      n_plots = n_plots,
      n_unvisited_plots = n_unvisited_plots,
      grand_total_per_acre = global_per_acre,
      grand_total_expanded = global_expanded,
      se_per_acre = se_per_acre,
      se_expanded = se_expanded,
      no_matching_trees = FALSE,
      summary_rows = summary_rows,
      max_bin = max_bin
    )
  })  
  
  # Render the DBH-class averages calculated above. Hover text exposes exact
  # values while the chart stays compact enough for visual comparison.
  output$stand_table_plot <- renderPlotly({
    res <- processed_stand_data()
    req(res, nrow(res$data) > 0)
    st_data <- res$data
    
    y_axis_label <- case_when(
      input$stand_var == "TPA"        ~ "Average Trees Per Acre",
      input$stand_var == "BA_ACRE"   ~ "Average Basal Area Per Acre",
      input$stand_var == "BdFt_ACRE" ~ "Average Board Feet Per Acre",
      TRUE                           ~ paste("Average", input$stand_var, "Per Acre")
    )
    
    aoi_title <- active_aoi_display_name()
    
    species_title <- case_when(
      input$species_select == "ALL"   ~ "All Species",
      input$species_select == "CONIFERS" ~ "All Conifers",
      input$species_select == "HARDWOODS" ~ "All Hardwoods",
      input$species_select == "RW_DF" ~ "Coast Redwood + Douglas-fir",
      TRUE                            ~ input$species_select
    )
    
    all_2inch_ticks <- seq(2, res$max_bin, by = 2)
    
    p <- ggplot(st_data, aes(x = DBH_Class, y = PerAcreValue,
                             text = paste0("DBH Class: ", DBH_Class, "<br>",
                                           "DBH Range: ", DBH_Range, "<br>", 
                                           y_axis_label, ": ", format(round(PerAcreValue, 2), big.mark = ",")))) +
      geom_col(fill = "forestgreen", width = 1.6) +
      theme_minimal() +
      scale_x_continuous(labels = scales::label_number(accuracy = 1)) +
      scale_y_continuous(labels = scales::label_number(accuracy = 1)) +
      labs(x = "DBH Class (2-inch classes)", y = y_axis_label,
           title = paste0("Stand Table: ", aoi_title, " | ", input$dataset_select, " ", input$year_select, " | ", species_title, " (DBH \u2265 ", input$min_dbh, " in.)")) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(margin = margin(t = 0, r = 15, b = 0, l = 0))
      ) 
    
    ggplotly(p, tooltip = "text") %>% 
      layout(
        margin = list(l = 80, b = 60),
        xaxis = list(
          tickmode = "array",
          tickvals = all_2inch_ticks,
          ticktext = all_2inch_ticks, 
          tickangle = 45
        )
      )
  })
  
  output$download_stand_table_csv <- downloadHandler(
    # Export the same diameter-class estimates plus their year, filters, acres,
    # expansion, and sampled-plot denominator for reproducibility.
    filename = function() {
      paste0("stand_table_", input$dataset_select, "_", input$year_select, "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      res <- processed_stand_data()
      req(res)
      
      metric_label <- case_when(
        input$stand_var == "TPA"       ~ "Trees Per Acre",
        input$stand_var == "BA_ACRE"   ~ "Basal Area Per Acre",
        input$stand_var == "BdFt_ACRE" ~ "Board Feet Per Acre",
        TRUE                           ~ paste(input$stand_var, "Per Acre")
      )
      
      species_label <- case_when(
        input$species_select == "ALL"   ~ "All Species Mix",
        input$species_select == "CONIFERS" ~ "All Conifers",
        input$species_select == "HARDWOODS" ~ "All Hardwoods",
        input$species_select == "RW_DF" ~ "Coast Redwood + Douglas-fir",
        TRUE                            ~ input$species_select
      )
      
      if (nrow(res$data) == 0) {
        max_bin_fallback <- 40
        blank_classes <- tibble(
          DBH_Class = seq(2, max_bin_fallback, by = 2),
          PerAcreValue = 0
        ) %>%
          mutate(DBH_Range = paste0(DBH_Class - 1, ".0 - ", DBH_Class + 0.99, "\""))
        
        export_data <- blank_classes %>%
          mutate(
            Dataset = input$dataset_select,
            AOI_Name = active_aoi_name(),
            Year = input$year_select,
            Species = species_label,
            Minimum_DBH_inches = input$min_dbh,
            Metric = metric_label,
            Expanded_Estimate = 0,
            AOI_Acres = res$acres,
            Sampled_Plots = res$n_plots
          ) %>%
          select(
            Dataset, AOI_Name, Year, Species, Minimum_DBH_inches, Metric,
            DBH_Class, DBH_Range, PerAcreValue, Expanded_Estimate,
            AOI_Acres, Sampled_Plots
          )
      } else {
        export_data <- res$data %>%
          mutate(
            Dataset = input$dataset_select,
            AOI_Name = active_aoi_name(),
            Year = input$year_select,
            Species = species_label,
            Minimum_DBH_inches = input$min_dbh,
            Metric = metric_label,
            Expanded_Estimate = PerAcreValue * res$acres,
            AOI_Acres = res$acres,
            Sampled_Plots = res$n_plots
          ) %>%
          select(
            Dataset, AOI_Name, Year, Species, Minimum_DBH_inches, Metric,
            DBH_Class, DBH_Range, PerAcreValue, Expanded_Estimate,
            AOI_Acres, Sampled_Plots
          )
      }
      
      # Round all numeric columns to 2 decimal places before exporting
      export_data <- export_data %>%
        mutate(across(where(is.numeric), ~ round(., 2)))
      
      write.csv(export_data, file, row.names = FALSE)
    }
  )
  
  # Show the selected AOI area, sampled visits, all per-acre metrics, QMD,
  # species breakdowns, and separate plot-level standard errors beside the stand table.
  output$aoi_totals_table <- renderUI({
    res <- processed_stand_data()
    req(res)
    
    format_summary_value <- function(value, digits = 2) {
      if (is.na(value)) "—" else format(round(value, digits), big.mark = ",", trim = TRUE)
    }
    summary_body_rows <- lapply(seq_len(nrow(res$summary_rows)), function(i) {
      row <- res$summary_rows[i, ]
      label_style <- if (row$level > 0) "padding-left: 24px;" else NULL
      row_label <- if (isTRUE(row$bold)) tags$b(row$label) else row$label
      
      tags$tr(
        tags$td(style = label_style, row_label),
        tags$td(style = "text-align: center;", format_summary_value(row$TPA)),
        tags$td(style = "text-align: center;", format_summary_value(row$TPA_se)),
        tags$td(style = "text-align: center;", format_summary_value(row$BA_ACRE)),
        tags$td(style = "text-align: center;", format_summary_value(row$BA_ACRE_se)),
        tags$td(style = "text-align: center;", format_summary_value(row$BdFt_ACRE)),
        tags$td(style = "text-align: center;", format_summary_value(row$BdFt_ACRE_se)),
        tags$td(style = "text-align: center;", format_summary_value(row$QMD))
      )
    })
    
    div(class = "total-box",
        div(style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 8px; margin-bottom: 10px;",
            h5(style = "margin: 0;",
               tags$b(paste0(
                 "AOI Summary: ", active_aoi_display_name(), " | ",
                 input$dataset_select, " ", input$year_select, " | DBH ≥ ",
                 input$min_dbh, " in."
               ))),
            downloadButton("download_aoi_summary_csv", "Export AOI Summary CSV")
        ),
        p(style = "margin-bottom: 5px;",
          paste0("Active Boundary Size: ", format(round(res$acres, 1), big.mark = ","), " Acres")
        ),
        p(style = "margin-top: 0px; margin-bottom: 15px; color: #555555; font-size: 0.95em;",
          tags$em(paste0("Total Sampled Inventory Plots: ", res$n_plots))
        ),
        if (res$no_matching_trees) {
          p(style = "margin-top: -10px; margin-bottom: 15px; color: #555555; font-size: 0.9em;",
            tags$em("No trees match the selected criteria; the selected total and breakdown are shown as zero."))
        },
        if (input$dataset_select == "CFI" && res$n_unvisited_plots > 0) {
          p(style = "margin-top: -10px; margin-bottom: 15px; color: #555555; font-size: 0.9em;",
            paste0(res$n_unvisited_plots,
                   " selected mapped plot(s) have no visit record for ",
                   input$year_select, " and are excluded from the average."))
        },
        tags$table(class = "table table-condensed table-striped", style = "margin-bottom:0px; background:transparent;",
                   tags$thead(
                     tags$tr(
                       tags$th("Species / Group"),
                       tags$th(style = "text-align: center;", "Trees / Acre"),
                       tags$th(style = "text-align: center;", "SE"),
                       tags$th(style = "text-align: center;", "Basal Area (sq. ft.) / Acre"),
                       tags$th(style = "text-align: center;", "SE"),
                       tags$th(style = "text-align: center;", "Board Feet / Acre"),
                       tags$th(style = "text-align: center;", "SE"),
                       tags$th(style = "text-align: center;", "QMD (in.)")
                     )
                   ),
                   tags$tbody(summary_body_rows)
        ),
        p(style = "margin-top: 8px; margin-bottom: 0px; color: #555555; font-size: 0.9em;",
          tags$em(paste(
            "SE is shown in a separate column for trees per acre, basal area per acre, and board feet per acre.",
            "QMD = √(basal area / (0.005454 × TPA)).",
            "SE is unavailable when fewer than two plots were sampled."
          )))
    )
  })
  output$download_aoi_summary_csv <- downloadHandler(
    filename = function() {
      safe_aoi_name <- gsub("[^A-Za-z0-9_-]+", "_", active_aoi_display_name())
      paste0(
        "aoi_summary_", safe_aoi_name, "_", input$dataset_select, "_",
        input$year_select, "_", Sys.Date(), ".csv"
      )
    },
    content = function(file) {
      res <- processed_stand_data()
      req(res)
      
      export_data <- res$summary_rows %>%
        transmute(
          `Species / Group` = label,
          `Trees / Acre` = TPA,
          `TPA SE` = TPA_se,
          `Basal Area (sq. ft.) / Acre` = BA_ACRE,
          `BA SE` = BA_ACRE_se,
          `Board Feet / Acre` = BdFt_ACRE,
          `BdFt SE` = BdFt_ACRE_se,
          `QMD (in.)` = QMD
        ) %>%
        mutate(
          `AOI Name` = active_aoi_display_name(),
          Inventory = input$dataset_select,
          `Inventory Year` = input$year_select,
          `Minimum DBH (in.)` = input$min_dbh,
          `AOI Acres` = res$acres,
          `Sampled Plots` = res$n_plots
        ) %>%
        select(
          `AOI Name`, Inventory, `Inventory Year`, `Minimum DBH (in.)`,
          `AOI Acres`, `Sampled Plots`, everything()
        ) %>%
        mutate(across(where(is.numeric), ~ round(.x, 2)))
      
      write.csv(export_data, file, row.names = FALSE, na = "")
    }
  )
}

shinyApp(ui, server)
