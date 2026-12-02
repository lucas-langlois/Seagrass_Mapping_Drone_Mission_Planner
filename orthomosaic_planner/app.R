# /app.R

# ==============================================================================
# Seagrass Mapping Flight Planner - A Shiny App
#
# This app allows users to plan a drone mapping mission by interactively
# selecting waypoints on a map. It calculates key flight metrics based on
# user-defined parameters.
#
# Required Packages:
# install.packages(c("shiny", "leaflet", "geosphere", "dplyr"))
#
# To Run:
# 1. Save this code as a single file named `app.R`.
# 2. Open R or RStudio.
# 3. Run the command: `shiny::runApp()` in the same directory as the file.
# ==============================================================================

library(shiny)
library(leaflet)
library(geosphere) # For distance and area calculations
library(dplyr)     # For data manipulation
library(sf)        # For spatial data handling

if (!requireNamespace("leaflet.extras", quietly = TRUE)) {
  stop("Please install the 'leaflet.extras' package: install.packages('leaflet.extras')")
}
if (!requireNamespace("zip", quietly = TRUE)) {
  stop("Please install the 'zip' package: install.packages('zip')")
}
if (!requireNamespace("shinyjs", quietly = TRUE)) {
  stop("Please install the 'shinyjs' package: install.packages('shinyjs')")
}

library(shinyjs)   # For enabling/disabling buttons
library(leaflet.extras) # For draw tools
library(zip)       # For KMZ creation

# Land exclusion and flight restrictions, shared with the spot-check planner.
# The folder sits at the repository root: "restrictions" when run as part of
# the integrated app, "../restrictions" when this planner runs on its own.
restrictions_dir <- local({
  candidates <- c("restrictions", file.path("..", "restrictions"))
  found <- candidates[file.exists(file.path(candidates, "restrictions.R"))]
  if (!length(found)) stop("Could not find the shared 'restrictions' folder.")
  found[1]
})
source(file.path(restrictions_dir, "restrictions.R"), local = TRUE)
# The integrated app loads the data once and injects it for both planners.
if (!exists("restriction_data", inherits = FALSE)) {
  restriction_data <- load_restriction_data(restrictions_dir)
}

# Digital Earth Australia OGC Web Map Service. The tidal-composite layer's
# default time is the latest published annual composite.
dea_wms_url <- "https://ows.dea.ga.gov.au/"
dea_tidal_layer <- "ga_s2_tidal_composites_cyear_3"
dea_intertidal_layer <- "ga_s2ls_intertidal_cyear_3"
dea_intertidal_legend_url <- paste0(
  dea_wms_url,
  "legend/ga_s2ls_intertidal_cyear_3/intertidal_extents/legend.png"
)
dea_attribution <- paste0(
  "Digital Earth Australia &copy; Commonwealth of Australia ",
  "(Geoscience Australia), CC BY 4.0"
)

# Mechanical-shutter aircraft, RGB mapping-camera, and DJI WPML profiles. M3E
# footprint values are calibrated against supplied Pilot 2 missions; the M4E
# wide camera and the M3M RGB camera have the same image dimensions and field
# of view. Photo intervals follow DJI's published specifications for the RGB
# camera. The M3M has two profiles: RGB only (lens "visable") and RGB plus the
# four multispectral bands (lens "visable,narrow_band"). When both are
# captured, the narrower multispectral footprint (61.2 x 48.1 deg FOV,
# 2592 x 1944 px) sets line spacing and photo spacing, and the multispectral
# 2 s minimum interval sets speed, so both image sets meet the chosen overlap.
# GSD planning stays on the RGB camera. lens_index NULL keeps each export's
# original lens string for the M3E and M4E.
mapping_aircraft_profiles <- list(
  mavic3e = list(
    label = "DJI Mavic 3E",
    drone_enum = 77L, drone_sub_enum = 0L,
    payload_enum = 66L, payload_sub_enum = 0L, payload_position = 0L,
    image_width = 5280, image_height = 3956,
    gsd_width_ratio = 17.3 / 12.3,
    footprint_width_ratio = 1.4190003691672783,
    footprint_height_ratio = 1.0626524487600355,
    min_photo_interval = 0.701063215732574,
    max_mapping_speed = 15,
    camera_note = "20 MP 4/3 wide camera; mechanical shutter"
  ),
  mavic3m = list(
    label = "DJI Mavic 3M",
    drone_enum = 77L, drone_sub_enum = 2L,
    payload_enum = 68L, payload_sub_enum = 0L, payload_position = 0L,
    image_width = 5280, image_height = 3956,
    gsd_width_ratio = 17.3 / 12.3,
    footprint_width_ratio = 1.4190003691672783,
    footprint_height_ratio = 1.0626524487600355,
    min_photo_interval = 0.7,
    max_mapping_speed = 15,
    camera_note = "20 MP 4/3 RGB camera; mechanical shutter; RGB capture only",
    lens_index = "visable"
  ),
  mavic3m_ms = list(
    label = "DJI Mavic 3M (RGB + multispectral)",
    handoff_key = "mavic3m",
    drone_enum = 77L, drone_sub_enum = 2L,
    payload_enum = 68L, payload_sub_enum = 0L, payload_position = 0L,
    image_width = 5280, image_height = 3956,
    gsd_width_ratio = 17.3 / 12.3,
    footprint_width_ratio = 2 * tan(61.2 / 2 * pi / 180),
    footprint_height_ratio = 2 * tan(48.1 / 2 * pi / 180),
    min_photo_interval = 2,
    max_mapping_speed = 15,
    ms_image_width = 2592,
    camera_note = paste(
      "20 MP RGB plus 5 MP G/R/RE/NIR multispectral captured together;",
      "spacing uses the narrower multispectral footprint"
    ),
    lens_index = "visable,narrow_band"
  ),
  matrice4e = list(
    label = "DJI Matrice 4E",
    drone_enum = 99L, drone_sub_enum = 0L,
    payload_enum = 88L, payload_sub_enum = 0L, payload_position = 0L,
    image_width = 5280, image_height = 3956,
    gsd_width_ratio = 17.3 / 12.3,
    footprint_width_ratio = 1.4190003691672783,
    footprint_height_ratio = 1.0626524487600355,
    min_photo_interval = 0.5,
    max_mapping_speed = 21,
    camera_note = "20 MP 4/3 wide camera; mechanical shutter"
  )
)

# ==============================================================================
# User Interface (UI)
# ==============================================================================
committedNumericInput <- function(...) {
  control <- numericInput(...)
  control$children[[2]]$attribs$onblur <- paste0(
    "Shiny.setInputValue(this.id + '_committed', Date.now(), ",
    "{priority: 'event'});"
  )
  control
}

ui <- fluidPage(
  useShinyjs(),  # Enable shinyjs
  busy_indicator_tags(),
  planner_layout_tags(),
  tags$head(tags$style(HTML("
    .mission-metrics-panel {
      padding: 10px 12px;
      margin-bottom: 0;
    }
    .mission-metrics-grid {
      display: grid;
      grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);
      gap: 10px 18px;
    }
    .mission-metric-section + .mission-metric-section {
      border-left: 1px solid #ddd;
      padding-left: 18px;
    }
    .mission-metric-heading {
      font-weight: 700;
      margin-bottom: 5px;
      color: #222;
    }
    .mission-metric-row {
      display: flex;
      justify-content: space-between;
      align-items: baseline;
      gap: 8px;
      padding: 1px 0;
      line-height: 1.3;
    }
    .mission-metric-label {
      color: #444;
    }
    .mission-metric-value {
      font-weight: 600;
      text-align: right;
      white-space: nowrap;
    }
    @media (max-width: 1100px) {
      .mission-metrics-grid { grid-template-columns: 1fr; }
      .mission-metric-section + .mission-metric-section {
        border-left: 0;
        border-top: 1px solid #ddd;
        padding-left: 0;
        padding-top: 8px;
      }
    }
    .aoi-resize-panel {
      margin: 10px 0 4px;
      padding: 7px 10px 9px;
      border: 1px solid #d5d5d5;
      border-radius: 4px;
      background: #fafafa;
    }
    .aoi-resize-panel summary {
      cursor: pointer;
      font-weight: 600;
    }
    .aoi-resize-panel .form-group {
      margin: 8px 0 4px;
    }
  "))),
  
  # --- App Title ---
  titlePanel("Seagrass Mapping Flight Planner"),

  # --- Main Layout ---
  # Resizable settings panel; the map stays in view while the settings scroll.
  tagAppendAttributes(class = "resizable-layout", id = "mapping_layout", sidebarLayout(
    # --- Sidebar Panel for Inputs and Outputs ---
    sidebarPanel(
      width = 4,
      h4("Mission Parameters"),
      p("Draw or import a polygon to define the seagrass mapping area."),

      # --- KML Import ---
      tags$hr(),
      fileInput("kml_file", "Import KML Polygon", accept = c(".kml")),
      tags$details(
        class = "aoi-resize-panel",
        tags$summary("Resize or rotate AOI"),
        fluidRow(
          column(
            7,
            numericInput("target_area", "Target area:", value = 1, min = 0.0001, step = 0.1)
          ),
          column(
            5,
            selectInput(
              "target_area_unit",
              "Units:",
              choices = c("Hectares" = "ha", "Acres" = "acres"),
              selected = "ha"
            )
          )
        ),
        actionButton(
          "resize_polygon_area",
          "Apply Area Resize",
          icon = icon("expand-arrows-alt"),
          class = "btn-info btn-sm"
        ),
        tags$hr(style = "margin:10px 0;"),
        sliderInput(
          "polygon_rotation_angle",
          "Rotation angle (degrees):",
          min = -180,
          max = 180,
          value = 0,
          step = 1,
          ticks = TRUE,
          width = "100%"
        ),
        tags$div(
          style = paste(
            "display:flex;justify-content:space-between;",
            "margin:-8px 2px 8px;font-size:11px;color:#666;"
          ),
          tags$span("− Counter-clockwise"),
          tags$span("+ Clockwise")
        ),
        actionButton(
          "rotate_polygon",
          "Rotate AOI",
          icon = icon("sync-alt"),
          class = "btn-info btn-sm"
        ),
        tags$div(
          class = "help-block",
          style = "margin:6px 0 0;font-size:12px;",
          "Rotation uses the AOI centre. Afterwards, use the map Edit tool to move vertices or drag the whole AOI, then Save."
        )
      ),
      tags$br(), tags$br(),

      # --- Flight Settings ---
      h5("Flight Settings"),
      radioButtons(
        "planning_basis",
        "Set mission by:",
        choices = c("Flight height" = "height", "Ground Sample Distance (GSD)" = "gsd"),
        selected = "gsd",
        inline = TRUE
      ),
      conditionalPanel(
        condition = "input.planning_basis === 'height'",
        committedNumericInput("altitude", "Flight Height Above Home Point (meters):", value = 37.5, min = 10, max = 120, step = 0.1)
      ),
      conditionalPanel(
        condition = "input.planning_basis === 'gsd'",
        committedNumericInput("target_gsd", "Target GSD (cm/pixel):", value = 1.00, min = 0.10, max = 5.00, step = 0.01)
      ),
      uiOutput("height_gsd_conversion_ui"),
      uiOutput("auto_speed_ui"),

      # --- Drone Model & Overlap Settings ---
      tags$hr(),
      h5("Drone & Overlap Settings"),
      selectInput(
        "aircraft_type",
        "Aircraft:",
          choices = c(
            "DJI Mavic 3E" = "mavic3e",
            "DJI Mavic 3M (RGB only)" = "mavic3m",
            "DJI Mavic 3M (RGB + multispectral)" = "mavic3m_ms",
            "DJI Matrice 4E" = "matrice4e"
          ),
        selected = "mavic3e"
      ),
      uiOutput("aircraft_camera_info"),
      p(tags$b("Survey:"), "Seagrass mapping (80% front / 80% side)"),
      sliderInput("front_overlap", "Front Overlap (%):", min = 0, max = 95, value = 80, step = 5),
      sliderInput("side_overlap", "Side Overlap (%):", min = 0, max = 95, value = 80, step = 5),

      # --- Transect Direction ---
      tags$hr(),
      sliderInput("transect_angle", "Transect Direction (degrees from North):", min = 0, max = 180, value = 0, step = 1),
      actionButton("calc_optimal_direction", "Calculate Optimal Direction", icon = icon("compass"), class = "btn-info"),
      tags$br(), tags$br(),
      selectInput(
        "polygon_alignment_axis",
        "Align flight lines with polygon:",
        choices = c(
          "Top/bottom edges (long sides)" = "long",
          "Side edges (short sides)" = "short"
        ),
        selected = "long"
      ),
      actionButton("align_polygon_edges", "Apply Polygon Alignment", icon = icon("arrows-alt"), class = "btn-info"),
      tags$br(), tags$br(),
      selectInput("start_corner", "Mission Start Point:",
        choices = c(
          "Top-Left (NW)" = "top_left",
          "Top-Right (NE)" = "top_right",
          "Bottom-Left (SW)" = "bottom_left",
          "Bottom-Right (SE)" = "bottom_right"
        ),
        selected = "top_right"
      ),

      # --- Route Limits ---
      tags$hr(),
      h5("Route Limits"),
      checkboxInput("exclude_land", "Exclude land (DEA land mask)", value = TRUE),
      helpText(
        "Removes land from the survey area. The mask follows the shoreline; in a",
        "spot check, intertidal flats stayed in the survey. Islands wholly inside",
        "the area are kept and flown over."
      ),
      checkboxInput(
        "avoid_no_fly_zones",
        "Keep the mission out of no-fly zones (CASA, DJI GEO and GBRMPA)",
        value = TRUE
      ),
      helpText(
        "Removes DJI GEO zones, CASA no-fly zones and GBRMPA drone exclusion",
        "areas from the survey area, with a 30 m margin. Caution zones are not removed.",
        "Where linked flight lines would cross land or a zone (a headland, bay or",
        "notch), the area is exported as one DJI waypoint mission of independent",
        "transects that detours around it; simple areas stay DJI mapping missions."
      ),

      # --- Display Options ---
      tags$hr(),
      checkboxInput("show_transects", "Show Flight Transects (with numbered ends)", value = TRUE),
      checkboxInput("show_photopoints", "Show Photo Points", value = FALSE),
      checkboxInput("show_footprints", "Show Photo Footprints", value = FALSE),

      # --- Action Buttons ---
      tags$hr(),
      actionButton("clear_polygon", "Clear Polygon", icon = icon("trash"), class = "btn-danger"),
      downloadButton("download_kmz", "Export Seagrass Mission KMZ", class = "btn-primary"),

      # --- Calculated Outputs ---
      tags$hr(),
      h4("Calculated Mission Metrics"),
      div(class = "well mission-metrics-panel", htmlOutput("mission_summary"))
    ),

    # --- Main Panel for the Map ---
    mainPanel(
      width = 8,
      leafletOutput("map", height = "calc(100vh - 80px)")
    )
  ))
)

# ==============================================================================
# Helper Functions for KMZ Export
# ==============================================================================

# Generate template.kml content
generate_template_kml <- function(poly_df, altitude, speed, front_overlap, side_overlap,
                                  transect_angle, aircraft_profile) {
  # Ensure polygon is closed
  if (!all(poly_df[1,] == poly_df[nrow(poly_df),])) {
    poly_df <- rbind(poly_df, poly_df[1,])
  }
  
  coords_str <- paste(apply(poly_df, 1, function(row) {
    paste(row[1], row[2], "0", sep = ",")
  }), collapse = "\n                ")
  
  timestamp_ms <- sprintf("%.0f", as.numeric(Sys.time()) * 1000)

  sprintf('<?xml version="1.0" encoding="UTF-8"?>
<kml xmlns="http://www.opengis.net/kml/2.2" xmlns:wpml="http://www.dji.com/wpmz/1.0.6">
  <Document>
    <wpml:author>Seagrass Mapping Flight Planner</wpml:author>
    <wpml:createTime>%s</wpml:createTime>
    <wpml:updateTime>%s</wpml:updateTime>
    <wpml:missionConfig>
      <wpml:flyToWaylineMode>safely</wpml:flyToWaylineMode>
      <wpml:finishAction>goHome</wpml:finishAction>
      <wpml:exitOnRCLost>goContinue</wpml:exitOnRCLost>
      <wpml:executeRCLostAction>goBack</wpml:executeRCLostAction>
      <wpml:takeOffSecurityHeight>20</wpml:takeOffSecurityHeight>
      <wpml:globalTransitionalSpeed>%.1f</wpml:globalTransitionalSpeed>
      <wpml:globalRTHHeight>100</wpml:globalRTHHeight>
      <wpml:droneInfo>
        <wpml:droneEnumValue>%d</wpml:droneEnumValue>
        <wpml:droneSubEnumValue>%d</wpml:droneSubEnumValue>
      </wpml:droneInfo>
      <wpml:waylineAvoidLimitAreaMode>0</wpml:waylineAvoidLimitAreaMode>
      <wpml:payloadInfo>
        <wpml:payloadEnumValue>%d</wpml:payloadEnumValue>
        <wpml:payloadSubEnumValue>%d</wpml:payloadSubEnumValue>
        <wpml:payloadPositionIndex>%d</wpml:payloadPositionIndex>
      </wpml:payloadInfo>
    </wpml:missionConfig>
    <Folder>
      <wpml:templateType>mapping2d</wpml:templateType>
      <wpml:templateId>0</wpml:templateId>
      <wpml:waylineCoordinateSysParam>
        <wpml:coordinateMode>WGS84</wpml:coordinateMode>
        <wpml:heightMode>relativeToStartPoint</wpml:heightMode>
        <wpml:globalShootHeight>%.6f</wpml:globalShootHeight>
        <wpml:surfaceFollowModeEnable>0</wpml:surfaceFollowModeEnable>
      </wpml:waylineCoordinateSysParam>
      <wpml:autoFlightSpeed>%.1f</wpml:autoFlightSpeed>
      <Placemark>
        <wpml:caliFlightEnable>0</wpml:caliFlightEnable>
        <wpml:elevationOptimizeEnable>0</wpml:elevationOptimizeEnable>
        <wpml:smartObliqueEnable>0</wpml:smartObliqueEnable>
        <wpml:quickOrthoMappingEnable>0</wpml:quickOrthoMappingEnable>
        <wpml:facadeWaylineEnable>0</wpml:facadeWaylineEnable>
        <wpml:isLookAtSceneSet>0</wpml:isLookAtSceneSet>
        <wpml:shootType>time</wpml:shootType>
        <wpml:direction>%d</wpml:direction>
        <wpml:margin>0</wpml:margin>
        <wpml:efficiencyFlightModeEnable>0</wpml:efficiencyFlightModeEnable>
        <wpml:doubleGridWaylineEnable>0</wpml:doubleGridWaylineEnable>
        <wpml:overlap>
          <wpml:orthoCameraOverlapH>%d</wpml:orthoCameraOverlapH>
          <wpml:orthoCameraOverlapW>%d</wpml:orthoCameraOverlapW>
          <wpml:inclinedCameraOverlapH>80</wpml:inclinedCameraOverlapH>
          <wpml:inclinedCameraOverlapW>70</wpml:inclinedCameraOverlapW>
        </wpml:overlap>
        <Polygon>
          <outerBoundaryIs>
            <LinearRing>
              <coordinates>
                %s
              </coordinates>
            </LinearRing>
          </outerBoundaryIs>
        </Polygon>
        <wpml:ellipsoidHeight>%.6f</wpml:ellipsoidHeight>
        <wpml:height>%.6f</wpml:height>
      </Placemark>
      <wpml:payloadParam>
        <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
        <wpml:focusMode>firstPoint</wpml:focusMode>
        <wpml:meteringMode>average</wpml:meteringMode>
        <wpml:returnMode>singleReturnStrongest</wpml:returnMode>
        <wpml:samplingRate>240000</wpml:samplingRate>
        <wpml:scanningMode>repetitive</wpml:scanningMode>
        <wpml:imageFormat>%s</wpml:imageFormat>
        <wpml:photoSize>default_l</wpml:photoSize>
      </wpml:payloadParam>
    </Folder>
  </Document>
</kml>',
    timestamp_ms,
    timestamp_ms,
    aircraft_profile$max_mapping_speed,
    aircraft_profile$drone_enum,
    aircraft_profile$drone_sub_enum,
    aircraft_profile$payload_enum,
    aircraft_profile$payload_sub_enum,
    aircraft_profile$payload_position,
    altitude,
    speed,
    as.integer(transect_angle),
    as.integer(front_overlap),
    as.integer(side_overlap),
    coords_str,
    altitude,
    altitude,
    if (is.null(aircraft_profile$lens_index)) "visable" else aircraft_profile$lens_index
  )
}

# Calculate optimal transect direction to minimize number of transects
calculate_optimal_direction <- function(poly_df) {
  if (is.null(poly_df) || nrow(poly_df) < 3) return(0)
  
  # Test angles from 0 to 180 degrees
  angles <- seq(0, 179, by = 1)
  widths <- numeric(length(angles))
  
  # For each angle, calculate the width of the bounding box perpendicular to transects
  for (i in seq_along(angles)) {
    angle_rad <- angles[i] * pi / 180
    
    # Rotate polygon coordinates
    cos_a <- cos(angle_rad)
    sin_a <- sin(angle_rad)
    
    rotated_x <- poly_df[, 1] * cos_a + poly_df[, 2] * sin_a
    rotated_y <- -poly_df[, 1] * sin_a + poly_df[, 2] * cos_a
    
    # Width perpendicular to transect direction (this is what we want to minimize)
    widths[i] <- diff(range(rotated_x))
  }
  
  # Find angle that gives minimum width (fewest transects)
  optimal_angle <- angles[which.min(widths)]
  
  return(optimal_angle)
}

# Fit a minimum rotated rectangle to a rectangle-like AOI and return the
# bearings of its long and short edges. Bearings are clockwise from north and
# normalized to the flight-planner's 0-179 degree range.
calculate_polygon_alignment <- function(poly_df) {
  if (is.null(poly_df) || nrow(poly_df) < 3) {
    stop("At least three polygon vertices are required.")
  }

  coordinate_names <- if (all(c("lng", "lat") %in% names(poly_df))) {
    c("lng", "lat")
  } else {
    names(poly_df)[1:2]
  }
  polygon_matrix <- as.matrix(poly_df[, coordinate_names, drop = FALSE])
  storage.mode(polygon_matrix) <- "double"
  if (!all(polygon_matrix[1, ] == polygon_matrix[nrow(polygon_matrix), ])) {
    polygon_matrix <- rbind(polygon_matrix, polygon_matrix[1, ])
  }

  polygon_ll <- sf::st_sfc(sf::st_polygon(list(polygon_matrix)), crs = 4326)
  center <- sf::st_coordinates(sf::st_centroid(polygon_ll))[1, ]
  utm_zone <- max(1, min(60, floor((center[["X"]] + 180) / 6) + 1))
  utm_epsg <- if (center[["Y"]] >= 0) 32600 + utm_zone else 32700 + utm_zone
  polygon_utm <- sf::st_transform(polygon_ll, utm_epsg)
  rectangle <- sf::st_minimum_rotated_rectangle(polygon_utm)
  rectangle_coords <- sf::st_coordinates(rectangle)[, c("X", "Y"), drop = FALSE]

  edge_vectors <- rectangle_coords[-1, , drop = FALSE] -
    rectangle_coords[-nrow(rectangle_coords), , drop = FALSE]
  edge_lengths <- sqrt(rowSums(edge_vectors^2))
  valid_edges <- which(edge_lengths > sqrt(.Machine$double.eps))
  if (length(valid_edges) < 2) stop("Could not determine polygon edge directions.")

  edge_bearing <- function(vector) {
    bearing <- (atan2(vector[[1]], vector[[2]]) * 180 / pi) %% 180
    if (abs(bearing - 180) < 1e-8 || abs(bearing) < 1e-8) 0 else bearing
  }
  long_index <- valid_edges[which.max(edge_lengths[valid_edges])]
  short_index <- valid_edges[which.min(edge_lengths[valid_edges])]

  c(
    long = edge_bearing(edge_vectors[long_index, ]),
    short = edge_bearing(edge_vectors[short_index, ])
  )
}

# Resize an AOI to a requested area using an inward (negative) or outward
# (positive) buffer in local UTM metres. For an inward buffer that splits a
# concave AOI, retain and solve against the largest resulting polygon because
# the flight planner supports one contiguous exterior ring.
resize_polygon_to_target_area <- function(poly_df, target_area_m2) {
  if (is.null(poly_df) || nrow(poly_df) < 3) {
    stop("Draw or import a polygon before resizing it.")
  }
  if (!is.numeric(target_area_m2) || length(target_area_m2) != 1 ||
      !is.finite(target_area_m2) || target_area_m2 <= 0) {
    stop("Target area must be a positive number.")
  }

  coordinate_names <- if (all(c("lng", "lat") %in% names(poly_df))) {
    c("lng", "lat")
  } else {
    names(poly_df)[1:2]
  }
  polygon_matrix <- as.matrix(poly_df[, coordinate_names, drop = FALSE])
  storage.mode(polygon_matrix) <- "double"
  if (!all(polygon_matrix[1, ] == polygon_matrix[nrow(polygon_matrix), ])) {
    polygon_matrix <- rbind(polygon_matrix, polygon_matrix[1, ])
  }

  mean_lon <- mean(polygon_matrix[, 1])
  mean_lat <- mean(polygon_matrix[, 2])
  utm_zone <- max(1, min(60, floor((mean_lon + 180) / 6) + 1))
  utm_epsg <- if (mean_lat >= 0) 32600 + utm_zone else 32700 + utm_zone
  polygon_ll <- sf::st_sfc(sf::st_polygon(list(polygon_matrix)), crs = 4326)
  polygon_utm <- sf::st_transform(sf::st_make_valid(polygon_ll), utm_epsg)

  largest_polygon <- function(geometry) {
    if (length(geometry) == 0 || all(sf::st_is_empty(geometry))) return(NULL)
    polygons <- suppressWarnings(sf::st_collection_extract(sf::st_make_valid(geometry), "POLYGON"))
    if (length(polygons) == 0 || all(sf::st_is_empty(polygons))) return(NULL)
    polygon_areas <- as.numeric(sf::st_area(polygons))
    polygons[which.max(polygon_areas)]
  }

  displayed_polygon_area <- function(geometry) {
    if (is.null(geometry)) return(0)
    geometry_ll <- sf::st_transform(geometry, 4326)
    coords <- sf::st_coordinates(geometry_ll)
    if ("L1" %in% colnames(coords)) {
      coords <- coords[coords[, "L1"] == 1, , drop = FALSE]
    }
    geosphere::areaPolygon(coords[, c("X", "Y"), drop = FALSE])
  }

  polygon_utm <- largest_polygon(polygon_utm)
  if (is.null(polygon_utm)) stop("The polygon geometry is invalid.")
  original_area_m2 <- displayed_polygon_area(polygon_utm)
  if (abs(original_area_m2 - target_area_m2) <= max(0.01, target_area_m2 * 1e-8)) {
    return(list(
      polygon = poly_df[, coordinate_names, drop = FALSE],
      buffer_m = 0,
      original_area_m2 = original_area_m2,
      achieved_area_m2 = original_area_m2
    ))
  }

  buffered_result <- function(distance_m) {
    geometry <- suppressWarnings(sf::st_buffer(
      polygon_utm,
      dist = distance_m,
      joinStyle = "MITRE",
      mitreLimit = 10
    ))
    geometry <- largest_polygon(geometry)
    list(
      geometry = geometry,
      area = displayed_polygon_area(geometry)
    )
  }

  initial_step <- max(1, sqrt(original_area_m2) / 20)
  if (target_area_m2 > original_area_m2) {
    lower <- 0
    upper <- initial_step
    for (iteration in seq_len(60)) {
      if (buffered_result(upper)$area >= target_area_m2) break
      upper <- upper * 2
    }
  } else {
    upper <- 0
    lower <- -initial_step
    for (iteration in seq_len(60)) {
      if (buffered_result(lower)$area <= target_area_m2) break
      lower <- lower * 2
    }
  }

  # Maintain area(lower) <= target <= area(upper).
  for (iteration in seq_len(60)) {
    midpoint <- (lower + upper) / 2
    if (buffered_result(midpoint)$area < target_area_m2) {
      lower <- midpoint
    } else {
      upper <- midpoint
    }
  }
  lower_result <- buffered_result(lower)
  upper_result <- buffered_result(upper)
  if (is.null(lower_result$geometry) ||
      abs(upper_result$area - target_area_m2) <= abs(lower_result$area - target_area_m2)) {
    selected_distance <- upper
    selected_result <- upper_result
  } else {
    selected_distance <- lower
    selected_result <- lower_result
  }
  if (is.null(selected_result$geometry)) stop("The requested inward buffer removes the entire polygon.")

  resized_ll <- sf::st_transform(selected_result$geometry, 4326)
  resized_coords <- sf::st_coordinates(resized_ll)
  if ("L1" %in% colnames(resized_coords)) {
    resized_coords <- resized_coords[resized_coords[, "L1"] == 1, , drop = FALSE]
  }
  resized_df <- data.frame(
    lng = as.numeric(resized_coords[, "X"]),
    lat = as.numeric(resized_coords[, "Y"])
  )
  if (nrow(resized_df) > 1 &&
      all(abs(resized_df[1, ] - resized_df[nrow(resized_df), ]) < 1e-10)) {
    resized_df <- resized_df[-nrow(resized_df), , drop = FALSE]
  }

  list(
    polygon = resized_df,
    buffer_m = selected_distance,
    original_area_m2 = original_area_m2,
    achieved_area_m2 = selected_result$area
  )
}

# Rotate an AOI around its area centroid in a local metre-based projection.
# Positive angles are clockwise to match bearings used elsewhere in the app.
rotate_polygon_about_center <- function(poly_df, angle_degrees) {
  if (is.null(poly_df) || nrow(poly_df) < 3) {
    stop("Draw or import a polygon before rotating it.")
  }
  if (!is.numeric(angle_degrees) || length(angle_degrees) != 1 ||
      !is.finite(angle_degrees)) {
    stop("Rotation angle must be a finite number.")
  }

  coordinate_names <- if (all(c("lng", "lat") %in% names(poly_df))) {
    c("lng", "lat")
  } else {
    names(poly_df)[1:2]
  }
  polygon_matrix <- as.matrix(poly_df[, coordinate_names, drop = FALSE])
  storage.mode(polygon_matrix) <- "double"
  if (!all(is.finite(polygon_matrix))) stop("Polygon coordinates must be finite.")
  if (!all(polygon_matrix[1, ] == polygon_matrix[nrow(polygon_matrix), ])) {
    polygon_matrix <- rbind(polygon_matrix, polygon_matrix[1, ])
  }

  normalized_angle <- angle_degrees %% 360
  if (abs(normalized_angle) < 1e-10) {
    return(data.frame(
      lng = as.numeric(polygon_matrix[-nrow(polygon_matrix), 1]),
      lat = as.numeric(polygon_matrix[-nrow(polygon_matrix), 2])
    ))
  }

  mean_lon <- mean(polygon_matrix[, 1])
  mean_lat <- mean(polygon_matrix[, 2])
  utm_zone <- max(1, min(60, floor((mean_lon + 180) / 6) + 1))
  utm_epsg <- if (mean_lat >= 0) 32600 + utm_zone else 32700 + utm_zone
  polygon_ll <- sf::st_sfc(sf::st_polygon(list(polygon_matrix)), crs = 4326)
  polygon_utm <- sf::st_transform(polygon_ll, utm_epsg)
  center <- sf::st_coordinates(sf::st_centroid(polygon_utm))[1, c("X", "Y")]
  coords_utm <- sf::st_coordinates(polygon_utm)[, c("X", "Y"), drop = FALSE]

  theta <- normalized_angle * pi / 180
  clockwise_rotation <- matrix(
    c(cos(theta), -sin(theta), sin(theta), cos(theta)),
    nrow = 2,
    byrow = TRUE
  )
  centered <- sweep(coords_utm, 2, center, "-")
  rotated_coords <- centered %*% clockwise_rotation
  rotated_coords <- sweep(rotated_coords, 2, center, "+")
  rotated_coords[nrow(rotated_coords), ] <- rotated_coords[1, ]

  rotated_utm <- sf::st_sfc(sf::st_polygon(list(rotated_coords)), crs = utm_epsg)
  rotated_ll <- sf::st_transform(rotated_utm, 4326)
  result_coords <- sf::st_coordinates(rotated_ll)[, c("X", "Y"), drop = FALSE]
  result_coords <- result_coords[-nrow(result_coords), , drop = FALSE]
  data.frame(
    lng = as.numeric(result_coords[, "X"]),
    lat = as.numeric(result_coords[, "Y"])
  )
}

# Reorder transects into a continuous boustrophedon route. Calculations are
# performed in local UTM metres: longitude/latitude sorting and latitude-only
# endpoint tests fail for oblique flight directions and create crossing links.
reorder_transects_by_start <- function(transects, start_corner, transect_angle = 0) {
  if (length(transects) == 0) return(transects)

  all_ll <- do.call(rbind, lapply(transects, function(t) t[, 1:2, drop = FALSE]))
  mean_lon <- mean(all_ll[, 1])
  mean_lat <- mean(all_ll[, 2])
  utm_zone <- max(1, min(60, floor((mean_lon + 180) / 6) + 1))
  utm_epsg <- if (mean_lat >= 0) 32600 + utm_zone else 32700 + utm_zone

  transect_lines <- sf::st_sfc(
    lapply(transects, function(t) {
      sf::st_linestring(as.matrix(t[, 1:2, drop = FALSE]))
    }),
    crs = 4326
  )
  transect_lines_utm <- sf::st_transform(transect_lines, utm_epsg)
  transects_utm <- lapply(seq_along(transect_lines_utm), function(i) {
    sf::st_coordinates(transect_lines_utm[i])[, 1:2, drop = FALSE]
  })

  theta <- transect_angle * pi / 180
  along_vector <- c(sin(theta), cos(theta))
  cross_vector <- c(-cos(theta), sin(theta))
  project_on <- function(coords, vector) as.vector(coords %*% vector)

  cross_positions <- vapply(
    transects_utm,
    function(t) mean(project_on(t, cross_vector)),
    numeric(1)
  )
  along_positions <- vapply(
    transects_utm,
    function(t) mean(project_on(t, along_vector)),
    numeric(1)
  )

  # MULTILINESTRING intersections from concave AOIs can create several
  # components on one grid line. Keep those components together.
  sorted_indices <- order(cross_positions)
  sorted_cross <- cross_positions[sorted_indices]
  group_number <- cumsum(c(TRUE, diff(sorted_cross) > 0.05))
  line_groups <- unname(split(sorted_indices, group_number))

  bounds <- apply(do.call(rbind, transects_utm), 2, range)
  start_corner <- if (start_corner %in% c(
    "top_left", "top_right", "bottom_left", "bottom_right"
  )) start_corner else "top_right"
  target_corner <- c(
    if (grepl("left$", start_corner)) bounds[1, 1] else bounds[2, 1],
    if (grepl("^top", start_corner)) bounds[2, 2] else bounds[1, 2]
  )
  distance_sq <- function(a, b) sum((a - b)^2)

  group_distance_to_corner <- function(indices) {
    endpoints <- do.call(rbind, lapply(indices, function(i) {
      t <- transects_utm[[i]]
      rbind(t[1, ], t[nrow(t), ])
    }))
    min(rowSums((endpoints - matrix(target_corner, nrow(endpoints), 2, byrow = TRUE))^2))
  }

  # Start at whichever cross-track edge is closest to the requested map corner.
  if (length(line_groups) > 1 &&
      group_distance_to_corner(line_groups[[length(line_groups)]]) <
        group_distance_to_corner(line_groups[[1]])) {
    line_groups <- rev(line_groups)
  }

  build_group_route <- function(indices, increasing) {
    indices <- indices[order(along_positions[indices], decreasing = !increasing)]
    lapply(indices, function(index) {
      coords <- transects_utm[[index]]
      endpoint_along <- project_on(coords[c(1, nrow(coords)), , drop = FALSE], along_vector)
      reverse_segment <- if (increasing) endpoint_along[1] > endpoint_along[2] else endpoint_along[1] < endpoint_along[2]
      list(index = index, reverse = reverse_segment)
    })
  }

  route_endpoint <- function(route, first = TRUE) {
    item <- route[[if (first) 1 else length(route)]]
    coords <- transects_utm[[item$index]]
    if (item$reverse) coords <- coords[nrow(coords):1, , drop = FALSE]
    coords[if (first) 1 else nrow(coords), ]
  }

  ordered_route <- list()
  previous_end <- NULL
  for (group_index in seq_along(line_groups)) {
    forward <- build_group_route(line_groups[[group_index]], TRUE)
    reverse <- build_group_route(line_groups[[group_index]], FALSE)
    target <- if (is.null(previous_end)) target_corner else previous_end
    chosen <- if (distance_sq(route_endpoint(forward), target) <=
                  distance_sq(route_endpoint(reverse), target)) forward else reverse
    ordered_route <- c(ordered_route, chosen)
    previous_end <- route_endpoint(chosen, first = FALSE)
  }

  lapply(ordered_route, function(item) {
    transect <- transects[[item$index]]
    if (item$reverse) transect[nrow(transect):1, , drop = FALSE] else transect
  })
}

# Generate waylines.wpml content
generate_waylines_wpml <- function(transects, altitude, speed, photo_interval,
                                   aircraft_profile) {
  lens_index <- if (is.null(aircraft_profile$lens_index)) "visable" else aircraft_profile$lens_index
  # Collect all waypoints from all transects
  waypoints <- list()
  waypoint_idx <- 0
  
  for (i in seq_along(transects)) {
    transect <- transects[[i]]
    n_points <- nrow(transect)
    
    for (j in 1:n_points) {
      waypoints[[length(waypoints) + 1]] <- list(
        index = waypoint_idx,
        lng = transect[j, 1],
        lat = transect[j, 2],
        is_first = (i == 1 && j == 1),
        is_last = (i == length(transects) && j == n_points),
        start_photo = (j == 1),
        stop_photo = (j == n_points)
      )
      waypoint_idx <- waypoint_idx + 1
    }
  }

  last_index <- length(waypoints) - 1
  waypoint_coords <- do.call(rbind, lapply(waypoints, function(wp) c(wp$lng, wp$lat)))
  segment_lengths <- if (nrow(waypoint_coords) > 1) {
    geosphere::distHaversine(waypoint_coords[-nrow(waypoint_coords), , drop = FALSE],
                             waypoint_coords[-1, , drop = FALSE])
  } else {
    numeric(0)
  }
  mission_distance <- sum(segment_lengths)
  # DJI Pilot includes an estimated duration that accounts for nominal flight
  # time plus waypoint/turn overhead. This is an estimate for preview metadata;
  # it does not control execution timing.
  # Pilot 2 preview duration includes speed-dependent acceleration and turn
  # overhead beyond distance/speed. This linear per-waypoint model is fitted
  # to the three supplied M3E Pilot 2 reference missions.
  turn_overhead_per_waypoint <- max(0, 0.21293162 * speed - 0.50566326)
  mission_duration <- mission_distance / speed +
    turn_overhead_per_waypoint * length(waypoints)

  # DJI requires each segment to be longer than the sum of the damping
  # distances at its endpoints. Limiting each interior point to 24% of both
  # adjacent segments keeps every pair below half of the segment length.
  for (i in seq_along(waypoints)) {
    if (i == 1 || i == length(waypoints)) {
      waypoints[[i]]$turn_mode <- "toPointAndStopWithDiscontinuityCurvature"
      waypoints[[i]]$turn_dist <- 0
    } else {
      damping <- min(10, 0.24 * segment_lengths[i - 1], 0.24 * segment_lengths[i])
      if (is.finite(damping) && damping > 0.01) {
        waypoints[[i]]$turn_mode <- "coordinateTurn"
        waypoints[[i]]$turn_dist <- damping
      } else {
        waypoints[[i]]$turn_mode <- "toPointAndStopWithDiscontinuityCurvature"
        waypoints[[i]]$turn_dist <- 0
      }
    }

    if (i < length(waypoints)) {
      waypoints[[i]]$heading_angle <- geosphere::bearing(
        waypoint_coords[i, ], waypoint_coords[i + 1, ]
      )
      waypoints[[i]]$heading_enabled <- 1
    } else {
      waypoints[[i]]$heading_angle <- 0
      waypoints[[i]]$heading_enabled <- 0
    }
  }
  
  # Generate waypoint XML strings
  waypoint_xmls <- sapply(waypoints, function(wp) {
    actions <- ""
    
    # First waypoint: setup actions
    if (wp$is_first) {
      actions <- sprintf('
        <wpml:actionGroup>
          <wpml:actionGroupId>0</wpml:actionGroupId>
          <wpml:actionGroupStartIndex>%d</wpml:actionGroupStartIndex>
          <wpml:actionGroupEndIndex>%d</wpml:actionGroupEndIndex>
          <wpml:actionGroupMode>sequence</wpml:actionGroupMode>
          <wpml:actionTrigger>
            <wpml:actionTriggerType>betweenAdjacentPoints</wpml:actionTriggerType>
          </wpml:actionTrigger>
          <wpml:action>
            <wpml:actionId>0</wpml:actionId>
            <wpml:actionActuatorFunc>gimbalRotate</wpml:actionActuatorFunc>
            <wpml:actionActuatorFuncParam>
              <wpml:gimbalHeadingYawBase>aircraft</wpml:gimbalHeadingYawBase>
              <wpml:gimbalRotateMode>absoluteAngle</wpml:gimbalRotateMode>
              <wpml:gimbalPitchRotateEnable>1</wpml:gimbalPitchRotateEnable>
              <wpml:gimbalPitchRotateAngle>-90</wpml:gimbalPitchRotateAngle>
              <wpml:gimbalRollRotateEnable>0</wpml:gimbalRollRotateEnable>
              <wpml:gimbalRollRotateAngle>0</wpml:gimbalRollRotateAngle>
              <wpml:gimbalYawRotateEnable>0</wpml:gimbalYawRotateEnable>
              <wpml:gimbalYawRotateAngle>0</wpml:gimbalYawRotateAngle>
              <wpml:gimbalRotateTimeEnable>0</wpml:gimbalRotateTimeEnable>
              <wpml:gimbalRotateTime>10</wpml:gimbalRotateTime>
              <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
            </wpml:actionActuatorFuncParam>
          </wpml:action>
          <wpml:action>
            <wpml:actionId>1</wpml:actionId>
            <wpml:actionActuatorFunc>startTimeLapse</wpml:actionActuatorFunc>
            <wpml:actionActuatorFuncParam>
              <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
              <wpml:useGlobalPayloadLensIndex>0</wpml:useGlobalPayloadLensIndex>
              <wpml:payloadLensIndex>%s</wpml:payloadLensIndex>
              <wpml:minShootInterval>%.6f</wpml:minShootInterval>
            </wpml:actionActuatorFuncParam>
          </wpml:action>
        </wpml:actionGroup>
        <wpml:actionGroup>
          <wpml:actionGroupId>1</wpml:actionGroupId>
          <wpml:actionGroupStartIndex>%d</wpml:actionGroupStartIndex>
          <wpml:actionGroupEndIndex>%d</wpml:actionGroupEndIndex>
          <wpml:actionGroupMode>sequence</wpml:actionGroupMode>
          <wpml:actionTrigger>
            <wpml:actionTriggerType>multipleTiming</wpml:actionTriggerType>
            <wpml:actionTriggerParam>2</wpml:actionTriggerParam>
          </wpml:actionTrigger>
          <wpml:action>
            <wpml:actionId>0</wpml:actionId>
            <wpml:actionActuatorFunc>gimbalRotate</wpml:actionActuatorFunc>
            <wpml:actionActuatorFuncParam>
              <wpml:gimbalHeadingYawBase>aircraft</wpml:gimbalHeadingYawBase>
              <wpml:gimbalRotateMode>absoluteAngle</wpml:gimbalRotateMode>
              <wpml:gimbalPitchRotateEnable>1</wpml:gimbalPitchRotateEnable>
              <wpml:gimbalPitchRotateAngle>-90</wpml:gimbalPitchRotateAngle>
              <wpml:gimbalRollRotateEnable>0</wpml:gimbalRollRotateEnable>
              <wpml:gimbalRollRotateAngle>0</wpml:gimbalRollRotateAngle>
              <wpml:gimbalYawRotateEnable>0</wpml:gimbalYawRotateEnable>
              <wpml:gimbalYawRotateAngle>0</wpml:gimbalYawRotateAngle>
              <wpml:gimbalRotateTimeEnable>0</wpml:gimbalRotateTimeEnable>
              <wpml:gimbalRotateTime>10</wpml:gimbalRotateTime>
              <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
            </wpml:actionActuatorFuncParam>
          </wpml:action>
        </wpml:actionGroup>', wp$index, last_index, lens_index, photo_interval, wp$index, last_index)
    }
    
    # Last waypoint: stop photo action
    if (wp$is_last) {
      actions <- sprintf('
        <wpml:actionGroup>
          <wpml:actionGroupId>2</wpml:actionGroupId>
          <wpml:actionGroupStartIndex>%d</wpml:actionGroupStartIndex>
          <wpml:actionGroupEndIndex>%d</wpml:actionGroupEndIndex>
          <wpml:actionGroupMode>sequence</wpml:actionGroupMode>
          <wpml:actionTrigger>
            <wpml:actionTriggerType>reachPoint</wpml:actionTriggerType>
          </wpml:actionTrigger>
          <wpml:action>
            <wpml:actionId>0</wpml:actionId>
            <wpml:actionActuatorFunc>stopTimeLapse</wpml:actionActuatorFunc>
            <wpml:actionActuatorFuncParam>
              <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
              <wpml:payloadLensIndex>%s</wpml:payloadLensIndex>
            </wpml:actionActuatorFuncParam>
          </wpml:action>
        </wpml:actionGroup>', wp$index, wp$index, lens_index)
    }
    
    sprintf('      <Placemark>
        <Point>
          <coordinates>
            %.10f,%.10f
          </coordinates>
        </Point>
        <wpml:index>%d</wpml:index>
        <wpml:executeHeight>%.6f</wpml:executeHeight>
        <wpml:waypointSpeed>%.1f</wpml:waypointSpeed>
        <wpml:waypointHeadingParam>
          <wpml:waypointHeadingMode>followWayline</wpml:waypointHeadingMode>
          <wpml:waypointHeadingAngle>%.6f</wpml:waypointHeadingAngle>
          <wpml:waypointPoiPoint>0.000000,0.000000,0.000000</wpml:waypointPoiPoint>
          <wpml:waypointHeadingAngleEnable>%d</wpml:waypointHeadingAngleEnable>
          <wpml:waypointHeadingPathMode>followBadArc</wpml:waypointHeadingPathMode>
          <wpml:waypointHeadingPoiIndex>0</wpml:waypointHeadingPoiIndex>
        </wpml:waypointHeadingParam>
        <wpml:waypointTurnParam>
          <wpml:waypointTurnMode>%s</wpml:waypointTurnMode>
          <wpml:waypointTurnDampingDist>%.6f</wpml:waypointTurnDampingDist>
        </wpml:waypointTurnParam>
        <wpml:useStraightLine>1</wpml:useStraightLine>%s
        <wpml:waypointGimbalHeadingParam>
          <wpml:waypointGimbalPitchAngle>0</wpml:waypointGimbalPitchAngle>
          <wpml:waypointGimbalYawAngle>0</wpml:waypointGimbalYawAngle>
        </wpml:waypointGimbalHeadingParam>
        <wpml:isRisky>0</wpml:isRisky>
        <wpml:waypointWorkType>0</wpml:waypointWorkType>
      </Placemark>',
      wp$lng, wp$lat, wp$index, altitude, speed,
      wp$heading_angle, wp$heading_enabled,
      wp$turn_mode, wp$turn_dist, actions)
  })
  
  waypoints_str <- paste(waypoint_xmls, collapse = "\n")
  
  sprintf('<?xml version="1.0" encoding="UTF-8"?>
<kml xmlns="http://www.opengis.net/kml/2.2" xmlns:wpml="http://www.dji.com/wpmz/1.0.6">
  <Document>
    <wpml:missionConfig>
      <wpml:flyToWaylineMode>safely</wpml:flyToWaylineMode>
      <wpml:finishAction>goHome</wpml:finishAction>
      <wpml:exitOnRCLost>goContinue</wpml:exitOnRCLost>
      <wpml:executeRCLostAction>goBack</wpml:executeRCLostAction>
      <wpml:takeOffSecurityHeight>20</wpml:takeOffSecurityHeight>
      <wpml:globalTransitionalSpeed>%.1f</wpml:globalTransitionalSpeed>
      <wpml:globalRTHHeight>100</wpml:globalRTHHeight>
      <wpml:droneInfo>
        <wpml:droneEnumValue>%d</wpml:droneEnumValue>
        <wpml:droneSubEnumValue>%d</wpml:droneSubEnumValue>
      </wpml:droneInfo>
      <wpml:waylineAvoidLimitAreaMode>0</wpml:waylineAvoidLimitAreaMode>
      <wpml:payloadInfo>
        <wpml:payloadEnumValue>%d</wpml:payloadEnumValue>
        <wpml:payloadSubEnumValue>%d</wpml:payloadSubEnumValue>
        <wpml:payloadPositionIndex>%d</wpml:payloadPositionIndex>
      </wpml:payloadInfo>
    </wpml:missionConfig>
    <Folder>
      <wpml:templateId>0</wpml:templateId>
      <wpml:executeHeightMode>relativeToStartPoint</wpml:executeHeightMode>
      <wpml:waylineId>0</wpml:waylineId>
      <wpml:distance>%.6f</wpml:distance>
      <wpml:duration>%.6f</wpml:duration>
      <wpml:autoFlightSpeed>%.1f</wpml:autoFlightSpeed>
      <wpml:startActionGroup>
        <wpml:action>
          <wpml:actionId>0</wpml:actionId>
          <wpml:actionActuatorFunc>gimbalRotate</wpml:actionActuatorFunc>
          <wpml:actionActuatorFuncParam>
            <wpml:gimbalHeadingYawBase>aircraft</wpml:gimbalHeadingYawBase>
            <wpml:gimbalRotateMode>absoluteAngle</wpml:gimbalRotateMode>
            <wpml:gimbalPitchRotateEnable>1</wpml:gimbalPitchRotateEnable>
            <wpml:gimbalPitchRotateAngle>-90</wpml:gimbalPitchRotateAngle>
            <wpml:gimbalRollRotateEnable>0</wpml:gimbalRollRotateEnable>
            <wpml:gimbalRollRotateAngle>0</wpml:gimbalRollRotateAngle>
            <wpml:gimbalYawRotateEnable>1</wpml:gimbalYawRotateEnable>
            <wpml:gimbalYawRotateAngle>0</wpml:gimbalYawRotateAngle>
            <wpml:gimbalRotateTimeEnable>0</wpml:gimbalRotateTimeEnable>
            <wpml:gimbalRotateTime>10</wpml:gimbalRotateTime>
            <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
          </wpml:actionActuatorFuncParam>
        </wpml:action>
        <wpml:action>
          <wpml:actionId>1</wpml:actionId>
          <wpml:actionActuatorFunc>hover</wpml:actionActuatorFunc>
          <wpml:actionActuatorFuncParam>
            <wpml:hoverTime>0.5</wpml:hoverTime>
          </wpml:actionActuatorFuncParam>
        </wpml:action>
        <wpml:action>
          <wpml:actionId>2</wpml:actionId>
          <wpml:actionActuatorFunc>setFocusType</wpml:actionActuatorFunc>
          <wpml:actionActuatorFuncParam>
            <wpml:cameraFocusType>manual</wpml:cameraFocusType>
            <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
          </wpml:actionActuatorFuncParam>
        </wpml:action>
        <wpml:action>
          <wpml:actionId>3</wpml:actionId>
          <wpml:actionActuatorFunc>focus</wpml:actionActuatorFunc>
          <wpml:actionActuatorFuncParam>
            <wpml:focusX>0</wpml:focusX>
            <wpml:focusY>0</wpml:focusY>
            <wpml:focusRegionWidth>0</wpml:focusRegionWidth>
            <wpml:focusRegionHeight>0</wpml:focusRegionHeight>
            <wpml:isPointFocus>0</wpml:isPointFocus>
            <wpml:isInfiniteFocus>1</wpml:isInfiniteFocus>
            <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
            <wpml:isCalibrationFocus>0</wpml:isCalibrationFocus>
          </wpml:actionActuatorFuncParam>
        </wpml:action>
        <wpml:action>
          <wpml:actionId>4</wpml:actionId>
          <wpml:actionActuatorFunc>hover</wpml:actionActuatorFunc>
          <wpml:actionActuatorFuncParam>
            <wpml:hoverTime>1</wpml:hoverTime>
          </wpml:actionActuatorFuncParam>
        </wpml:action>
      </wpml:startActionGroup>
      <wpml:realTimeFollowSurfaceByFov>0</wpml:realTimeFollowSurfaceByFov>
%s
    </Folder>
  </Document>
</kml>',
    aircraft_profile$max_mapping_speed,
    aircraft_profile$drone_enum,
    aircraft_profile$drone_sub_enum,
    aircraft_profile$payload_enum,
    aircraft_profile$payload_sub_enum,
    aircraft_profile$payload_position,
    mission_distance, mission_duration, speed, waypoints_str
  )
}

# ==============================================================================
# Server Logic
# ==============================================================================
server <- function(input, output, session) {
  # Mission height is interpreted relative to the home/takeoff point, matching
  # the exported WPML height mode. Aircraft selection drives camera geometry,
  # photo interval, maximum mapping speed, and DJI product identifiers.
  assumed_battery_minutes <- 25
  aircraft_profile <- reactive({
    key <- if (is.null(input$aircraft_type)) "mavic3e" else input$aircraft_type
    profile <- mapping_aircraft_profiles[[key]]
    validate(need(!is.null(profile), "Select a supported aircraft."))
    profile
  })

  camera_params <- reactive(aircraft_profile())

  # Convert between height above home and GSD using the selected RGB wide
  # camera. The ratio is mapping footprint width divided by flight height.
  height_to_gsd_cm <- function(altitude_m) {
    cam <- aircraft_profile()
    cam$gsd_width_ratio * altitude_m / cam$image_width * 100
  }

  gsd_cm_to_height <- function(gsd_cm) {
    cam <- aircraft_profile()
    gsd_cm * cam$image_width / (cam$gsd_width_ratio * 100)
  }

  mission_altitude <- reactive({
    planning_basis <- if (is.null(input$planning_basis)) "height" else input$planning_basis
    if (identical(planning_basis, "gsd")) {
      req(input$target_gsd)
      altitude_m <- gsd_cm_to_height(input$target_gsd)
    } else {
      req(input$altitude)
      altitude_m <- input$altitude
    }
    max(10, min(120, altitude_m))
  })

  mission_gsd_cm <- reactive(height_to_gsd_cm(mission_altitude()))

  # Fastest speed that preserves forward overlap at the selected camera's
  # minimum photo interval. Round down to 0.1 m/s so the interval remains safe.
  mission_speed <- reactive({
    req(input$front_overlap)
    cam <- aircraft_profile()
    footprint_height_m <- cam$footprint_height_ratio * mission_altitude()
    effective_height_m <- footprint_height_m * (1 - input$front_overlap / 100)
    raw_speed <- min(cam$max_mapping_speed, effective_height_m / cam$min_photo_interval)
    max(0.1, floor(raw_speed * 10) / 10)
  })

  output$aircraft_camera_info <- renderUI({
    cam <- aircraft_profile()
    tags$div(
      class = "help-block",
      tags$b(cam$label), tags$br(),
      cam$camera_note,
      sprintf("; minimum interval %.1f s", cam$min_photo_interval),
      if (!is.null(cam$ms_image_width)) tags$span(
        tags$br(),
        sprintf(
          "RGB GSD %.2f cm/px; multispectral GSD %.2f cm/px at %.1f m.",
          mission_gsd_cm(),
          cam$footprint_width_ratio * mission_altitude() / cam$ms_image_width * 100,
          mission_altitude()
        )
      )
    )
  })
  
  # --- Enable/disable mission controls based on polygon existence ---
  observe({
    poly_df <- drawn_polygon()
    
    if (is.null(poly_df) || nrow(poly_df) < 3) {
      shinyjs::disable("download_kmz")
      shinyjs::disable("resize_polygon_area")
    } else {
      shinyjs::enable("download_kmz")
      shinyjs::enable("resize_polygon_area")
    }
  })
  
  # Enforce numeric limits only after the user commits the edit. Clamping every
  # input event replaces valid partial decimals (for example, the leading 0 in
  # 0.75) before the user can finish typing.
  observeEvent(input$altitude_committed, {
    if (!is.null(input$altitude)) {
      if (input$altitude < 10) {
        updateNumericInput(session, "altitude", value = 10)
      } else if (input$altitude > 120) {
        updateNumericInput(session, "altitude", value = 120)
      }
    }
  }, ignoreInit = TRUE)

  # Keep GSD-derived missions within the same 10-120 m height envelope.
  observeEvent(input$target_gsd_committed, {
    if (!is.null(input$target_gsd)) {
      min_gsd <- height_to_gsd_cm(10)
      max_gsd <- height_to_gsd_cm(120)
      if (input$target_gsd < min_gsd) {
        updateNumericInput(session, "target_gsd", value = round(min_gsd, 2))
      } else if (input$target_gsd > max_gsd) {
        updateNumericInput(session, "target_gsd", value = round(max_gsd, 2))
      }
    }
  }, ignoreInit = TRUE)

  # Keep the height control synchronized with the selected camera while GSD is
  # the planning basis, so switching back to height preserves the same scale.
  observeEvent(list(input$aircraft_type, input$target_gsd), {
    if (identical(input$planning_basis, "gsd") && !is.null(input$target_gsd)) {
      updateNumericInput(
        session, "altitude",
        value = round(gsd_cm_to_height(input$target_gsd), 1)
      )
    }
  }, ignoreInit = FALSE)

  # --- Calculate required interval between photos (seconds) ---
  required_photo_interval <- reactive({
    cam <- camera_params()
    speed <- mission_speed()
    footprint_height_m <- cam$footprint_height_ratio * mission_altitude()
    # Effective distance between photos (meters)
    effective_height_m <- footprint_height_m * (1 - input$front_overlap / 100)
    # Interval = effective_height_m / speed
    if (speed > 0) effective_height_m / speed else Inf
  })

  output$height_gsd_conversion_ui <- renderUI({
    if (identical(input$planning_basis, "gsd")) {
      tags$div(
        style = "margin-bottom:6px; color:#555;",
        sprintf("Equivalent flight height above home: %.1f m", mission_altitude())
      )
    } else {
      tags$div(
        style = "margin-bottom:6px; color:#555;",
        sprintf("Estimated GSD: %.2f cm/pixel", mission_gsd_cm())
      )
    }
  })

  output$auto_speed_ui <- renderUI({
    tags$div(
      style = "margin-bottom:10px; color:#0072B2; font-weight:bold;",
      sprintf("Automatic maximum mission speed: %.1f m/s", mission_speed())
    )
  })

  # --- KML Import Support ---
  # Add sf for KML reading
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("Please install the 'sf' package for KML import: install.packages('sf')")
  }


  # --- Reactive Value to Store Drawn Polygon ---
  drawn_polygon <- reactiveVal(NULL)
  # Integration hook: this is deliberately separate from the download control so
  # an embedding app can require a successful KMZ export before handing the AOI
  # to the spot-check planner.
  kmz_exported <- reactiveVal(FALSE)

  # Convert the editable Leaflet coordinates into the WGS84 sf object used by
  # the integrated handoff. The standalone planner continues to use its
  # data-frame representation internally.
  handoff_aoi_wgs84 <- reactive({
    poly_df <- drawn_polygon()
    if (is.null(poly_df) || nrow(poly_df) < 3 ||
        !all(c("lng", "lat") %in% names(poly_df))) {
      return(NULL)
    }

    coordinates <- as.matrix(poly_df[, c("lng", "lat")])
    storage.mode(coordinates) <- "double"
    if (any(!is.finite(coordinates))) return(NULL)
    if (!identical(coordinates[1, ], coordinates[nrow(coordinates), ])) {
      coordinates <- rbind(coordinates, coordinates[1, ])
    }

    sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(coordinates)), crs = 4326))
  })

  handoff_export_ready <- reactive({
    !is.null(handoff_aoi_wgs84()) &&
      !is.null(input$front_overlap) && !is.null(input$side_overlap) &&
      !is.null(mission_altitude()) && !is.null(mission_speed())
  })

  handoff_mission_summary <- reactive({
    aoi <- handoff_aoi_wgs84()
    if (is.null(aoi)) return(NULL)

    list(
      # Stage 2 only needs DJI identifiers, so capture variants of one
      # aircraft hand off as that aircraft's spot-check profile.
      aircraft = if (is.null(aircraft_profile()$handoff_key)) {
        input$aircraft_type
      } else {
        aircraft_profile()$handoff_key
      },
      aircraft_label = aircraft_profile()$label,
      altitude_m = mission_altitude(),
      gsd_cm = mission_gsd_cm(),
      speed_m_s = mission_speed(),
      front_overlap_pct = input$front_overlap,
      side_overlap_pct = input$side_overlap,
      transect_angle_deg = if (is.null(input$transect_angle)) 0 else input$transect_angle,
      start_corner = if (is.null(input$start_corner)) "top_left" else input$start_corner,
      aoi_area_m2 = as.numeric(sf::st_area(sf::st_transform(aoi, 6933)))
    )
  })

  # Any change that can alter the exported mission invalidates the handoff.
  observeEvent(list(
    drawn_polygon(), input$aircraft_type, input$planning_basis,
    input$altitude, input$target_gsd,
    input$front_overlap, input$side_overlap, input$transect_angle,
    input$start_corner, input$exclude_land, input$avoid_no_fly_zones
  ), {
    kmz_exported(FALSE)
  }, ignoreInit = TRUE)

  # --- Land and no-fly restrictions ---
  # Zones with a lower limit (the 300 ft outer approach paths) apply only above
  # it. Track which limits apply so the survey area is recomputed only when the
  # flight height crosses one, not on every height change.
  zone_limits_key <- reactiveVal(NULL)
  observe({
    zone_limits_key(zone_limits_key_for(restriction_data$airspace, mission_altitude()))
  })

  # Survey area after removing land and no-fly zones (lon/lat polygons). The
  # DJI mapping2d template carries one outer ring, so land holes are filled
  # (islands are flown over) and no-fly holes are split out below.
  # Small per-session cache keyed by a hash of every input that changes the
  # result, so a repeated setting (or a display-only change) skips the
  # clipping and line generation.
  plan_cache <- new.env(parent = emptyenv())
  cached <- function(kind, key_parts, compute) {
    key <- paste0(kind, ":", rlang::hash(key_parts))
    if (exists(key, envir = plan_cache, inherits = FALSE)) return(get(key, envir = plan_cache))
    value <- compute()
    if (length(ls(plan_cache)) > 60) rm(list = ls(plan_cache), envir = plan_cache)
    assign(key, value, envir = plan_cache)
    value
  }

  restricted_area <- reactive({
    poly_df <- drawn_polygon()
    req(!is.null(poly_df), nrow(poly_df) >= 3, !is.null(zone_limits_key()))
    coordinates <- as.matrix(poly_df[, c("lng", "lat")])
    if (!identical(coordinates[1, ], coordinates[nrow(coordinates), ])) {
      coordinates <- rbind(coordinates, coordinates[1, ])
    }
    exclude_land <- isTRUE(input$exclude_land)
    avoid_zones <- isTRUE(input$avoid_no_fly_zones)
    altitude <- isolate(mission_altitude())
    # Depend on zone_limits_key() for invalidation, but key the cache on the
    # limits at the altitude actually used, so the two can never disagree.
    zone_limits_key()
    zone_key <- zone_limits_key_for(restriction_data$airspace, altitude)
    cached("area", list(coordinates, exclude_land, avoid_zones, zone_key), function() {
      aoi <- sf::st_sfc(sf::st_polygon(list(coordinates)), crs = 4326)
      restricted_survey_area(
        aoi, restriction_data,
        exclude_land = exclude_land, avoid_zones = avoid_zones,
        altitude_m = altitude, fill_land_holes = TRUE
      )
    })
  })

  # Survey polygons, one per mission. Unchanged AOIs keep their exact vertices.
  mission_polygons <- reactive({
    poly_df <- drawn_polygon()
    req(!is.null(poly_df), nrow(poly_df) >= 3)
    restricted <- restricted_area()
    if (!isTRUE(restricted$info$changed)) return(list(poly_df[, c("lng", "lat")]))
    if (!length(restricted$area_local)) return(list())
    angle <- if (is.null(input$transect_angle)) 0 else input$transect_angle
    pieces <- split_polygon_holes(restricted$area_local, angle)
    # Coast cut from the raster-derived mask has many small steps. Shrink by
    # 3 m before simplifying with a 3 m tolerance, so no simplified edge can
    # move back over land or towards a zone.
    pieces <- restriction_polygons(sf::st_buffer(pieces, -3))
    pieces <- sf::st_simplify(pieces, preserveTopology = TRUE, dTolerance = 3)
    pieces <- pieces[!sf::st_is_empty(pieces) & as.numeric(sf::st_area(pieces)) >= 25]
    pieces <- sf::st_transform(pieces, 4326)
    lapply(seq_along(pieces), function(i) {
      ring <- sf::st_coordinates(pieces[i])
      ring <- ring[ring[, "L1"] == 1, c("X", "Y"), drop = FALSE]
      data.frame(lng = ring[-nrow(ring), 1], lat = ring[-nrow(ring), 2])
    })
  })

  # Transects and photo points per mission, ordered for flight, plus the
  # advisory airspace check of the whole plan.
  mission_plan <- reactive({
    req(input$front_overlap, input$side_overlap)
    poly_df <- drawn_polygon()
    req(!is.null(poly_df), nrow(poly_df) >= 3)
    altitude <- mission_altitude()
    cam <- camera_params()
    angle <- if (is.null(input$transect_angle)) 0 else input$transect_angle
    start_corner <- if (is.null(input$start_corner)) "top_left" else input$start_corner
    front_overlap <- input$front_overlap
    side_overlap <- input$side_overlap
    plan_key <- list(poly_df, altitude, front_overlap, side_overlap, cam, angle, start_corner,
                     isTRUE(input$exclude_land), isTRUE(input$avoid_no_fly_zones),
                     zone_limits_key_for(restriction_data$airspace, altitude))
    cached("plan", plan_key, function() build_mission_plan(
      poly_df, altitude, front_overlap, side_overlap, cam, angle, start_corner))
  })

  build_mission_plan <- function(poly_df, altitude, front_overlap, side_overlap, cam, angle,
                                 start_corner) {
    build_part <- function(part_df) {
      res <- cached("lines", list(part_df, altitude, front_overlap, side_overlap, cam, angle),
                    function() generate_transects_and_photopoints(
                      part_df, altitude, front_overlap, side_overlap, cam, angle))
      if (!length(res$transects)) return(list(poly_df = part_df, transects = list()))
      list(
        poly_df = part_df,
        transects = reorder_transects_by_start(res$transects, start_corner, angle),
        photo_points = res$photo_points
      )
    }
    polygons <- mission_polygons()
    parts <- lapply(polygons, build_part)
    has_lines <- vapply(parts, function(p) length(p$transects) > 0, TRUE)
    dropped_parts <- sum(!has_lines)
    parts <- parts[has_lines]
    for (k in seq_along(parts)) parts[[k]]$mode <- "mapping"
    restricted <- restricted_area()
    crs <- restricted$crs

    # Complex areas: a DJI mapping mission joins its lines with straight legs,
    # which here would cross land or a no-fly zone (a concave coast, or a
    # notch cut by a zone), or the area comes in several pieces. Such areas
    # are flown as ONE waypoint mission of independent transects instead: the
    # line pieces are flown block by block and any remaining leg detours
    # round the obstacle (route_around_zones, as in the Megafauna planner).
    obstacles <- NULL
    if (length(parts)) {
      obstacles <- route_obstacles(
        restriction_data, c(min(poly_df$lng), min(poly_df$lat), max(poly_df$lng), max(poly_df$lat)),
        crs, altitude,
        avoid_zones = isTRUE(restricted$info$zones_enabled),
        exclude_land = isTRUE(restricted$info$land_enabled)
      )
    }
    legs_cross <- !is.null(obstacles) && any(vapply(parts, function(p) {
      !is.null(first_crossing_leg_point(p$transects, obstacles$core, crs))
    }, TRUE))
    mode <- if (length(parts) && (legs_cross || length(parts) > 1)) "waypoint" else "mapping"
    routing <- NULL
    if (identical(mode, "waypoint")) {
      all_lines <- unlist(lapply(parts, `[[`, "transects"), recursive = FALSE)
      all_photos <- unlist(lapply(parts, `[[`, "photo_points"), recursive = FALSE)
      ordered <- reorder_transects_by_start(all_lines, start_corner, angle)
      routed <- if (is.null(obstacles)) ordered else route_around_zones(obstacles$layer, ordered, altitude)
      routing <- attr(routed, "airspace_route") %||%
        list(blocks = 1L, detours = 0L, detour_m = 0, missions = 1L, mission = rep(1L, length(routed)))
      if (length(routing$mission) != length(routed)) routing$mission <- rep(1L, length(routed))
      attr(routed, "airspace_route") <- NULL
      parts <- lapply(split(seq_along(routed), routing$mission), function(ix) {
        list(poly_df = NULL, transects = routed[ix], photo_points = list(), mode = "waypoint")
      })
      parts <- unname(parts)
      parts[[1]]$photo_points <- all_photos
    }

    route <- unlist(lapply(parts, `[[`, "transects"), recursive = FALSE)
    if (is.null(route)) route <- list()
    # Separate missions are separate flights: no leg joins them.
    mission_of <- rep(seq_along(parts), vapply(parts, function(p) length(p$transects), 0L))
    attr(route, "airspace_route") <- list(mission = mission_of)
    # Metres of the flown route (detours included) still inside an obstacle.
    unresolved_m <- if (is.null(obstacles)) 0 else route_metres_inside(route, obstacles$core, crs, mission_of)
    airspace <- safe_check_airspace(
      restriction_data$airspace, as.matrix(poly_df[, c("lng", "lat")]), route, altitude,
      include_aoi = !(isTRUE(restricted$info$zones_enabled) && length(route) > 0)
    )
    list(
      parts = parts,
      outlines = polygons,
      mode = mode,
      routing = routing,
      restriction = restricted$info,
      dropped_parts = dropped_parts,
      unresolved_m = unresolved_m,
      unresolved_parts = as.integer(unresolved_m > 1),
      airspace = airspace,
      area_m2 = if (isTRUE(restricted$info$changed)) restricted$info$remaining_m2 else NULL
    )
  }

  # Keep the AOI appearance identical whether it is drawn, imported, resized,
  # vertex-edited, or moved. These options are also used by Leaflet.Draw so a
  # saved edit returns to the same blue, 25%-opacity style.
  aoi_color <- "#3388ff"
  aoi_fill_opacity <- 0.25
  aoi_polygon_options <- function() {
    leaflet.extras::drawPolygonOptions(
      showArea = TRUE,
      repeatMode = FALSE,
      shapeOptions = leaflet.extras::drawShapeOptions(
        color = aoi_color,
        weight = 2,
        opacity = 1,
        fill = TRUE,
        fillColor = aoi_color,
        fillOpacity = aoi_fill_opacity
      )
    )
  }
  aoi_edit_options <- function() {
    leaflet.extras::editToolbarOptions(
      selectedPathOptions = leaflet.extras::selectedPathOptions(
        weight = 2,
        color = aoi_color,
        fill = TRUE,
        fillColor = aoi_color,
        fillOpacity = aoi_fill_opacity,
        maintainColor = TRUE
      )
    )
  }
  aoi_replace_state <- new.env(parent = emptyenv())
  aoi_replace_state$generation <- 0L

  # --- Observer for KML File Import ---
  observeEvent(input$kml_file, {
    req(input$kml_file)
    kml_path <- input$kml_file$datapath
    # Read KML using sf
    kml_sf <- tryCatch({
      sf::st_read(kml_path, quiet = TRUE)
    }, error = function(e) {
      showNotification("Error reading KML file. Please check the file format.", type = "error")
      return(NULL)
    })
    if (!is.null(kml_sf)) {
      # Find first polygon geometry
      poly <- kml_sf[sf::st_geometry_type(kml_sf) %in% c("POLYGON", "MULTIPOLYGON"), ]
      if (nrow(poly) > 0) {
        # Transform to EPSG:4326 (WGS84) if not already
        current_crs <- sf::st_crs(poly)
        if (!is.na(current_crs) && !identical(current_crs, sf::st_crs(4326))) {
          poly <- sf::st_transform(poly, 4326)
          showNotification("KML CRS transformed to EPSG:4326 (WGS84)", type = "message")
        } else if (is.na(current_crs)) {
          # Assume WGS84 if no CRS defined (common for KML)
          sf::st_crs(poly) <- 4326
          showNotification("No CRS detected. Assuming EPSG:4326 (WGS84)", type = "message")
        }
        # Extract coordinates (first ring of first polygon)
        coords <- sf::st_coordinates(sf::st_geometry(poly)[[1]])
        # coords has columns X, Y (and possibly L1, L2 for polygon/ring indices)
        # Extract X (longitude) and Y (latitude) - handle both 2D and 3D coordinates
        if ("X" %in% colnames(coords) && "Y" %in% colnames(coords)) {
          coords_df <- data.frame(
            lng = as.numeric(coords[, "X"]),
            lat = as.numeric(coords[, "Y"])
          )
        } else {
          # Fallback: assume first two columns are X, Y
          coords_df <- data.frame(
            lng = as.numeric(coords[, 1]),
            lat = as.numeric(coords[, 2])
          )
        }
        # Remove duplicate last point if closed polygon (KML polygons are typically closed)
        if (nrow(coords_df) > 1) {
          first <- as.numeric(coords_df[1, ])
          last <- as.numeric(coords_df[nrow(coords_df), ])
          if (all(complete.cases(first, last)) && identical(round(first, 7), round(last, 7))) {
            coords_df <- coords_df[-nrow(coords_df), ]
          }
        }
        # Store the polygon (NOT closed - consistent with drawing observer)
        drawn_polygon(coords_df)
        replace_editable_aoi_on_map(coords_df)
        # Zoom to polygon bounds
        if (nrow(coords_df) > 2) {
          lng <- coords_df$lng
          lat <- coords_df$lat
          leafletProxy("map", session) %>%
            fitBounds(lng1 = min(lng, na.rm = TRUE), lat1 = min(lat, na.rm = TRUE),
                      lng2 = max(lng, na.rm = TRUE), lat2 = max(lat, na.rm = TRUE))
        }
        showNotification("KML polygon imported successfully!", type = "message")
      } else {
        showNotification("No polygon found in KML file.", type = "warning")
      }
    }
  })

  polygon_from_draw_geojson <- function(geojson) {
    if (is.null(geojson)) return(NULL)
    features <- if (identical(geojson$type, "FeatureCollection")) {
      geojson$features
    } else {
      list(geojson)
    }
    if (length(features) == 0) return(NULL)

    for (feature in features) {
      geometry <- feature$geometry
      if (is.null(geometry) || !identical(geometry$type, "Polygon")) next
      coordinates <- geometry$coordinates[[1]]
      coords_matrix <- do.call(rbind, coordinates)
      coords_df <- data.frame(
        lng = as.numeric(coords_matrix[, 1]),
        lat = as.numeric(coords_matrix[, 2])
      )
      if (nrow(coords_df) > 1 &&
          all(abs(coords_df[1, ] - coords_df[nrow(coords_df), ]) < 1e-10)) {
        coords_df <- coords_df[-nrow(coords_df), , drop = FALSE]
      }
      if (nrow(coords_df) >= 3) return(coords_df[, c("lng", "lat")])
    }
    NULL
  }

  # New, vertex-edited, and whole-polygon-dragged AOIs all update the same
  # server-side geometry used for mission calculations and exports.
  observeEvent(input$map_draw_new_feature, {
    coords_df <- polygon_from_draw_geojson(input$map_draw_new_feature)
    if (!is.null(coords_df)) drawn_polygon(coords_df)
  })

  observeEvent(input$map_draw_edited_features, {
    coords_df <- polygon_from_draw_geojson(input$map_draw_edited_features)
    if (!is.null(coords_df)) drawn_polygon(coords_df)
  })

  observeEvent(input$map_draw_deleted_features, {
    drawn_polygon(NULL)
  })

  # Replace the client-side Draw feature group only for server-generated AOIs
  # (e.g. buffering or KML import). User edits and moves already update the
  # existing Leaflet.Draw polygon and must not rebuild it during Save.
  replace_editable_aoi_on_map <- function(poly_df) {
    aoi_replace_state$generation <- aoi_replace_state$generation + 1L
    replace_generation <- aoi_replace_state$generation
    map_proxy <- leafletProxy("map", session)
    map_proxy %>%
      # Remove server-registered layers before Leaflet.Draw clears its feature
      # group. Reversing this order leaves stale Leaflet layer-manager IDs,
      # which can abort the replacement and make the blue AOI disappear.
      leaflet::clearGroup("drawn_poly") %>%
      leaflet.extras::removeDrawToolbar(clearFeatures = TRUE)

    # Send the replacement in the next event-loop tick. This guarantees the
    # client has removed the old Draw feature before the new editable AOI is
    # added, avoiding both a vanished polygon and two stacked 25% fills.
    later::later(function() {
      if (!identical(replace_generation, aoi_replace_state$generation)) return()

      # This callback runs outside Shiny's reactive flush, so send the proxy
      # message immediately instead of waiting for a flush that may not occur.
      replacement_proxy <- leafletProxy(
        "map", session,
        deferUntilFlush = FALSE
      )
      if (!is.null(poly_df) && nrow(poly_df) >= 3) {
        replacement_proxy <- replacement_proxy %>% addPolygons(
          lng = as.numeric(poly_df$lng),
          lat = as.numeric(poly_df$lat),
          color = aoi_color,
          fillColor = aoi_color,
          fillOpacity = aoi_fill_opacity,
          weight = 2,
          group = "drawn_poly",
          layerId = "active-aoi"
        )
      }

      replacement_proxy %>% leaflet.extras::addDrawToolbar(
        targetGroup = "drawn_poly",
        polylineOptions = FALSE,
        polygonOptions = aoi_polygon_options(),
        circleOptions = FALSE,
        rectangleOptions = FALSE,
        markerOptions = FALSE,
        circleMarkerOptions = FALSE,
        editOptions = aoi_edit_options(),
        singleFeature = TRUE,
        drag = TRUE
      )
    }, delay = 0.3)
  }

  # --- Observer for Clear Polygon Button ---
  observeEvent(input$clear_polygon, {
    drawn_polygon(NULL)
    replace_editable_aoi_on_map(NULL)
    
    # Clear all map elements
    map_proxy <- leafletProxy("map")
    
    # Route layers are cleared here; the dedicated AOI observer above replaces
    # the editable Draw feature group.
    map_proxy %>% 
      leaflet::clearGroup("transects") %>%
      leaflet::clearGroup("photopoints") %>%
      leaflet::clearGroup("footprints")
  })
  
  # --- Calculate Optimal Transect Direction ---
  observeEvent(input$calc_optimal_direction, {
    poly_df <- drawn_polygon()
    
    if (is.null(poly_df)) {
      showNotification("Please draw a polygon first!", type = "warning")
      return()
    }
    
    optimal_angle <- calculate_optimal_direction(poly_df)
    updateSliderInput(session, "transect_angle", value = optimal_angle)
    showNotification(
      paste0("Optimal transect direction: ", optimal_angle, "° (minimizes number of transects)"),
      type = "message",
      duration = 5
    )
  })

  observeEvent(input$align_polygon_edges, {
    poly_df <- drawn_polygon()
    if (is.null(poly_df) || nrow(poly_df) < 3) {
      showNotification("Please draw a polygon first!", type = "warning")
      return()
    }

    alignment <- tryCatch(
      calculate_polygon_alignment(poly_df),
      error = function(error) {
        showNotification(
          paste("Could not align to this polygon:", conditionMessage(error)),
          type = "error",
          duration = 6
        )
        NULL
      }
    )
    if (is.null(alignment)) return()

    selected_axis <- if (identical(input$polygon_alignment_axis, "short")) "short" else "long"
    aligned_angle <- round(unname(alignment[[selected_axis]])) %% 180
    updateSliderInput(session, "transect_angle", value = aligned_angle)
    edge_label <- if (selected_axis == "long") "top/bottom (long)" else "side (short)"
    showNotification(
      sprintf("Flight lines aligned to %s polygon edges: %d degrees", edge_label, aligned_angle),
      type = "message",
      duration = 5
    )
  })

  # --- Render the Initial Map with Draw Toolbar ---
  output$map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addProviderTiles(providers$OpenStreetMap, group = "Street Map") %>%
      addWMSTiles(
        baseUrl = dea_wms_url,
        layers = dea_tidal_layer,
        group = "DEA Low Tide",
        options = WMSTileOptions(
          styles = "low_true",
          format = "image/png",
          transparent = FALSE,
          version = "1.1.1"
        ),
        attribution = dea_attribution
      ) %>%
      addWMSTiles(
        baseUrl = dea_wms_url,
        layers = dea_tidal_layer,
        group = "DEA High Tide",
        options = WMSTileOptions(
          styles = "high_true",
          format = "image/png",
          transparent = FALSE,
          version = "1.1.1"
        ),
        attribution = dea_attribution
      ) %>%
      addWMSTiles(
        baseUrl = dea_wms_url,
        layers = dea_intertidal_layer,
        group = "DEA Intertidal Extent (2024)",
        options = WMSTileOptions(
          styles = "intertidal_extents",
          format = "image/png",
          transparent = FALSE,
          version = "1.1.1",
          time = "2024-01-01"
        ),
        attribution = dea_attribution
      ) %>%
      setView(lng = 146.8169, lat = -19.2590, zoom = 7) %>% # Center on Townsville, showing entire QLD coast
      # Advisory airspace overlays (CASA, DJI GEO, GBRMPA); see restrictions/.
      add_airspace_layers(restriction_data$airspace) %>%
      addLayersControl(
        baseGroups = c(
          "Satellite", "Street Map", "DEA Low Tide", "DEA High Tide",
          "DEA Intertidal Extent (2024)"
        ),
        overlayGroups = c(
          "Survey area after restrictions",
          airspace_overlay_groups(restriction_data$airspace)
        ),
        options = layersControlOptions(collapsed = FALSE)
      ) %>% collapsible_layers_control() %>%
      addControl(
        html = HTML(paste0(
          "<strong>DEA Intertidal Extent (2024)</strong><br>",
          "<img src=\"", dea_intertidal_legend_url, "\" ",
          "alt=\"DEA Intertidal Extent class legend\" ",
          "style=\"display:block;max-width:280px;height:auto;margin-top:4px;\">"
        )),
        position = "bottomright",
        layerId = "dea-intertidal-legend",
        className = "info legend dea-intertidal-legend"
      ) %>%
      htmlwidgets::onRender(
        "function(el, x) {
          var map = this;
          var legend = el.querySelector('.dea-intertidal-legend');
          if (!legend) return;
          legend.style.display = 'none';
          map.on('baselayerchange', function(event) {
            legend.style.display =
              event.name === 'DEA Intertidal Extent (2024)' ? '' : 'none';
          });
        }"
      ) %>%
      leaflet.extras::addDrawToolbar(
        targetGroup = "drawn_poly",
        polylineOptions = FALSE,
        polygonOptions = aoi_polygon_options(),
        circleOptions = FALSE,
        rectangleOptions = FALSE,
        markerOptions = FALSE,
        circleMarkerOptions = FALSE,
        editOptions = aoi_edit_options(),
        singleFeature = TRUE,
        drag = TRUE
      )
  })


  # --- Helper: Generate Transects and Photo Points ---
  generate_transects_and_photopoints <- function(poly_df, altitude, front_overlap, side_overlap, cam, transect_angle = 0) {
    # Returns list(transects = list of matrices), photo_points = list of matrices
    if (is.null(poly_df) || nrow(poly_df) < 3) return(list(transects = list(), photo_points = list()))
    # Defensive checks for inputs
    if (is.null(transect_angle) || length(transect_angle) == 0 || !is.numeric(transect_angle)) transect_angle <- 0
    if (is.null(altitude) || length(altitude) == 0 || !is.numeric(altitude)) return(list(transects = list(), photo_points = list()))
    if (is.null(front_overlap) || length(front_overlap) == 0 || !is.numeric(front_overlap)) return(list(transects = list(), photo_points = list()))
    if (is.null(side_overlap) || length(side_overlap) == 0 || !is.numeric(side_overlap)) return(list(transects = list(), photo_points = list()))
    # Calculate effective ground footprint
    footprint_width_m <- cam$footprint_width_ratio * altitude
    footprint_height_m <- cam$footprint_height_ratio * altitude
    eff_width <- footprint_width_m * (1 - side_overlap / 100)
    eff_height <- footprint_height_m * (1 - front_overlap / 100)
    # Get bounding box in UTM
    requireNamespace("sf")
    # Ensure polygon is closed for sf (first point == last point)
    poly_matrix <- as.matrix(poly_df[, c("lng", "lat")])
    if (!all(poly_matrix[1,] == poly_matrix[nrow(poly_matrix),])) {
      poly_matrix <- rbind(poly_matrix, poly_matrix[1,])
    }
    poly_sf <- sf::st_polygon(list(poly_matrix))
    poly_sf <- sf::st_sfc(poly_sf, crs = 4326)
    # Automatically determine correct UTM zone from polygon centroid
    centroid <- sf::st_coordinates(sf::st_centroid(poly_sf))
    lon <- centroid[1, "X"]
    lat <- centroid[1, "Y"]
    # Calculate UTM zone: zone = floor((lon + 180) / 6) + 1
    utm_zone <- floor((lon + 180) / 6) + 1
    # Determine if northern or southern hemisphere
    utm_crs <- if (lat >= 0) {
      paste0("326", sprintf("%02d", utm_zone))  # Northern hemisphere (WGS84)
    } else {
      paste0("327", sprintf("%02d", utm_zone))  # Southern hemisphere (WGS84)
    }
    poly_utm <- suppressWarnings(sf::st_transform(poly_sf, as.numeric(utm_crs)))
    bbox_utm <- sf::st_bbox(poly_utm)
    # Center of bbox
    center_x <- (bbox_utm["xmin"] + bbox_utm["xmax"]) / 2
    center_y <- (bbox_utm["ymin"] + bbox_utm["ymax"]) / 2
    # Length of bbox diagonal (to ensure coverage)
    diag_len <- sqrt((bbox_utm["xmax"] - bbox_utm["xmin"])^2 + (bbox_utm["ymax"] - bbox_utm["ymin"])^2)
    # Angle in radians (convert from degrees, 0 = North, clockwise)
    theta <- transect_angle * pi / 180
    # Transect direction vector (0° = North = positive Y in UTM)
    tx <- sin(theta)
    ty <- cos(theta)
    # Direction vector perpendicular to transect (for offsetting)
    dx <- -ty  # perpendicular is 90° clockwise
    dy <- tx
    # DJI Pilot 2 uses the polygon's cross-track span (not the bounding-box
    # diagonal) to determine the line count, then centers the resulting grid
    # while retaining the requested line spacing.
    polygon_coords <- sf::st_coordinates(poly_utm)
    cross_track <- polygon_coords[, "X"] * dx + polygon_coords[, "Y"] * dy
    cross_track_min <- min(cross_track)
    cross_track_max <- max(cross_track)
    cross_track_span <- cross_track_max - cross_track_min
    n_transects <- max(1, floor(cross_track_span / eff_width))
    grid_center <- (cross_track_min + cross_track_max) / 2
    center_cross_track <- center_x * dx + center_y * dy
    centered_steps <- seq_len(n_transects) - (n_transects + 1) / 2
    offsets <- grid_center - center_cross_track + centered_steps * eff_width
    transects <- list()
    photo_points <- list()
    # All grid lines are clipped in one overlay, with the CRS dropped (plain
    # planar UTM metres) so sf does not re-parse the CRS for every line, and
    # all pieces are converted back to lon/lat in a single projection call.
    ox <- offsets * dx
    oy <- offsets * dy
    x0 <- center_x + ox - tx * diag_len/2
    y0 <- center_y + oy - ty * diag_len/2
    x1 <- center_x + ox + tx * diag_len/2
    y1 <- center_y + oy + ty * diag_len/2
    lines <- sf::st_sfc(lapply(seq_along(offsets), function(i) {
      sf::st_linestring(matrix(c(x0[i], y0[i], x1[i], y1[i]), ncol = 2, byrow = TRUE))
    }))
    poly_plain <- sf::st_set_crs(poly_utm, NA)
    hit <- which(lengths(sf::st_intersects(lines, poly_plain)) > 0)
    if (!length(hit)) return(list(transects = transects, photo_points = photo_points))
    clipped <- suppressWarnings(sf::st_intersection(lines[hit], poly_plain))
    # A concave AOI can yield a MULTILINESTRING. Cast it into individual
    # LINESTRING parts (in line order) so every valid survey segment is kept.
    clipped <- clipped[!sf::st_is_empty(clipped)]
    if (!length(clipped)) return(list(transects = transects, photo_points = photo_points))
    line_parts <- suppressWarnings(sf::st_cast(
      sf::st_collection_extract(clipped, "LINESTRING"), "LINESTRING"))
    coords_utm <- sf::st_coordinates(line_parts)
    coords_all <- sf::sf_project(paste0("EPSG:", utm_crs), "EPSG:4326",
                                 coords_utm[, c("X", "Y"), drop = FALSE])
    pieces <- split(seq_len(nrow(coords_utm)), coords_utm[, "L1"])
    for (ix in pieces) {
      coords_ll <- cbind(X = coords_all[ix, 1], Y = coords_all[ix, 2], L1 = 1)
      if (nrow(coords_ll) < 2) next
      transects[[length(transects) + 1]] <- coords_ll
      # Photo points along this transect component
      dists <- cumsum(c(0, geosphere::distHaversine(
        coords_ll[-nrow(coords_ll), 1:2, drop = FALSE],
        coords_ll[-1, 1:2, drop = FALSE]
      )))
      n_photos <- floor(max(dists) / eff_height) + 1
      if (n_photos > 1) {
        photo_seq <- seq(0, max(dists), by = eff_height)
        photo_locs <- geosphere::destPoint(
          coords_ll[1, 1:2],
          geosphere::bearing(coords_ll[1, 1:2], coords_ll[nrow(coords_ll), 1:2]),
          photo_seq
        )
        photo_points[[length(photo_points) + 1]] <- photo_locs
      }
    }
    list(transects = transects, photo_points = photo_points)
  }

  # --- Reactive Observer to Update Map with Drawn Polygon, Transects, and Photo Points ---
  observeEvent(
    list(
      drawn_polygon(),
      mission_altitude(),
      input$front_overlap,
      input$side_overlap,
      input$show_transects,
      input$show_photopoints,
      input$show_footprints,
      input$transect_angle,
      input$start_corner,
      input$exclude_land,
      input$avoid_no_fly_zones
    ),
    {
      # Defensive checks for required inputs
      req(input$front_overlap, input$side_overlap)
      altitude <- mission_altitude()

      poly_df <- drawn_polygon()
      map_proxy <- leafletProxy("map", session)
      map_proxy %>%
        clearGroup("transects") %>%
        clearGroup("photopoints") %>%
        clearGroup("footprints") %>%
        clearGroup("Survey area after restrictions")
      if (!is.null(poly_df) && nrow(poly_df) > 2) {
        plan <- mission_plan()
        # Outline what is actually flown when land or no-fly zones were removed.
        if (isTRUE(plan$restriction$changed)) {
          for (outline in plan$outlines) {
            map_proxy %>% addPolygons(
              lng = outline$lng, lat = outline$lat,
              group = "Survey area after restrictions",
              color = "#00e5ff", weight = 2, dashArray = "6 4", fill = FALSE,
              options = pathOptions(interactive = FALSE)
            )
          }
        }
        # Show transects and/or photo points if requested
        if (input$show_transects || input$show_photopoints || input$show_footprints) {
          cam <- camera_params()
          for (part_index in seq_along(plan$parts)) {
          part <- plan$parts[[part_index]]
          res <- part
          transects_display <- part$transects
          start_label <- if (length(plan$parts) > 1) paste("START", part_index) else "START"

          # Transects. Drawn in a few batched calls per mission (NA separates
          # lines), not one call per line: with hundreds of lines the
          # per-line calls dominated redraw time.
          na_join <- function(mats) {
            do.call(rbind, lapply(mats, function(m) rbind(as.matrix(m)[, 1:2, drop = FALSE], c(NA, NA))))
          }
          if (input$show_transects && length(transects_display) > 0) {
            n_lines <- length(transects_display)
            # Survey lines (photos) solid orange. In a waypoint mission a
            # transect's leading rows are detour waypoints, flown as transit.
            waypoint_mode <- identical(part$mode, "waypoint")
            survey_lines <- if (waypoint_mode) lapply(transects_display, survey_segment) else transects_display
            lines_xy <- na_join(survey_lines)
            map_proxy %>% addPolylines(lng = lines_xy[, 1], lat = lines_xy[, 2],
                                       color = "orange", weight = 2, group = "transects")
            # Transit (no photos): from the end of each line, through any
            # detour waypoints, to the start of the next. Dashed white, so it
            # is not mistaken for survey coverage.
            if (n_lines > 1) {
              connectors <- lapply(seq_len(n_lines - 1), function(i) {
                a <- transects_display[[i]]
                b <- transects_display[[i + 1]]
                lead <- if (waypoint_mode) transect_lead_in(b) else 0L
                rbind(a[nrow(a), 1:2], as.matrix(b)[seq_len(lead + 1L), 1:2, drop = FALSE])
              })
              conn_xy <- na_join(connectors)
              map_proxy %>% addPolylines(lng = conn_xy[, 1], lat = conn_xy[, 2],
                                         color = "#ffffff", weight = 2, opacity = 0.9,
                                         dashArray = "4 6", group = "transects")
            }
            # Numbered marker at the end of each line. With many lines (fine
            # GSD) number only every label_every-th line, plus the first and
            # last, so the labels stay readable and do not hide the outline.
            label_every <- max(1L, as.integer(ceiling(n_lines / 30)))
            labelled <- unique(c(1L, which(seq_len(n_lines) %% label_every == 0), n_lines))
            line_ends <- t(vapply(transects_display[labelled], function(m) m[nrow(m), 1:2], numeric(2)))
            map_proxy %>% addLabelOnlyMarkers(
              lng = line_ends[, 1], lat = line_ends[, 2], label = as.character(labelled),
              labelOptions = labelOptions(noHide = TRUE, direction = 'auto', textOnly = TRUE, style = list("color" = "black", "font-weight" = "bold", "font-size" = "14px")),
              group = "transects")
            # Add red START marker at the first waypoint
            start_point <- transects_display[[1]][1, ]
            map_proxy %>% addCircleMarkers(
              lng = start_point[1], 
              lat = start_point[2], 
              radius = 8, 
              color = "red", 
              fillColor = "red",
              fillOpacity = 1, 
              weight = 3,
              group = "transects",
              popup = paste("Mission", start_label)
            )
            # Add START label
            map_proxy %>% addLabelOnlyMarkers(
              lng = start_point[1], 
              lat = start_point[2],
              label = start_label,
              labelOptions = labelOptions(
                noHide = TRUE, 
                direction = 'right', 
                textOnly = TRUE, 
                style = list(
                  "color" = "white", 
                  "font-weight" = "bold", 
                  "font-size" = "14px",
                  "text-shadow" = "2px 2px 4px rgba(0,0,0,0.8)"
                )
              ),
              group = "transects"
            )
          }
          # Photo points and footprints, one call each per mission
          if ((input$show_photopoints || input$show_footprints) && length(res$photo_points) > 0) {
            if (input$show_photopoints) {
              all_pts <- do.call(rbind, lapply(res$photo_points, function(m) m[, 1:2, drop = FALSE]))
              map_proxy %>% addCircleMarkers(lng = all_pts[, 1], lat = all_pts[, 2], radius = 2, color = "red", fillOpacity = 0.7, group = "photopoints")
            }
            if (input$show_footprints) {
              # Rectangle per photo, rotated to the transect direction.
              # Across the line (side overlap) the footprint is the sensor
              # width; along the line (front overlap) it is the sensor height.
              half_w <- cam$footprint_width_ratio * altitude / 2
              half_h <- cam$footprint_height_ratio * altitude / 2
              corners <- matrix(c(
                -half_h, -half_w,
                half_h, -half_w,
                half_h, half_w,
                -half_h, half_w,
                -half_h, -half_w
              ), ncol = 2, byrow = TRUE)
              rings <- lapply(res$photo_points, function(pts) {
                pts <- pts[, 1:2, drop = FALSE]
                n <- nrow(pts)
                # Bearing to the next photo (previous one for the last photo)
                bearings <- if (n > 1) {
                  b <- geosphere::bearing(pts[-n, , drop = FALSE], pts[-1, , drop = FALSE])
                  c(b, b[n - 1])
                } else 0
                do.call(rbind, lapply(seq_len(n), function(j) {
                  theta <- bearings[j] * pi / 180
                  rot <- matrix(c(cos(theta), -sin(theta), sin(theta), cos(theta)), 2, 2)
                  rotated <- t(rot %*% t(corners))
                  corner_bearings <- (atan2(rotated[, 1], rotated[, 2]) * 180/pi + 90) %% 360
                  corner_distances <- sqrt(rotated[, 1]^2 + rotated[, 2]^2)
                  rbind(geosphere::destPoint(p = pts[j, ], b = corner_bearings, d = corner_distances),
                        c(NA, NA))
                }))
              })
              ring_xy <- do.call(rbind, rings)
              map_proxy %>% addPolygons(lng = ring_xy[, 1], lat = ring_xy[, 2], color = "#00FF00", weight = 1, fillOpacity = 0.2, group = "footprints")
            }
          }
          }
        }
      }
    },
    ignoreNULL = FALSE
  )


  # --- Reactive Calculations ---
  # Calculate polygon area
  polygon_area_m2 <- reactive({
    poly_df <- drawn_polygon()
    if (is.null(poly_df) || nrow(poly_df) < 3) return(0)
    coords_matrix <- as.matrix(poly_df[, c("lng", "lat")])
    # Ensure polygon is closed (first == last)
    if (!all(coords_matrix[1,] == coords_matrix[nrow(coords_matrix),])) {
      coords_matrix <- rbind(coords_matrix, coords_matrix[1,])
    }
    areaPolygon(coords_matrix)
  })

  area_unit_factor <- function(unit) {
    if (identical(unit, "acres")) 4046.8564224 else 10000
  }

  observeEvent(list(drawn_polygon(), input$target_area_unit), {
    area_m2 <- polygon_area_m2()
    if (area_m2 <= 0) return()
    factor <- area_unit_factor(input$target_area_unit)
    updateNumericInput(
      session,
      "target_area",
      value = signif(max(area_m2 / factor, 0.0001), 6)
    )
  }, ignoreInit = FALSE)

  observeEvent(input$resize_polygon_area, {
    poly_df <- drawn_polygon()
    if (is.null(poly_df) || nrow(poly_df) < 3) {
      showNotification("Please draw or import a polygon first!", type = "warning")
      return()
    }
    req(input$target_area)
    factor <- area_unit_factor(input$target_area_unit)
    target_area_m2 <- input$target_area * factor

    result <- tryCatch(
      resize_polygon_to_target_area(poly_df, target_area_m2),
      error = function(error) {
        showNotification(
          paste("Could not resize the polygon:", conditionMessage(error)),
          type = "error",
          duration = 7
        )
        NULL
      }
    )
    if (is.null(result)) return()

    drawn_polygon(result$polygon)
    replace_editable_aoi_on_map(result$polygon)
    operation <- if (result$buffer_m > 0.005) {
      "Expanded"
    } else if (result$buffer_m < -0.005) {
      "Shrank"
    } else {
      "Kept"
    }
    unit_label <- if (identical(input$target_area_unit, "acres")) "acres" else "ha"
    showNotification(
      sprintf(
        "%s AOI with a %.2f m buffer; area is %.3f %s.",
        operation,
        abs(result$buffer_m),
        result$achieved_area_m2 / factor,
        unit_label
      ),
      type = "message",
      duration = 6
    )
  })

  observeEvent(input$rotate_polygon, {
    poly_df <- drawn_polygon()
    if (is.null(poly_df) || nrow(poly_df) < 3) {
      showNotification("Please draw or import a polygon first!", type = "warning")
      return()
    }

    angle <- input$polygon_rotation_angle
    if (is.null(angle) || !is.numeric(angle) || length(angle) != 1 ||
        !is.finite(angle)) {
      showNotification("Enter a valid rotation angle.", type = "warning")
      return()
    }
    if (abs(angle %% 360) < 1e-10) {
      showNotification("The AOI is unchanged because the rotation is 0 degrees.", type = "message")
      return()
    }

    rotated_polygon <- tryCatch(
      rotate_polygon_about_center(poly_df, angle),
      error = function(error) {
        showNotification(
          paste("Could not rotate the polygon:", conditionMessage(error)),
          type = "error",
          duration = 7
        )
        NULL
      }
    )
    if (is.null(rotated_polygon)) return()

    drawn_polygon(rotated_polygon)
    replace_editable_aoi_on_map(rotated_polygon)
    direction_label <- if (angle > 0) "clockwise" else "counter-clockwise"
    showNotification(
      sprintf("Rotated AOI %.1f degrees %s.", abs(angle), direction_label),
      type = "message",
      duration = 5
    )
  })

  # Area actually surveyed: the AOI minus land and no-fly zones when removed.
  survey_area_m2 <- reactive({
    plan <- tryCatch(mission_plan(), error = function(error) NULL)
    if (!is.null(plan$area_m2)) plan$area_m2 else polygon_area_m2()
  })

  # Calculate number of photos (approximation)
  num_photos <- reactive({
    area_m2 <- survey_area_m2()
    if (area_m2 <= 0) return(0)
    cam <- camera_params()
    altitude <- mission_altitude()
    footprint_width_m <- cam$footprint_width_ratio * altitude
    footprint_height_m <- cam$footprint_height_ratio * altitude
    effective_width_m <- footprint_width_m * (1 - input$side_overlap / 100)
    effective_height_m <- footprint_height_m * (1 - input$front_overlap / 100)
    effective_area_per_photo <- effective_width_m * effective_height_m
    if (effective_area_per_photo <= 0) return(Inf)
    ceiling(area_m2 / effective_area_per_photo)
  })

  # --- Render the Mission Summary Output ---
  output$mission_summary <- renderUI({
    area_m2 <- survey_area_m2()
    area_ha <- area_m2 / 10000
    plan <- tryCatch(mission_plan(), error = function(error) NULL)
    speed <- mission_speed()
    cam <- camera_params()
    altitude <- mission_altitude()
    
    gsd_cm <- mission_gsd_cm()
    
    # Calculate estimated flight distance and time
    flight_time_min <- NA
    flight_distance_km <- NA
    batteries_needed <- NA_integer_
    if (area_m2 > 0 && speed > 0) {
      # Approximate flight distance based on transect length (assumes roughly square area)
      cam <- camera_params()
      footprint_width_m <- cam$footprint_width_ratio * altitude
      eff_width <- footprint_width_m * (1 - input$side_overlap / 100)
      area_side_length <- sqrt(area_m2)
      n_transects <- ceiling(area_side_length / eff_width)
      avg_transect_length <- area_side_length
      flight_distance_m <- n_transects * avg_transect_length
      flight_distance_km <- flight_distance_m / 1000
      flight_time_min <- flight_distance_m / speed / 60
      batteries_needed <- max(1L, as.integer(ceiling(flight_time_min / assumed_battery_minutes)))
    }

    # Calculate photo time interval
    photo_interval <- if (speed > 0) {
      footprint_height_m <- cam$footprint_height_ratio * altitude
      effective_height_m <- footprint_height_m * (1 - input$front_overlap / 100)
      effective_height_m / speed
    } else NA
    
    metric_row <- function(label, value) {
      paste0(
        "<div class='mission-metric-row'>",
        "<span class='mission-metric-label'>", label, "</span>",
        "<span class='mission-metric-value'>", value, "</span>",
        "</div>"
      )
    }

    HTML(paste0(
      "<div class='mission-metrics-grid'>",
        "<div class='mission-metric-section'>",
          "<div class='mission-metric-heading'>Flight</div>",
          metric_row("Aircraft", aircraft_profile()$label),
          metric_row("Height above home", sprintf("%.1f m", altitude)),
          metric_row("Speed", sprintf("%.1f m/s", speed)),
          metric_row("GSD", if (!is.na(gsd_cm)) sprintf("%.2f cm/px", gsd_cm) else "N/A"),
          metric_row("Photo interval", if (!is.na(photo_interval)) sprintf("%.2f s", photo_interval) else "N/A"),
        "</div>",
        "<div class='mission-metric-section'>",
          "<div class='mission-metric-heading'>Coverage</div>",
          metric_row("Area", sprintf("%.2f ha", area_ha)),
          metric_row("Photos", prettyNum(num_photos(), big.mark = ",")),
          metric_row("Distance", if (!is.na(flight_distance_km)) sprintf("%.2f km", flight_distance_km) else "N/A"),
          metric_row("Time", if (!is.na(flight_time_min)) sprintf("%.1f min", flight_time_min) else "N/A"),
          metric_row(
            sprintf("Batteries (%d min each)", assumed_battery_minutes),
            if (!is.na(batteries_needed)) sprintf("%d", batteries_needed) else "N/A"
          ),
        "</div>",
      "</div>",
      restriction_summary_html(plan, metric_row)
    ))
  })

  # Route limits and the advisory airspace check, below the mission metrics.
  restriction_summary_html <- function(plan, metric_row) {
    if (is.null(plan)) return("")
    info <- plan$restriction
    escape <- function(x) htmltools::htmlEscape(x)
    missions <- length(plan$parts)
    airspace <- plan$airspace
    findings <- airspace_findings_text(airspace)
    counts <- table(factor(airspace$findings$severity, c("dji-block", "no-fly", "caution")))
    check_value <- if (identical(airspace$status, "not_performed")) "Not performed" else
      sprintf("%d DJI · %d no-fly · %d caution", counts[["dji-block"]], counts[["no-fly"]],
              counts[["caution"]])
    notes <- character()
    if (isTRUE(info$invalid_aoi)) {
      notes <- c(notes, "The survey outline has no area (for example, all points in a line). Redraw it.")
    } else if (isTRUE(info$repaired)) {
      notes <- c(notes, "The survey outline crossed itself and was repaired; check the dashed outline.")
    }
    if (identical(plan$mode, "waypoint") && missions > 0) {
      routing <- plan$routing
      notes <- c(notes, paste0(
        "Complex area: exported as a DJI waypoint mission of independent transects, ",
        "so no connecting leg crosses land or a no-fly zone. Lines are flown in ",
        routing$blocks, " block", if (routing$blocks == 1) "" else "s",
        if (routing$detours > 0) sprintf(", with %d detour%s (%.2f km extra)", routing$detours,
                                         if (routing$detours == 1) "" else "s", routing$detour_m / 1000) else "",
        ". Dashed white lines are transit, without photos. Pilot 2 flies it as a fixed route."))
    }
    if (isTRUE(plan$unresolved_m > 1)) {
      notes <- c(notes, sprintf(
        "Warning: %.0f m of the route still crosses land or a no-fly zone. Adjust the survey area or the flight direction.",
        plan$unresolved_m))
    }
    if (missions == 0 && !isTRUE(info$invalid_aoi)) {
      notes <- c(notes, "No flyable survey area remains after removing land and no-fly zones.")
    } else if (missions > 1) {
      notes <- c(notes, sprintf(
        "Some parts are too far apart to join with a short detour, so there are %d missions; the export is a ZIP with one KMZ per mission.",
        missions))
    }
    if (plan$dropped_parts > 0) {
      notes <- c(notes, sprintf(
        "%d piece%s too narrow for a flight line %s left out.", plan$dropped_parts,
        if (plan$dropped_parts == 1) "" else "s", if (plan$dropped_parts == 1) "was" else "were"))
    }
    alert_class <- if (counts[["dji-block"]] + counts[["no-fly"]] > 0) "alert-danger" else "alert-warning"
    paste0(
      "<div class='mission-metric-section' style='margin-top:10px;'>",
      "<div class='mission-metric-heading'>Route limits and airspace</div>",
      metric_row("Land exclusion", escape(land_exclusion_text(info))),
      metric_row("No-fly clipping", escape(zone_exclusion_text(info))),
      metric_row("Missions", if (missions == 0) "0" else sprintf("%d (%s)", missions,
        if (identical(plan$mode, "waypoint")) "waypoint, independent transects" else "DJI mapping")),
      metric_row("Airspace check", escape(check_value)),
      "</div>",
      if (length(notes)) paste0("<p class='help-block' style='margin:8px 0 0;'>",
                                escape(paste(notes, collapse = " ")), "</p>") else "",
      if (length(findings)) paste0(
        "<div class='alert ", alert_class, "' style='margin:10px 0 0;padding:8px 10px;'>",
        "<strong>Airspace (advisory):</strong><ul style='margin:4px 0 4px 18px;padding:0;'>",
        paste0("<li>", escape(findings), "</li>", collapse = ""), "</ul>",
        "<div style='font-size:12px;'>", escape(airspace_summary_text(airspace)), "</div></div>")
      else paste0("<p class='help-block' style='margin:8px 0 0;'><strong>Airspace:</strong> ",
                  escape(airspace_summary_text(airspace)), "</p>")
    )
  }
  
  # --- KML Export Handler (for AOI polygon only) ---
  output$download_kml <- downloadHandler(
    filename = function() {
      paste0("aoi_polygon_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".kml")
    },
    contentType = "application/vnd.google-earth.kml+xml",
    content = function(file) {
      poly_df <- drawn_polygon()
      
      # Ensure polygon is closed for KML
      if (!all(poly_df[1,] == poly_df[nrow(poly_df),])) {
        poly_df <- rbind(poly_df, poly_df[1,])
      }
      
      # Generate coordinate string for KML (lon,lat,alt format)
      coords_str <- paste(apply(poly_df, 1, function(row) {
        paste(row[1], row[2], "0", sep = ",")
      }), collapse = "\n            ")
      
      # Generate KML content
      kml_content <- sprintf('<?xml version="1.0" encoding="UTF-8"?>
<kml xmlns="http://www.opengis.net/kml/2.2">
  <Document>
    <name>AOI Polygon</name>
    <description>Area of Interest exported from Litchi Mission Planner</description>
    <Style id="AOI_Style">
      <LineStyle>
        <color>ff0000ff</color>
        <width>2</width>
      </LineStyle>
      <PolyStyle>
        <color>4d0000ff</color>
      </PolyStyle>
    </Style>
    <Placemark>
      <name>Survey Area</name>
      <styleUrl>#AOI_Style</styleUrl>
      <Polygon>
        <outerBoundaryIs>
          <LinearRing>
            <coordinates>
            %s
            </coordinates>
          </LinearRing>
        </outerBoundaryIs>
      </Polygon>
    </Placemark>
  </Document>
</kml>', coords_str)
      
      # Write to file
      writeLines(kml_content, file)
    }
  )
  
  # --- KMZ Export Handler ---
  # One KMZ per mission. When land or no-fly zones split the survey area, the
  # download is a ZIP holding one KMZ per mission, each with its own polygon.
  write_mission_kmz <- function(part, path, altitude, speed, photo_interval, angle, profile) {
    temp_dir <- tempfile()
    dir.create(file.path(temp_dir, "wpmz"), recursive = TRUE)
    on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
    if (identical(part$mode, "waypoint")) {
      # Complex area: independent transects as a DJI waypoint mission, timed
      # photos on each survey line only (detour waypoints are transit).
      writeLines(waypoint_template_kml(
        part$transects, altitude, speed, photo_interval, profile
      ), file.path(temp_dir, "wpmz", "template.kml"))
      writeLines(waypoint_waylines_wpml(
        part$transects, altitude, speed, photo_interval, profile
      ), file.path(temp_dir, "wpmz", "waylines.wpml"))
    } else {
      writeLines(generate_template_kml(
        part$poly_df, altitude, speed, input$front_overlap, input$side_overlap, angle, profile
      ), file.path(temp_dir, "wpmz", "template.kml"))
      writeLines(generate_waylines_wpml(
        part$transects, altitude, speed, photo_interval, profile
      ), file.path(temp_dir, "wpmz", "waylines.wpml"))
    }
    zip::zip(
      zipfile = path,
      files = c("wpmz/template.kml", "wpmz/waylines.wpml"),
      root = temp_dir,
      mode = "mirror",
      include_directories = FALSE
    )
  }

  output$download_kmz <- downloadHandler(
    filename = function() {
      aircraft_key <- if (is.null(input$aircraft_type)) "mavic3e" else input$aircraft_type
      missions <- tryCatch(length(mission_plan()$parts), error = function(error) 1L)
      paste0(
        "seagrass_mapping_mission_", aircraft_key, "_",
        format(Sys.time(), "%Y%m%d_%H%M%S"), if (missions > 1) ".zip" else ".kmz"
      )
    },
    content = function(file) {
      # Require other parameters
      req(input$front_overlap, input$side_overlap)
      altitude <- mission_altitude()
      cam <- camera_params()
      profile <- aircraft_profile()
      speed <- mission_speed()
      angle <- if (is.null(input$transect_angle)) 0 else input$transect_angle
      plan <- mission_plan()

      # Check if transects were generated
      if (length(plan$parts) == 0) {
        message <- if (isTRUE(plan$restriction$changed)) {
          "No flyable survey area remains after removing land and no-fly zones."
        } else {
          "No transects generated. Check your polygon and parameters."
        }
        showNotification(message, type = "error", duration = 7)
        req(FALSE)  # Stop the download
      }

      # Calculate photo interval
      footprint_height_m <- cam$footprint_height_ratio * altitude
      effective_height_m <- footprint_height_m * (1 - input$front_overlap / 100)
      photo_interval <- effective_height_m / speed

      out_dir <- tempfile()
      dir.create(out_dir)
      on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
      aircraft_key <- if (is.null(input$aircraft_type)) "mavic3e" else input$aircraft_type
      kmz_names <- if (length(plan$parts) == 1) "mission.kmz" else sprintf(
        "seagrass_mapping_mission_%s_part%d_of_%d.kmz", aircraft_key,
        seq_along(plan$parts), length(plan$parts))
      for (i in seq_along(plan$parts)) {
        write_mission_kmz(plan$parts[[i]], file.path(out_dir, kmz_names[i]),
                          altitude, speed, photo_interval, angle, profile)
      }
      temp_out <- if (length(kmz_names) == 1) {
        file.path(out_dir, kmz_names)
      } else {
        bundle <- file.path(out_dir, "missions.zip")
        zip::zip(zipfile = bundle, files = kmz_names, root = out_dir, mode = "mirror")
        bundle
      }

      # Copy to the final destination. Only expose the completed export to an
      # integrated consumer after this final copy succeeds.
      copied <- file.copy(temp_out, file, overwrite = TRUE)
      if (!isTRUE(copied) || !file.exists(file)) {
        stop("Could not copy the KMZ to the download destination.")
      }
      kmz_exported(TRUE)
    }
  )
  
  # --- Litchi CSV Export Handler ---
  output$download_litchi_csv <- downloadHandler(
    filename = function() {
      paste0("litchi_mission_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    contentType = "text/csv",
    content = function(file) {
      poly_df <- drawn_polygon()
      
      # Require other parameters
      req(input$front_overlap, input$side_overlap)
      altitude <- mission_altitude()
      cam <- camera_params()
      speed <- mission_speed()
      angle <- if (is.null(input$transect_angle)) 0 else input$transect_angle
      
      # Planned route, after any land and no-fly restrictions (missions in turn)
      plan <- mission_plan()
      planned_transects <- unlist(lapply(plan$parts, `[[`, "transects"), recursive = FALSE)
      
      # Check if transects were generated
      if (length(planned_transects) == 0) {
        showNotification("No transects generated. Check your polygon and parameters.", type = "error", duration = 5)
        req(FALSE)  # Stop the download
      }
      
      # Calculate photo interval
      footprint_height_m <- cam$footprint_height_ratio * altitude
      effective_height_m <- footprint_height_m * (1 - input$front_overlap / 100)
      photo_interval <- effective_height_m / speed
      
      # Reorder transects based on start corner
      start_corner <- if (is.null(input$start_corner)) "top_left" else input$start_corner
      transects_ordered <- planned_transects
      
      # Flatten transects to waypoint list
      waypoints <- data.frame()
      waypoint_idx <- 1
      
      for (i in seq_along(transects_ordered)) {
        transect <- transects_ordered[[i]]
        n_points <- nrow(transect)
        
        # Calculate heading for this transect (direction from first to last point)
        if (n_points >= 2) {
          bearing <- geosphere::bearing(
            c(transect[1, 1], transect[1, 2]),
            c(transect[n_points, 1], transect[n_points, 2])
          )
          # Normalize bearing to 0-360
          if (bearing < 0) bearing <- bearing + 360
        } else {
          bearing <- 0
        }
        
        # Add all photo points in this transect
        for (j in 1:n_points) {
          wp <- data.frame(
            latitude = transect[j, 2],
            longitude = transect[j, 1],
            `altitude(m)` = altitude,
            `heading(deg)` = round(bearing),
            `curvesize(m)` = 0.2,
            rotationdir = 0,
            gimbalmode = 2,
            gimbalpitchangle = -90,
            actiontype1 = if (waypoint_idx == 1) 0 else -1,
            actionparam1 = if (waypoint_idx == 1) 10000 else 0,
            altitudemode = 0,
            `speed(m/s)` = speed,
            poi_latitude = 0,
            poi_longitude = 0,
            `poi_altitude(m)` = 0,
            poi_altitudemode = 0,
            photo_timeinterval = if (j < n_points) round(photo_interval, 1) else 0,  # Photo interval except at transect ends
            photo_distinterval = 0,
            check.names = FALSE
          )
          waypoints <- rbind(waypoints, wp)
          waypoint_idx <- waypoint_idx + 1
        }
        
        # Transition to next transect (if not last transect)
        # All waypoints in a transect keep the same heading (direction of the transect)
      }
      
      # Write CSV
      write.csv(waypoints, file, row.names = FALSE)
    }
  )

  # Module-facing integration contract. These values are intentionally returned
  # from the server so an enclosing Shiny app can compose this planner without
  # altering the standalone UI.
  list(
    aoi_wgs84 = handoff_aoi_wgs84,
    export_ready = handoff_export_ready,
    exported = kmz_exported,
    mission_summary = handoff_mission_summary
  )
}

# ==============================================================================
# Run the Application
# ==============================================================================
shinyApp(ui = ui, server = server)
