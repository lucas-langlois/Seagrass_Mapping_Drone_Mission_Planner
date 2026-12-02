# Seagrass Mapping Mission Planner - offline basemap edition
#
# Runs the same planner as the parent folder (the hosted shinyapps.io app) and
# adds a local GeoTIFF basemap for use without internet tile services. The
# planner code is not copied: this file loads ../app.R, so mission logic,
# aircraft profiles and restriction data stay in one place.
#
# Run from this folder with shiny::runApp().

options(shiny.maxRequestSize = Inf)

if (!requireNamespace("terra", quietly = TRUE) ||
    utils::packageVersion("terra") < "1.6.3") {
  stop("Local GeoTIFF basemaps require 'terra' 1.6-3 or newer: install.packages('terra')")
}
if (!requireNamespace("leafem", quietly = TRUE)) {
  stop("Local GeoTIFF basemaps require 'leafem': install.packages('leafem')")
}

library(shiny)
library(shinydashboard)

.offline_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
.planner_root <- normalizePath(file.path(.offline_dir, ".."), winslash = "/", mustWork = TRUE)
if (!file.exists(file.path(.planner_root, "app.R")) ||
    !dir.exists(file.path(.planner_root, "orthomosaic_planner"))) {
  stop("Run the offline edition from offline_basemap_version/ inside the planner folder.")
}

source(file.path(.offline_dir, "local_basemap.R"), local = TRUE)

# Load the hosted planner's ui and server without launching it. Its app.R
# resolves every path from the working directory, so load it from its folder.
.planner_env <- new.env(parent = globalenv())
.planner_env$shinyApp <- function(...) invisible(NULL)
local({
  old_wd <- setwd(.planner_root)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(.planner_root, "app.R"), envir = .planner_env)
})
if (is.null(.planner_env$ui) || !is.function(.planner_env$server)) {
  stop("The planner app.R did not define ui and server.")
}

offline_basemap_panel <- tags$div(
  id = "offline-basemap-panel",
  style = "padding: 10px 15px; color: #b8c7ce;",
  tags$h5(style = "color: #fff; margin-top: 4px;", icon("map"), " Offline basemap"),
  fileInput(
    "local_basemap_file",
    "Load local GeoTIFF tile(s)",
    multiple = TRUE,
    accept = c(".tif", ".tiff")
  ),
  actionButton(
    "clear_local_basemap",
    "Remove local basemap",
    icon = icon("times"),
    class = "btn-default btn-sm"
  ),
  tags$p(
    style = "margin-top: 8px; font-size: 12px;",
    "Shown on every planner map as the 'Local GeoTIFF' base layer. ",
    "Adjacent tiles must share CRS, resolution, pixel alignment and band count."
  ),
  tags$p(id = "local-basemap-status", style = "font-size: 12px;")
)
# Attach the browser libraries to the panel; Shiny moves them into <head>.
# Keeping the dashboard page as the top-level tag preserves its <body> classes.
offline_basemap_panel <- htmltools::attachDependencies(
  offline_basemap_panel,
  local_geotiff_page_dependencies(file.path(.offline_dir, "www")),
  append = TRUE
)

# Append the panel to the dashboard sidebar (<section class="sidebar">).
.append_to_sidebar <- function(x, child) {
  if (inherits(x, "shiny.tag")) {
    classes <- strsplit(x$attribs$class %||% "", "\\s+")[[1]]
    if (identical(x$name, "section") && "sidebar" %in% classes) {
      x$children <- c(x$children, list(child))
      return(list(value = x, found = TRUE))
    }
    for (i in seq_along(x$children)) {
      result <- .append_to_sidebar(x$children[[i]], child)
      if (result$found) {
        x$children[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  } else if (is.list(x)) {
    for (i in seq_along(x)) {
      result <- .append_to_sidebar(x[[i]], child)
      if (result$found) {
        x[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  }
  list(value = x, found = FALSE)
}

.sidebar_result <- .append_to_sidebar(.planner_env$ui, offline_basemap_panel)
if (!.sidebar_result$found) stop("Could not find the dashboard sidebar.")

ui <- .sidebar_result$value

server <- function(input, output, session) {
  .planner_env$server(input, output, session)

  attempt <- reactiveVal(0L)
  shinyjs::disable("clear_local_basemap")

  observeEvent(input$local_basemap_file, {
    files <- input$local_basemap_file
    req(files$datapath)
    attempt_id <- attempt() + 1L
    attempt(attempt_id)

    loaded <- tryCatch(
      withProgress(message = "Checking GeoTIFF tiles...", value = 0.3, {
        load_local_basemap_files(files$datapath)
      }),
      error = function(error) {
        showNotification(
          paste("Could not load local GeoTIFF:", conditionMessage(error)),
          type = "error", duration = 10
        )
        NULL
      }
    )
    if (is.null(loaded)) return()

    layers <- lapply(seq_along(loaded$source_files), function(index) {
      list(
        url = register_local_geotiff(
          session, loaded$source_files[[index]],
          paste0("local-geotiff-", attempt_id, "-", index)
        ),
        mins = as.list(as.numeric(loaded$display_ranges[[index]]$mins)),
        maxs = as.list(as.numeric(loaded$display_ranges[[index]]$maxs))
      )
    })
    session$sendCustomMessage("seagrassLocalBasemap", list(
      attemptId = attempt_id,
      layers = layers,
      bounds = as.list(loaded$bounds)
    ))
    shinyjs::enable("clear_local_basemap")
  }, ignoreInit = TRUE)

  observeEvent(input$local_basemap_status, {
    status <- input$local_basemap_status
    if (identical(status$state, "error") &&
        identical(as.integer(status$attemptId), attempt())) {
      showNotification(
        paste("Could not render local GeoTIFF:", status$message),
        type = "error", duration = 10
      )
    }
  })

  observeEvent(input$clear_local_basemap, {
    attempt(attempt() + 1L)
    session$sendCustomMessage("seagrassLocalBasemap", list(layers = list()))
    shinyjs::reset("local_basemap_file")
    shinyjs::disable("clear_local_basemap")
  })
}

shinyApp(ui = ui, server = server)
