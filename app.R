# Seagrass Mapping Mission Planner
#
# This entry point composes the existing orthomapping and spot-check planners.
# The source applications remain independently runnable in their own folders.

library(shiny)
library(shinydashboard)

.integrated_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

# Source an app without allowing its final standalone shinyApp() expression to
# launch or replace this integrated application.  Functions retain this private
# environment as their closure, including their module-facing return contract.
# Land mask and airspace layers are loaded once and shared by both planners.
restrictions_dir <- file.path(.integrated_root, "restrictions")
.restrictions_env <- new.env(parent = globalenv())
.restrictions_env$restrictions_dir <- restrictions_dir
sys.source(file.path(restrictions_dir, "restrictions.R"), envir = .restrictions_env)
shared_restriction_data <- .restrictions_env$load_restriction_data(restrictions_dir)

capture_planner_app <- function(path) {
  app_env <- new.env(parent = globalenv())
  app_env$shinyApp <- function(...) invisible(NULL)
  app_env$restriction_data <- shared_restriction_data
  sys.source(path, envir = app_env)

  if (!is.function(app_env$server) || is.null(app_env$ui)) {
    stop("Planner source did not define both ui and server: ", path)
  }
  list(ui = app_env$ui, server = app_env$server, env = app_env)
}

.ns_value <- function(value, prefix) {
  if (is.null(value) || !is.character(value)) return(value)
  marker <- paste0(prefix, "-")
  ifelse(startsWith(value, marker), value, paste0(marker, value))
}

# Namespace all generated controls, labels, and common intra-page references.
# This is deliberately applied to the rendered tag tree rather than changing
# either standalone app, so their existing server code can run in moduleServer.
namespace_shiny_ui <- function(x, prefix) {
  if (inherits(x, "shiny.tag")) {
    attrs <- x$attribs
    for (field in intersect(names(attrs), c(
      "id", "for", "name", "data-for", "aria-labelledby", "aria-controls"
    ))) {
      if (is.character(attrs[[field]])) {
        attrs[[field]] <- .ns_value(attrs[[field]], prefix)
      }
    }
    for (field in intersect(names(attrs), c("href", "data-target"))) {
      value <- attrs[[field]]
      if (is.character(value) && nchar(value) > 1L && startsWith(value, "#")) {
        attrs[[field]] <- paste0("#", .ns_value(substring(value, 2L), prefix))
      }
    }
    if ("data-ns-prefix" %in% names(attrs)) {
      # Match conditionalPanel(..., ns = NS(prefix)): the expression retains
      # local input names and Shiny applies this namespace while evaluating it.
      attrs[["data-ns-prefix"]] <- paste0(prefix, "-")
    }
    x$attribs <- attrs
    x$children <- lapply(x$children, namespace_shiny_ui, prefix = prefix)
    return(x)
  }
  if (is.list(x)) {
    result <- lapply(x, namespace_shiny_ui, prefix = prefix)
    attributes(result) <- attributes(x)
    return(result)
  }
  x
}

.has_class <- function(tag, class_name) {
  inherits(tag, "shiny.tag") &&
    class_name %in% strsplit(tag$attribs$class %||% "", "\\s+")[[1]]
}

.inject_first <- function(x, predicate, child) {
  if (inherits(x, "shiny.tag") && predicate(x)) {
    x$children <- c(list(child), x$children)
    return(list(value = x, found = TRUE))
  }
  if (inherits(x, "shiny.tag")) {
    for (i in seq_along(x$children)) {
      result <- .inject_first(x$children[[i]], predicate, child)
      if (result$found) {
        x$children[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  } else if (inherits(x, "shiny.tag.list") || is.list(x)) {
    for (i in seq_along(x)) {
      result <- .inject_first(x[[i]], predicate, child)
      if (result$found) {
        x[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  }
  list(value = x, found = FALSE)
}

.set_first_sidebar_id <- function(x) {
  if (inherits(x, "shiny.tag") && .has_class(x, "sidebar-menu")) {
    # shinydashboard binds sidebar selection to this hidden child, not to the
    # surrounding <ul>. Recreate the structure produced by sidebarMenu(id=...).
    x$attribs$id <- NULL
    x$children <- c(
      x$children,
      list(tags$div(
        id = "spot-stage_tabs",
        class = "sidebarMenuSelectedTabItem",
        `data-value` = "null"
      ))
    )
    return(list(value = x, found = TRUE))
  }
  if (inherits(x, "shiny.tag")) {
    for (i in seq_along(x$children)) {
      result <- .set_first_sidebar_id(x$children[[i]])
      if (result$found) {
        x$children[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  } else if (inherits(x, "shiny.tag.list") || is.list(x)) {
    for (i in seq_along(x)) {
      result <- .set_first_sidebar_id(x[[i]])
      if (result$found) {
        x[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  }
  list(value = x, found = FALSE)
}

.set_integrated_title <- function(x) {
  if (inherits(x, "shiny.tag") && .has_class(x, "logo")) {
    x$children <- list("Seagrass Mapping Mission Planner")
    return(list(value = x, found = TRUE))
  }
  if (inherits(x, "shiny.tag")) {
    for (i in seq_along(x$children)) {
      result <- .set_integrated_title(x$children[[i]])
      if (result$found) {
        x$children[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  } else if (inherits(x, "shiny.tag.list") || is.list(x)) {
    for (i in seq_along(x)) {
      result <- .set_integrated_title(x[[i]])
      if (result$found) {
        x[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  }
  list(value = x, found = FALSE)
}

.group_spotcheck_sidebar <- function(x, instructions_menu, mapping_menu) {
  if (inherits(x, "shiny.tag") && .has_class(x, "sidebar-menu")) {
    is_menu_item <- vapply(
      x$children,
      function(child) inherits(child, "shiny.tag") && identical(child$name, "li"),
      logical(1)
    )
    spot_items <- x$children[is_menu_item]
    if (length(spot_items) == 0L) {
      stop("Could not locate the spot-check navigation items.")
    }

    spot_submenu <- do.call(
      tags$ul,
      c(list(class = "treeview-menu"), spot_items)
    )
    spot_group <- tags$li(
      class = "treeview workflow-stage-menu spotcheck-stage-menu",
      tags$a(
        href = "#",
        icon("binoculars"),
        tags$span("2. Spot-check planning"),
        tags$i(class = "fa fa-angle-left pull-right")
      ),
      spot_submenu
    )

    mapping_menu <- tagAppendAttributes(
      mapping_menu,
      class = "workflow-stage-menu orthomosaic-stage-menu"
    )
    x$children <- c(
      list(instructions_menu, mapping_menu, spot_group),
      x$children[!is_menu_item]
    )
    return(list(value = x, found = TRUE))
  }
  if (inherits(x, "shiny.tag")) {
    for (i in seq_along(x$children)) {
      result <- .group_spotcheck_sidebar(
        x$children[[i]], instructions_menu, mapping_menu
      )
      if (result$found) {
        x$children[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  } else if (inherits(x, "shiny.tag.list") || is.list(x)) {
    for (i in seq_along(x)) {
      result <- .group_spotcheck_sidebar(x[[i]], instructions_menu, mapping_menu)
      if (result$found) {
        x[[i]] <- result$value
        return(list(value = x, found = TRUE))
      }
    }
  }
  list(value = x, found = FALSE)
}

build_integrated_ui <- function(mapping_ui, spot_ui) {
  mapping_ui <- namespace_shiny_ui(mapping_ui, "mapping")
  spot_ui <- namespace_shiny_ui(spot_ui, "spot")

  mapping_tab <- tabItem(
    tabName = "mapping-stage",
    tags$style(HTML("\
      .main-header .logo { font-size: 15px; font-weight: 600; }\
      .sidebar-menu > li.workflow-stage-menu {\
        margin-top: 10px;\
        border-top: 1px solid rgba(255,255,255,0.18);\
      }\
      .sidebar-menu > li.workflow-stage-menu > a {\
        padding-top: 15px;\
        padding-bottom: 15px;\
        font-weight: 700;\
      }\
      .sidebar-menu > li.orthomosaic-stage-menu > a {\
        background: rgba(0,166,90,0.18);\
      }\
      .sidebar-menu > li.spotcheck-stage-menu > a {\
        background: rgba(0,115,183,0.22);\
      }\
      .spotcheck-stage-menu .treeview-menu > li > a {\
        padding-left: 36px;\
      }\
    ")),
    fluidRow(
      box(
        title = "Workflow status", status = "primary", solidHeader = TRUE, width = 12,
        uiOutput("mapping-workflow_status"),
        uiOutput("mapping-continue_control")
      )
    ),
    mapping_ui
  )
  mapping_menu <- menuItem(
    "1. Orthomosaic planning", tabName = "mapping-stage", icon = icon("map")
  )
  instructions_menu <- menuItem(
    "Instructions", tabName = "instructions", icon = icon("book-open")
  )
  instructions_tab <- tabItem(
    tabName = "instructions",
    fluidRow(
      box(
        title = "Seagrass Mapping Mission Planner", status = "primary",
        solidHeader = TRUE, width = 12,
        p(
          "Use this app to create an orthomosaic mission first, then build a ",
          "spot-check mission from the same boundary. You can also begin with ",
          "an orthomosaic plan made previously."
        ),
        tags$div(
          class = "alert alert-warning",
          strong("Before flying: "),
          "review the route in the flight app and confirm the aircraft, home point, ",
          "altitude reference, obstacle clearance, Return to Home height, battery ",
          "requirements, local rules, and weather."
        )
      )
    ),
    fluidRow(
      box(
        title = "Workflow A: Create both plans", status = "success",
        solidHeader = TRUE, width = 6,
        tags$ol(
          tags$li("Open 1. Orthomosaic planning."),
          tags$li("Draw the survey boundary on the map or import a KML polygon."),
          tags$li("Select Mavic 3E, Mavic 3M or Matrice 4E—the supported mechanical-shutter mapping aircraft. The Mavic 3M can capture RGB only, or RGB plus multispectral; the second option plans spacing on the narrower multispectral footprint and its 2 s minimum interval, so it flies slower."),
          tags$li("Set the required GSD or flight height and review the overlap settings."),
          tags$li("Review the calculated mission, then export the orthomosaic KMZ."),
          tags$li("Select Continue to 2. Spot-check plan. The boundary and aircraft selection transfer automatically."),
          tags$li("On Upload & Setup, confirm or change the spot-check export aircraft, altitude, and speed."),
          tags$li("Generate the sample points, create the optimized flight plan, review it, and download the required mission format.")
        )
      ),
      box(
        title = "Workflow B: Use an existing ortho plan", status = "info",
        solidHeader = TRUE, width = 6,
        tags$ol(
          tags$li("From 1. Orthomosaic planning, select Use existing orthomosaic plan."),
          tags$li("Upload the existing KML or DJI Pilot 2 KMZ boundary on Upload & Setup."),
          tags$li("Choose the correct aircraft in the separate Spot-check Export Aircraft dropdown."),
          tags$li("Set the spot-check flight altitude and speed."),
          tags$li("Continue through Point Generation, Flight Plan Generation, and Download."),
          tags$li("Import the exported mission into the intended flight application and complete the safety review before use.")
        ),
        p(
          class = "text-muted",
          "Changing the Stage 2 aircraft changes the DJI identifiers written to the spot-check export; it does not alter the existing orthomosaic mission."
        )
      )
    ),
    fluidRow(
      box(
        title = "Spot-check planning steps", status = "primary",
        solidHeader = TRUE, width = 12,
        tags$dl(
          tags$dt("Upload & Setup"),
          tags$dd("Load or confirm the boundary, aircraft, altitude, and speed."),
          tags$dt("Point Generation"),
          tags$dd("Choose the sampling method and generate or manually adjust the spot-check locations."),
          tags$dt("Flight Plan Generation"),
          tags$dd("Optimize and inspect the waypoint order and route."),
          tags$dt("Download"),
          tags$dd("Export for DJI Pilot 2 or Litchi, then validate the imported mission before flight.")
        )
      )
    )
  )

  result <- .set_integrated_title(spot_ui)
  if (!result$found) stop("Could not locate the dashboard title.")
  result <- .set_first_sidebar_id(result$value)
  if (!result$found) stop("Could not locate spot-check dashboard sidebar menu.")
  result <- .group_spotcheck_sidebar(
    result$value, instructions_menu, mapping_menu
  )
  if (!result$found) stop("Could not build the two-stage navigation menu.")
  result <- .inject_first(result$value, function(tag) .has_class(tag, "tab-content"), mapping_tab)
  if (!result$found) stop("Could not inject the orthomosaic dashboard tab.")
  result <- .inject_first(
    result$value,
    function(tag) .has_class(tag, "tab-content"),
    instructions_tab
  )
  if (!result$found) stop("Could not inject the instructions dashboard tab.")
  result$value
}

mapping_app <- capture_planner_app(file.path(.integrated_root, "orthomosaic_planner", "app.R"))
spot_app <- capture_planner_app(file.path(.integrated_root, "spotcheck_planner", "app.R"))

ui <- build_integrated_ui(mapping_app$ui, spot_app$ui)

server <- function(input, output, session) {
  mapping_state <- moduleServer("mapping", mapping_app$server)
  spot_state <- moduleServer("spot", spot_app$server)
  stage2_unlocked <- reactiveVal(FALSE)
  stage2_source <- reactiveVal(NULL)

  # Do not rely on shinydashboard's client-side choice of the initially active
  # tab after injecting Stage 1 into an already-built dashboard tag tree.
  session$onFlushed(function() {
    updateTabItems(session, "spot-stage_tabs", selected = "mapping-stage")
  }, once = TRUE)

  output$`mapping-workflow_status` <- renderUI({
    if (identical(stage2_source(), "transferred")) {
      div(class = "text-success", icon("check-circle"), " Mapping area transferred to Stage 2.")
    } else if (identical(stage2_source(), "existing")) {
      div(class = "text-info", icon("upload"), " Stage 2 ready for an existing orthomosaic plan.")
    } else if (isTRUE(mapping_state$exported())) {
      div(class = "text-success", icon("check-circle"), " Orthomosaic plan exported and ready for transfer.")
    } else {
      div(class = "text-muted", "Export the orthomosaic mission to unlock Stage 2.")
    }
  })
  output$`mapping-continue_control` <- renderUI({
    tagList(
      actionButton(
        "mapping-continue_to_spot", "Continue to 2. Spot-check plan",
        class = "btn-success", disabled = !isTRUE(mapping_state$exported())
      ),
      tags$span(" or "),
      actionButton(
        "mapping-use_existing_ortho", "Use existing orthomosaic plan",
        class = "btn-default"
      )
    )
  })

  observeEvent(input$`mapping-continue_to_spot`, {
    req(isTRUE(mapping_state$exported()))
    area <- mapping_state$aoi_wgs84()
    req(!is.null(area))
    summary <- mapping_state$mission_summary()
    aircraft <- if (is.null(summary)) NULL else summary$aircraft
    spot_state$set_mapping_area(area, aircraft = aircraft)
    stage2_unlocked(TRUE)
    stage2_source("transferred")
    updateTabItems(session, "spot-stage_tabs", selected = "setup")
  })

  observeEvent(input$`mapping-use_existing_ortho`, {
    spot_state$prepare_existing_mapping_area()
    stage2_unlocked(TRUE)
    stage2_source("existing")
    updateTabItems(session, "spot-stage_tabs", selected = "setup")
  })

  # A re-export is required if any mission-defining mapping input changes.
  observeEvent(mapping_state$exported(), {
    if (identical(stage2_source(), "transferred") && !isTRUE(mapping_state$exported())) {
      stage2_unlocked(FALSE)
      stage2_source(NULL)
      updateTabItems(session, "spot-stage_tabs", selected = "mapping-stage")
    }
  }, ignoreInit = TRUE)

  # Prevent direct navigation into any Stage 2 tab before a successful handoff.
  observeEvent(input$`spot-stage_tabs`, {
    selected <- input$`spot-stage_tabs`
    if (!isTRUE(stage2_unlocked()) &&
        !selected %in% c("mapping-stage", "instructions")) {
      updateTabItems(session, "spot-stage_tabs", selected = "mapping-stage")
    }
  }, ignoreInit = TRUE)
}

shinyApp(ui = ui, server = server)
