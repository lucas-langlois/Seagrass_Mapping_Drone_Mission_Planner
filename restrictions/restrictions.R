# Land exclusion and flight-restriction support shared by the orthomosaic and
# spot-check planners.
#
# airspace_check.R and land_mask.R are copied unchanged from the Megafauna
# Drone Survey Planner; this file adds the area-based helpers the seagrass
# planners need. The orthomosaic export is a DJI mapping2d template that Pilot 2
# regenerates from its polygon, so restrictions are applied to the survey
# polygon itself rather than only to the flight lines.
#
# Usage (from a planner's app.R):
#   restrictions_dir <- <folder containing this file>
#   source(file.path(restrictions_dir, "restrictions.R"), local = TRUE)
#   restriction_data <- load_restriction_data(restrictions_dir)

if (!exists("%||%", mode = "function")) `%||%` <- function(a, b) if (is.null(a)) b else a

# The spot-check planner turns s2 off, so lengths of lon/lat lines in
# check_airspace() come from lwgeom. Naming it here also lets deployment tools
# detect it.
if (!requireNamespace("lwgeom", quietly = TRUE)) {
  warning("Package 'lwgeom' is needed for the airspace check when s2 is off.")
}

source(file.path(restrictions_dir, "airspace_check.R"), local = TRUE)
source(file.path(restrictions_dir, "land_mask.R"), local = TRUE)
source(file.path(restrictions_dir, "waypoint_mission.R"), local = TRUE)

load_restriction_data <- function(dir) {
  data_dir <- file.path(dir, "data")
  data <- list(
    airspace = load_airspace_layer(
      file.path(data_dir, "airspace_au.geojson"),
      file.path(data_dir, "airspace_au_meta.json"),
      file.path(data_dir, "gbrmpa_exclusions.geojson")
    ),
    land = load_land_mask(
      file.path(data_dir, "land_mask", "australia_land_mask_from_dea.shp")
    )
  )
  data$overlays <- tryCatch(build_restriction_geojson(data$airspace),
                            error = function(error) list())
  data
}

# A lon/lat bounding box as a polygon with extra vertices along each edge, so
# it stays a close fit after projection.
restriction_bbox_polygon <- function(bbox_ll, n = 20) {
  b <- as.numeric(bbox_ll)[1:4]
  xs <- seq(b[1], b[3], length.out = n)
  ys <- seq(b[2], b[4], length.out = n)
  ring <- rbind(cbind(xs, b[2]), cbind(b[3], ys[-1]), cbind(rev(xs)[-1], b[4]),
                cbind(b[1], rev(ys)[-1]))
  sf::st_sfc(sf::st_polygon(list(ring)), crs = 4326)
}

# Which height limits apply at this altitude; zones with a lower limit apply
# only above it, so this is all the altitude dependence of the clipping.
zone_limits_key_for <- function(layer, altitude_m) {
  lower <- layer$lower_ft
  if (is.null(lower) || !is.numeric(altitude_m) || length(altitude_m) != 1 || is.na(altitude_m)) {
    return("none")
  }
  applies <- airspace_zone_applies(lower, altitude_m, layer$lower_ref)
  paste(sort(unique(paste(lower, layer$lower_ref)[applies])), collapse = ",")
}

restriction_local_crs <- function(lon, lat) {
  sprintf("+proj=aeqd +lat_0=%.8f +lon_0=%.8f +datum=WGS84 +units=m +no_defs", lat, lon)
}

# Land around a lon/lat bounding box, unioned and in `crs`. NULL when none.
restriction_land_near <- function(land, bbox_ll, crs) {
  if (is.null(land)) return(NULL)
  box <- sf::st_transform(restriction_bbox_polygon(bbox_ll), sf::st_crs(land))
  candidates <- land[lengths(sf::st_intersects(land, box)) > 0]
  if (!length(candidates)) return(NULL)
  # Crop first: the mainland is one large polygon.
  window <- sf::st_bbox(sf::st_buffer(box, 1000))
  near <- sf::st_union(suppressWarnings(sf::st_crop(candidates, window)))
  near <- sf::st_transform(near, crs)
  if (all(sf::st_is_empty(near))) NULL else sf::st_make_valid(near)
}

# No-fly and DJI GEO zones near a lon/lat bounding box at this flight height,
# buffered by margin_m and in `crs`. NULL when none.
restriction_zones_near <- function(layer, bbox_ll, altitude_m, crs, margin_m = 30) {
  if (is.null(layer)) return(NULL)
  zones <- airspace_forbidden_union(layer, as.numeric(bbox_ll), altitude_m)
  if (is.null(zones)) return(NULL)
  zones <- sf::st_transform(zones, crs)
  box <- sf::st_transform(restriction_bbox_polygon(bbox_ll), crs)
  window <- sf::st_bbox(sf::st_buffer(box, 2000 + margin_m))
  zones <- suppressWarnings(sf::st_crop(zones, window))
  if (all(sf::st_is_empty(zones))) return(NULL)
  sf::st_union(sf::st_buffer(zones, margin_m))
}

restriction_polygons <- function(geom) {
  empty <- sf::st_sfc(crs = sf::st_crs(geom))
  if (!length(geom) || all(sf::st_is_empty(geom))) return(empty)
  # A degenerate outline repairs to points or lines: no polygon area.
  types <- as.character(sf::st_geometry_type(geom))
  geom <- geom[types %in% c("POLYGON", "MULTIPOLYGON", "GEOMETRYCOLLECTION") &
                 !sf::st_is_empty(geom)]
  if (!length(geom)) return(empty)
  polys <- tryCatch(suppressWarnings(sf::st_collection_extract(geom, "POLYGON")),
                    error = function(e) empty)
  if (!length(polys)) return(sf::st_sfc(crs = sf::st_crs(geom)))
  suppressWarnings(sf::st_cast(polys, "POLYGON"))
}

restriction_area_m2 <- function(geom) {
  if (!length(geom) || all(sf::st_is_empty(geom))) 0 else sum(as.numeric(sf::st_area(geom)))
}

# Survey area left after removing land and no-fly zones.
#
# aoi: sf/sfc polygon(s) in any CRS (transformed to lon/lat).
# fill_land_holes: keep islands lying wholly inside the area (they are flown
#   over), so land never punches a hole into the survey polygon. No-fly zones
#   are always removed, holes included.
# Returns list(area = sfc of POLYGON in EPSG:4326 (may be empty),
#              area_local, crs, info).
restricted_survey_area <- function(aoi, data, exclude_land = TRUE, avoid_zones = TRUE,
                                   altitude_m = 120, margin_m = 30,
                                   fill_land_holes = FALSE, min_part_m2 = 25) {
  aoi <- sf::st_geometry(aoi)
  if (is.na(sf::st_crs(aoi))) sf::st_crs(aoi) <- 4326
  aoi <- sf::st_transform(aoi, 4326)
  centre <- colMeans(sf::st_coordinates(aoi)[, 1:2, drop = FALSE])
  crs <- restriction_local_crs(centre[1], centre[2])
  # Repair in a planar local CRS (GEOS), so a self-crossing or zero-area
  # outline drawn by hand is fixed instead of making s2 throw.
  aoi_projected <- sf::st_transform(aoi, crs)
  aoi_repaired <- !all(sf::st_is_valid(aoi_projected))
  aoi_local <- sf::st_make_valid(aoi_projected)
  aoi_local <- restriction_polygons(aoi_local)
  aoi_local <- if (length(aoi_local)) sf::st_union(aoi_local) else sf::st_sfc(crs = crs)
  bbox_ll <- sf::st_bbox(aoi)

  original_m2 <- restriction_area_m2(aoi_local)
  area <- aoi_local
  if (original_m2 <= 0) {
    info <- list(
      land_enabled = isTRUE(exclude_land), land_available = !is.null(data$land),
      zones_enabled = isTRUE(avoid_zones), zones_available = !is.null(data$airspace),
      original_m2 = 0, land_removed_m2 = 0, zones_removed_m2 = 0, remaining_m2 = 0,
      parts = 0L, holes = 0L, changed = FALSE, invalid_aoi = TRUE
    )
    empty <- sf::st_sfc(crs = crs)
    return(list(area = sf::st_transform(empty, 4326), area_local = empty, crs = crs, info = info))
  }
  land_removed_m2 <- 0
  zones_removed_m2 <- 0
  land_used <- isTRUE(exclude_land) && !is.null(data$land)
  zones_used <- isTRUE(avoid_zones) && !is.null(data$airspace)

  if (land_used) {
    land <- restriction_land_near(data$land, bbox_ll, crs)
    if (!is.null(land)) {
      area <- suppressWarnings(sf::st_difference(area, land))
      if (isTRUE(fill_land_holes)) {
        polys <- restriction_polygons(area)
        area <- sf::st_sfc(lapply(polys, function(p) sf::st_polygon(list(p[[1]]))), crs = crs)
        area <- sf::st_union(area)
      }
      land_removed_m2 <- max(0, original_m2 - restriction_area_m2(area))
    }
  }
  if (zones_used) {
    zones <- restriction_zones_near(data$airspace, bbox_ll, altitude_m, crs, margin_m)
    if (!is.null(zones)) {
      before <- restriction_area_m2(area)
      area <- suppressWarnings(sf::st_difference(area, zones))
      zones_removed_m2 <- max(0, before - restriction_area_m2(area))
    }
  }

  parts <- restriction_polygons(area)
  if (length(parts)) parts <- parts[as.numeric(sf::st_area(parts)) >= min_part_m2]
  holes <- if (length(parts)) sum(vapply(parts, function(p) length(p) - 1L, 0L)) else 0L
  info <- list(
    land_enabled = isTRUE(exclude_land), land_available = !is.null(data$land),
    zones_enabled = isTRUE(avoid_zones), zones_available = !is.null(data$airspace),
    original_m2 = original_m2,
    land_removed_m2 = land_removed_m2,
    zones_removed_m2 = zones_removed_m2,
    remaining_m2 = restriction_area_m2(parts),
    parts = length(parts),
    holes = holes,
    repaired = aoi_repaired,
    # A repaired (self-crossing) outline must not be used as drawn either.
    changed = (land_removed_m2 + zones_removed_m2) > 0.5 || aoi_repaired
  )
  list(area = sf::st_transform(parts, 4326), area_local = parts, crs = crs, info = info)
}

# Splits polygons with holes into hole-free pieces (a DJI mapping2d template
# carries a single outer ring). Each cut is a 0.2 m strip along the flight-line
# direction through a point inside the hole, so cut edges run parallel to the
# flight lines. parts: sfc of POLYGON in a metric CRS.
split_polygon_holes <- function(parts, angle_deg = 0, max_cuts = 500) {
  crs <- sf::st_crs(parts)
  theta <- angle_deg * pi / 180
  along <- c(sin(theta), cos(theta))
  queue <- as.list(parts)
  out <- list()
  cuts <- 0L
  while (length(queue)) {
    p <- queue[[1]]
    queue <- queue[-1]
    if (length(p) == 1L) {
      out <- c(out, list(sf::st_polygon(list(p[[1]]))))
      next
    }
    # Past the cut limit, leave the piece out rather than fill its no-fly
    # holes back in. Only reached with hundreds of zones inside one area.
    if (cuts >= max_cuts) next
    cuts <- cuts + 1L
    hole <- sf::st_polygon(list(p[[2]]))
    inside <- sf::st_coordinates(sf::st_point_on_surface(sf::st_sfc(hole, crs = crs)))[1, 1:2]
    bb <- sf::st_bbox(p)
    reach <- 2 * sqrt((bb[["xmax"]] - bb[["xmin"]])^2 + (bb[["ymax"]] - bb[["ymin"]])^2) + 10
    cut <- sf::st_buffer(sf::st_sfc(sf::st_linestring(rbind(inside - along * reach,
                                                             inside + along * reach)), crs = crs),
                         0.1, endCapStyle = "FLAT")
    pieces <- restriction_polygons(suppressWarnings(sf::st_difference(sf::st_sfc(p, crs = crs), cut)))
    pieces <- pieces[as.numeric(sf::st_area(pieces)) >= 1]
    queue <- c(queue, as.list(pieces))
  }
  sf::st_sfc(out, crs = crs)
}

# First straight leg between consecutive transects that enters `zones`
# (sfc in metric `crs`). Returns the midpoint of the leg's part inside the zone,
# in `crs`, or NULL when no leg enters.
first_crossing_leg_point <- function(transects, zones, crs) {
  if (is.null(zones) || length(transects) < 2) return(NULL)
  ends <- lapply(transects, function(m) as.matrix(m)[, 1:2, drop = FALSE])
  legs <- lapply(seq_len(length(ends) - 1L), function(i) {
    sf::st_linestring(rbind(ends[[i]][nrow(ends[[i]]), ], ends[[i + 1L]][1, ]))
  })
  legs <- sf::st_transform(sf::st_sfc(legs, crs = 4326), crs)
  hit <- which(lengths(sf::st_intersects(legs, zones)) > 0)
  if (!length(hit)) return(NULL)
  inside <- suppressWarnings(sf::st_intersection(legs[hit[1]], zones))
  lines <- tryCatch(suppressWarnings(sf::st_collection_extract(inside, "LINESTRING")),
                    error = function(e) sf::st_sfc(crs = crs))
  if (!length(lines) || all(sf::st_is_empty(lines))) {
    # The leg only touches the zone at a point: cut there.
    return(sf::st_coordinates(inside)[1, 1:2])
  }
  longest <- lines[which.max(as.numeric(sf::st_length(lines)))]
  sf::st_coordinates(sf::st_line_sample(longest, sample = 0.5))[1, 1:2]
}

# Splits a polygon (sfc POLYGON in a metric CRS) with a 0.2 m strip across the
# flight lines through `point`, so a flight line no longer runs on both sides
# of a zone. Returns sfc of POLYGON.
cut_polygon_across_lines <- function(polygon, point, angle_deg = 0) {
  crs <- sf::st_crs(polygon)
  theta <- angle_deg * pi / 180
  across <- c(cos(theta), -sin(theta))
  bb <- sf::st_bbox(polygon)
  reach <- 2 * sqrt((bb[["xmax"]] - bb[["xmin"]])^2 + (bb[["ymax"]] - bb[["ymin"]])^2) + 10
  cut <- sf::st_buffer(sf::st_sfc(sf::st_linestring(rbind(point - across * reach,
                                                           point + across * reach)), crs = crs),
                       0.1, endCapStyle = "FLAT")
  pieces <- restriction_polygons(suppressWarnings(sf::st_difference(polygon, cut)))
  pieces[as.numeric(sf::st_area(pieces)) >= 1]
}

# Runs check_airspace, reporting "not performed" instead of failing.
safe_check_airspace <- function(...) {
  tryCatch(check_airspace(...), error = function(error) {
    list(status = "not_performed",
         findings = data.frame(severity = character(), category = character(),
                               name = character(), detail = character()),
         data_label = paste("Airspace check failed:", conditionMessage(error)))
  })
}

# Plain-language summaries shared by both planners.
land_exclusion_text <- function(info) {
  if (!isTRUE(info$land_enabled)) return("Off")
  if (!isTRUE(info$land_available)) return("Land mask unavailable")
  if (info$land_removed_m2 <= 0.5) return("On, no land in the area")
  sprintf("On, %.2f ha of land removed", info$land_removed_m2 / 10000)
}

zone_exclusion_text <- function(info) {
  if (!isTRUE(info$zones_enabled)) return("Off")
  if (!isTRUE(info$zones_available)) return("Airspace data unavailable")
  if (info$zones_removed_m2 <= 0.5) return("On, no no-fly zones in the area")
  sprintf("On, %.2f ha inside no-fly zones removed", info$zones_removed_m2 / 10000)
}

airspace_findings_text <- function(result) {
  findings <- result$findings
  if (is.null(findings) || !nrow(findings)) return(character())
  label <- c(`dji-block` = "DJI will stop", `no-fly` = "CASA no-fly", caution = "Caution")
  sprintf("%s: %s. %s", label[findings$severity], findings$name, findings$detail)
}

# Restricted points: list(land, zone) of logicals, one per lon/lat point.
# Zones are buffered by margin_m, as for the survey area.
restricted_points <- function(lon, lat, data, exclude_land = TRUE, avoid_zones = TRUE,
                              altitude_m = 120, margin_m = 30) {
  n <- length(lon)
  out <- list(land = rep(FALSE, n), zone = rep(FALSE, n))
  if (!n) return(out)
  pad <- 0.002
  bbox_ll <- c(min(lon) - pad, min(lat) - pad, max(lon) + pad, max(lat) + pad)
  crs <- restriction_local_crs(mean(range(lon)), mean(range(lat)))
  pts <- sf::st_transform(sf::st_as_sf(data.frame(lon = lon, lat = lat),
                                       coords = c("lon", "lat"), crs = 4326), crs)
  if (isTRUE(exclude_land)) {
    land <- restriction_land_near(data$land, bbox_ll, crs)
    if (!is.null(land)) out$land <- lengths(sf::st_intersects(pts, land)) > 0
  }
  if (isTRUE(avoid_zones)) {
    zones <- restriction_zones_near(data$airspace, bbox_ll, altitude_m, crs, margin_m)
    if (!is.null(zones)) out$zone <- lengths(sf::st_intersects(pts, zones)) > 0
  }
  out
}

# Airspace overlays as GeoJSON text, one per overlay group, simplified for
# display (to 50 m; checks and clipping use the exact zones). Built once;
# GeoJSON layers are not removed by leaflet's
# clearShapes(), which the spot-check maps call often.
build_restriction_geojson <- function(layer, tolerance_m = 50) {
  if (is.null(layer)) return(list())
  severity <- airspace_severity[layer$category]
  styles <- list(
    list(group = airspace_gbrmpa_group, rows = layer$category == "gbrmpa_exclusion",
         color = "#1b5e20", weight = 2, fillColor = "#43a047", fillOpacity = 0.25, dashArray = NULL),
    list(group = airspace_caution_group, rows = severity %in% "caution",
         color = "#ffb300", weight = 2, fillColor = "#ffca28", fillOpacity = 0.18, dashArray = "6 4"),
    list(group = airspace_height_group, rows = layer$category == "controlled_approach_upper",
         color = "#0288d1", weight = 2, fillColor = "#4fc3f7", fillOpacity = 0.18, dashArray = "2 5"),
    list(group = airspace_nofly_group,
         rows = severity %in% "no-fly" &
           !layer$category %in% c("controlled_approach_upper", "gbrmpa_exclusion"),
         color = "#c62828", weight = 1.5, fillColor = "#e53935", fillOpacity = 0.15, dashArray = NULL),
    list(group = airspace_dji_group, rows = severity %in% "dji-block",
         color = "#6a1b9a", weight = 2, fillColor = "#8e24aa", fillOpacity = 0.3, dashArray = NULL)
  )
  lapply(Filter(function(style) any(style$rows), styles), function(style) {
    geom <- sf::st_zm(sf::st_geometry(layer)[style$rows])
    # Simplify in metres (Australian Albers), then back to lon/lat.
    geom <- sf::st_transform(sf::st_simplify(sf::st_transform(geom, 3577),
                                             preserveTopology = TRUE, dTolerance = tolerance_m), 4326)
    path <- tempfile(fileext = ".geojson")
    on.exit(unlink(path), add = TRUE)
    sf::st_write(sf::st_sf(geometry = geom), path, driver = "GeoJSON", quiet = TRUE,
                 layer_options = "COORDINATE_PRECISION=5")
    style$geojson <- paste(readLines(path, warn = FALSE), collapse = "")
    style$rows <- NULL
    style
  })
}

add_restriction_geojson <- function(map, overlays, layer) {
  if (!length(overlays)) return(map)
  for (style in overlays) {
    map <- leaflet::addGeoJSON(
      map, style$geojson, group = style$group, color = style$color, weight = style$weight,
      fillColor = style$fillColor, fillOpacity = style$fillOpacity, dashArray = style$dashArray,
      options = leaflet::pathOptions(interactive = FALSE)
    )
  }
  htmlwidgets::onRender(map, restriction_attribution_js(layer))
}

restriction_attribution_js <- function(layer) {
  if (is.null(layer)) return("function(el, x) {}")
  meta <- attr(layer, "airspace_meta")
  attribution <- paste0(
    "<span title='", htmltools::htmlEscape(airspace_data_label(layer)), "'>",
    "Airspace (advisory): openAIP CC BY-NC-SA, &copy; OpenStreetMap ODbL, DJI FlySafe, GBRMPA",
    " &middot; ", htmltools::htmlEscape(meta$downloaded %||% ""), "</span>")
  sprintf("function(el, x) { this.attributionControl.addAttribution(%s); }",
          jsonlite::toJSON(attribution, auto_unbox = TRUE))
}

# Makes the map's layer box collapsible, as in the Megafauna planner: it starts
# collapsed; click the "Map layers" header (or press Enter/Space) to toggle.
collapsible_layers_control <- function(map, label = "Map layers") {
  htmlwidgets::onRender(map, sprintf(
    "function(el, x) {
      var box = el.querySelector('.leaflet-control-layers');
      if (!box || box.querySelector('.layers-toggle')) return;
      var list = box.querySelector('.leaflet-control-layers-list');
      var head = document.createElement('div');
      head.className = 'layers-toggle';
      head.setAttribute('role', 'button');
      head.setAttribute('tabindex', '0');
      head.style.cssText = 'display:flex;justify-content:space-between;align-items:center;' +
        'gap:10px;font-weight:700;cursor:pointer;user-select:none;margin-bottom:4px;';
      head.innerHTML = '<span class=\"layers-toggle-label\">%s</span>' +
        '<span class=\"layers-toggle-icon\" style=\"font-size:12px;color:#555;\"></span>';
      box.insertBefore(head, box.firstChild);
      L.DomEvent.disableClickPropagation(head);
      var collapsed = true;
      function set(value) {
        collapsed = value;
        list.style.display = value ? 'none' : '';
        head.style.marginBottom = value ? '0' : '4px';
        head.querySelector('.layers-toggle-icon').textContent = value ? '\u25B8' : '\u25BE';
        head.setAttribute('aria-expanded', value ? 'false' : 'true');
        box.classList.toggle('layers-collapsed', value);
      }
      head.addEventListener('click', function () { set(!collapsed); });
      head.addEventListener('keydown', function (event) {
        if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); set(!collapsed); }
      });
      set(collapsed);
    }", label))
}

# "Updating plan…" badge over the visible map while the server recalculates,
# shown only after 300 ms so quick updates do not flicker (adapted from the
# Megafauna planner's www/busy-indicator.js). Inline, so it works both in the
# integrated app and when a planner runs on its own; installs only once when
# both planners' pages are combined.
busy_indicator_tags <- function() {
  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML("
      #plan-busy {
        position: absolute; top: 12px; left: 50%; transform: translateX(-50%);
        z-index: 1100; display: none; align-items: center; gap: 8px;
        padding: 6px 14px; border-radius: 16px; background: rgba(33, 33, 33, 0.85);
        color: #fff; font-size: 13px; font-weight: 600;
        box-shadow: 0 1px 6px rgba(0, 0, 0, 0.3); pointer-events: none;
      }
      #plan-busy.visible { display: flex; }
      .plan-busy-spinner {
        width: 14px; height: 14px; border: 2px solid rgba(255, 255, 255, 0.35);
        border-top-color: #fff; border-radius: 50%;
        animation: plan-busy-spin 0.8s linear infinite;
      }
      @keyframes plan-busy-spin { to { transform: rotate(360deg); } }
    ")),
    htmltools::tags$script(htmltools::HTML("
      $(function () {
        if (window.planBusyInstalled) return;
        window.planBusyInstalled = true;
        var badge = $('<div id=\"plan-busy\" role=\"status\" aria-live=\"polite\">' +
          '<span class=\"plan-busy-spinner\" aria-hidden=\"true\"></span>Updating plan\u2026</div>');
        var timer = null;
        function attach() {
          var map = $('.html-widget.leaflet:visible').first();
          if (map.length && !badge.parent().is(map)) map.append(badge);
        }
        $(document).on('shiny:busy', function () {
          if (timer) return;
          timer = setTimeout(function () { attach(); badge.addClass('visible'); }, 300);
        });
        $(document).on('shiny:idle', function () {
          clearTimeout(timer);
          timer = null;
          badge.removeClass('visible');
        });
      });
    "))
  )
}

# Resizable settings panel and a map that stays in view while the settings
# scroll (adapted from the Megafauna planner's sidebar-resize.js). Applies to
# every row with class "resizable-layout": its first column is the settings
# panel, its second holds the map. Drag the handle to resize; the width is
# kept in localStorage per layout; double-click the handle to reset. Below
# 768 px wide the default stacked layout is kept.
planner_layout_tags <- function() {
  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML("
      @media (min-width: 768px) {
        .resizable-layout { display: flex; align-items: flex-start; position: relative; }
        .resizable-layout::before, .resizable-layout::after { display: none; }
        .resizable-layout > div { float: none; }
        /* The map column follows the page while the settings scroll. */
        .resizable-layout > div:nth-child(2) { position: sticky; top: 10px; align-self: flex-start; }
        .skin-blue .resizable-layout > div:nth-child(2) { top: 60px; }
        /* shinydashboard's .wrapper uses overflow: hidden, which stops
           sticky elements inside it; clip hides the same sideways overflow
           without blocking sticky. */
        .skin-blue .wrapper { overflow-x: clip; overflow-y: visible; }
      }
      .planner-resizer {
        position: absolute; top: 0; bottom: 0; width: 8px; cursor: col-resize;
        z-index: 1000; border-radius: 4px;
      }
      .planner-resizer:hover, body.planner-resizing .planner-resizer {
        background: rgba(51, 122, 183, 0.35);
      }
      body.planner-resizing { cursor: col-resize; user-select: none; }
      body.planner-resizing .html-widget.leaflet { pointer-events: none; }
    ")),
    htmltools::tags$script(htmltools::HTML("
      $(function () {
        if (window.plannerLayoutInstalled) return;
        window.plannerLayoutInstalled = true;
        var minWidth = 260;
        function wide() { return window.innerWidth >= 768; }
        function setup(rowEl) {
          var row = $(rowEl);
          if (row.data('plannerLayout')) return row.data('plannerLayout');
          var side = row.children('div').eq(0), main = row.children('div').eq(1);
          if (!side.length || !main.length) return null;
          var key = 'planner-sidebar-width:' + (row.attr('id') || row.index('.resizable-layout'));
          var saved = null;
          try { saved = parseInt(window.localStorage.getItem(key), 10) || null; } catch (e) {}
          var handle = $('<div class=\"planner-resizer\" role=\"separator\" aria-orientation=\"vertical\" ' +
            'title=\"Drag to resize the panel. Double-click to reset.\"></div>').appendTo(row);
          function refreshMaps() {
            main.find('.html-widget.leaflet').each(function () {
              var w = window.HTMLWidgets && HTMLWidgets.find('#' + this.id);
              if (w && w.getMap) w.getMap().invalidateSize();
            });
          }
          function apply() {
            if (!row.is(':visible')) return;
            if (!wide() || saved === null) {
              side.css('width', ''); main.css('width', '');
            } else {
              var total = row.width();
              var width = Math.max(minWidth, Math.min(saved, total * 0.6));
              side.css('width', width + 'px'); main.css('width', (total - width) + 'px');
            }
            if (wide()) handle.show().css('left', (side.outerWidth() - 4) + 'px'); else handle.hide();
            refreshMaps();
          }
          handle.on('mousedown', function (event) {
            event.preventDefault();
            var left = row.offset().left;
            $('body').addClass('planner-resizing');
            $(document).on('mousemove.plannerResize', function (move) {
              saved = move.pageX - left; apply();
            });
            $(document).on('mouseup.plannerResize', function () {
              $(document).off('.plannerResize');
              $('body').removeClass('planner-resizing');
              try { window.localStorage.setItem(key, String(Math.round(saved))); } catch (e) {}
            });
          });
          handle.on('dblclick', function () {
            saved = null;
            try { window.localStorage.removeItem(key); } catch (e) {}
            apply();
          });
          row.data('plannerLayout', apply);
          return apply;
        }
        function applyAll() {
          $('.resizable-layout').each(function () { var a = setup(this); if (a) a(); });
        }
        $(window).on('resize', applyAll);
        // Rows on hidden dashboard tabs have no width until shown.
        $(document).on('shown.bs.tab shiny:visualchange', function () { setTimeout(applyAll, 50); });
        $(document).on('click', '.sidebar-menu a', function () { setTimeout(applyAll, 300); });
        applyAll();
        setTimeout(applyAll, 500);
      });
    "))
  )
}

# --- Independent transects for complex areas -------------------------------
# A DJI mapping mission joins its flight lines itself with straight legs, so on
# a concave area (headland, bay, a notch cut by a no-fly zone) those legs cross
# land or a zone. Such areas are exported instead as a DJI waypoint mission of
# independent transects (restrictions/waypoint_mission.R): the line pieces are
# flown block by block and any remaining leg detours round the obstacle, using
# route_around_zones() from airspace_check.R with an obstacle layer.

# Obstacles a connecting leg must not cross: no-fly and DJI GEO zones (when
# avoided) and land shrunk by land_inset_m (when excluded), so legs that only
# graze the shore do not count. Returns list(layer = sf in EPSG:4326 shaped
# like the airspace layer, core = sfc in `crs`), or NULL when there are none.
route_obstacles <- function(data, bbox_ll, crs, altitude_m, avoid_zones = TRUE,
                            exclude_land = TRUE, land_inset_m = 20) {
  pad <- 0.02
  bb <- as.numeric(bbox_ll)[1:4] + c(-pad, -pad, pad, pad)
  pieces <- list()
  if (isTRUE(avoid_zones) && !is.null(data$airspace)) {
    zones <- airspace_forbidden_union(data$airspace, bb, altitude_m)
    if (!is.null(zones)) pieces <- c(pieces, list(sf::st_transform(zones, crs)))
  }
  if (isTRUE(exclude_land) && !is.null(data$land)) {
    land <- restriction_land_near(data$land, bb, crs)
    if (!is.null(land)) {
      land <- restriction_polygons(sf::st_buffer(land, -land_inset_m))
      if (length(land)) pieces <- c(pieces, list(sf::st_union(land)))
    }
  }
  if (!length(pieces)) return(NULL)
  geom <- sf::st_make_valid(sf::st_union(do.call(c, pieces)))
  geom <- sf::st_union(restriction_polygons(geom))
  if (!length(geom) || all(sf::st_is_empty(geom))) return(NULL)
  # Detours are planned over the obstacle outline's corners; the raster-
  # derived coast has thousands. Simplifying by 10 m (land is already inset
  # 20 m) keeps the routing fast without letting a leg reach real land.
  geom <- sf::st_union(restriction_polygons(sf::st_simplify(geom, preserveTopology = TRUE, dTolerance = 10)))
  layer <- sf::st_sf(category = "prohibited", name = "Route obstacle", ident = "",
                     lower_ft = 0, lower_ref = "", limits = "",
                     geometry = sf::st_transform(geom, 4326))
  list(layer = layer, core = sf::st_buffer(geom, -2))
}

# Metres of the flown route (every waypoint in order, detours included) that
# lie inside `core`; separate missions are not joined.
route_metres_inside <- function(transects, core, crs, mission = NULL) {
  if (is.null(core) || length(transects) < 1) return(0)
  if (is.null(mission) || length(mission) != length(transects)) mission <- rep(1L, length(transects))
  total <- 0
  for (ix in split(seq_along(transects), mission)) {
    pts <- do.call(rbind, lapply(transects[ix], function(m) as.matrix(m)[, 1:2, drop = FALSE]))
    if (is.null(pts) || nrow(pts) < 2) next
    line <- sf::st_transform(sf::st_sfc(sf::st_linestring(pts), crs = 4326), crs)
    inside <- suppressWarnings(sf::st_intersection(line, core))
    if (length(inside) && !all(sf::st_is_empty(inside))) {
      total <- total + sum(as.numeric(sf::st_length(
        suppressWarnings(sf::st_collection_extract(inside, "LINESTRING")))))
    }
  }
  total
}
