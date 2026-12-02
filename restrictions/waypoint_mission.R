# DJI waypoint-mission export for complex areas, copied from the Megafauna
# Drone Survey Planner (app.R) with two renames so it does not clash with the
# orthomosaic planner's mapping2d writers: waypoint_template_kml ->
# waypoint_template_kml, waypoint_waylines_wpml -> waypoint_waylines_wpml.
# Transects are two-point survey lines; any leading rows are detour waypoints
# flown as transit, without photos (see route_around_obstacles).

# Build the zero-based waypoint records used by both DJI WPML files. Each
# transect retains its own start/end indexes so interval actions never include
# the connector leg to the next transect.
# Survey lines are straight two-point segments. When the route detours around a
# no-fly zone, the detour waypoints are put in front of the next survey line
# (see route_around_zones); they are flown as transit, without photos.
transect_lead_in <- function(m) max(0L, nrow(m) - 2L)
survey_segment <- function(m) {
  n <- nrow(m)
  m[max(1L, n - 1L):n, , drop = FALSE]
}

build_dji_waypoint_records <- function(transects) {
  waypoints <- list()
  transect_ranges <- vector("list", length(transects))
  waypoint_idx <- 0L

  for (i in seq_along(transects)) {
    transect <- transects[[i]]
    if (is.null(transect) || nrow(transect) < 2) next
    lead_in <- transect_lead_in(transect)
    start_idx <- waypoint_idx + lead_in

    for (j in seq_len(nrow(transect))) {
      waypoints[[length(waypoints) + 1L]] <- list(
        index = waypoint_idx,
        lng = transect[j, 1],
        lat = transect[j, 2],
        transect = i,
        is_transect_start = (j == lead_in + 1L),
        is_transect_end = (j == nrow(transect))
      )
      waypoint_idx <- waypoint_idx + 1L
    }

    transect_ranges[[i]] <- c(start = start_idx, end = waypoint_idx - 1L)
  }

  transect_ranges <- Filter(Negate(is.null), transect_ranges)
  if (length(waypoints) < 2L || length(transect_ranges) < 1L) {
    stop("At least one valid survey transect is required for DJI export.")
  }
  list(waypoints = waypoints, transect_ranges = transect_ranges)
}

# DJI WPML Common Elements specifies multipleTiming + takePhoto for repeated
# interval capture. The start/end indexes delimit one transect only.
generate_dji_interval_action_group <- function(group_id, start_index, end_index,
                                               photo_interval) {
  sprintf('
        <wpml:actionGroup>
          <wpml:actionGroupId>%d</wpml:actionGroupId>
          <wpml:actionGroupStartIndex>%d</wpml:actionGroupStartIndex>
          <wpml:actionGroupEndIndex>%d</wpml:actionGroupEndIndex>
          <wpml:actionGroupMode>sequence</wpml:actionGroupMode>
          <wpml:actionTrigger>
            <wpml:actionTriggerType>multipleTiming</wpml:actionTriggerType>
            <wpml:actionTriggerParam>%.2f</wpml:actionTriggerParam>
          </wpml:actionTrigger>
          <wpml:action>
            <wpml:actionId>0</wpml:actionId>
            <wpml:actionActuatorFunc>takePhoto</wpml:actionActuatorFunc>
            <wpml:actionActuatorFuncParam>
              <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
              <wpml:useGlobalPayloadLensIndex>1</wpml:useGlobalPayloadLensIndex>
            </wpml:actionActuatorFuncParam>
          </wpml:action>
        </wpml:actionGroup>',
    as.integer(group_id), as.integer(start_index), as.integer(end_index),
    photo_interval
  )
}

# Generate the editable waypoint template. This intentionally does not use a
# mapping2d template because DJI mapping missions reject zero-percent sidelap.
waypoint_template_kml <- function(transects, altitude, speed, photo_interval,
                                  drone_model) {
  if (is.null(drone_model$drone_enum) || is.null(drone_model$payload_enum)) {
    stop("A supported DJI drone model is required for KMZ export.")
  }
  records <- build_dji_waypoint_records(transects)
  waypoints <- records$waypoints
  ranges <- records$transect_ranges

  waypoint_xmls <- lapply(seq_along(waypoints), function(i) {
    wp <- waypoints[[i]]
    range_match <- which(vapply(ranges, function(x) x[["start"]] == wp$index, logical(1)))
    actions <- if (length(range_match) == 1L) {
      range <- ranges[[range_match]]
      generate_dji_interval_action_group(range_match - 1L, range[["start"]],
                                         range[["end"]], photo_interval)
    } else ""

    sprintf('      <Placemark>
        <Point><coordinates>%.10f,%.10f</coordinates></Point>
        <wpml:index>%d</wpml:index>
        <wpml:ellipsoidHeight>%.6f</wpml:ellipsoidHeight>
        <wpml:height>%.6f</wpml:height>
        <wpml:useGlobalHeight>1</wpml:useGlobalHeight>
        <wpml:useGlobalSpeed>1</wpml:useGlobalSpeed>
        <wpml:useGlobalHeadingParam>1</wpml:useGlobalHeadingParam>
        <wpml:useGlobalTurnParam>1</wpml:useGlobalTurnParam>
        <wpml:gimbalPitchAngle>-90</wpml:gimbalPitchAngle>%s
      </Placemark>', wp$lng, wp$lat, wp$index, altitude, altitude, actions)
  })
  waypoints_str <- paste(unlist(waypoint_xmls), collapse = "\n")

  timestamp_ms <- sprintf("%.0f", as.numeric(Sys.time()) * 1000)

  sprintf('<?xml version="1.0" encoding="UTF-8"?>
<kml xmlns="http://www.opengis.net/kml/2.2" xmlns:wpml="http://www.dji.com/wpmz/1.0.6">
  <Document>
    <wpml:author>Seagrass Mapping Mission Planner</wpml:author>
    <wpml:createTime>%s</wpml:createTime>
    <wpml:updateTime>%s</wpml:updateTime>
    <wpml:missionConfig>
      <wpml:flyToWaylineMode>safely</wpml:flyToWaylineMode>
      <wpml:finishAction>goHome</wpml:finishAction>
      <wpml:exitOnRCLost>goContinue</wpml:exitOnRCLost>
      <wpml:executeRCLostAction>goBack</wpml:executeRCLostAction>
      <wpml:takeOffSecurityHeight>20</wpml:takeOffSecurityHeight>
      <wpml:globalTransitionalSpeed>15</wpml:globalTransitionalSpeed>
      <wpml:globalRTHHeight>100</wpml:globalRTHHeight>
      <wpml:droneInfo>
        <wpml:droneEnumValue>%d</wpml:droneEnumValue>
        <wpml:droneSubEnumValue>%d</wpml:droneSubEnumValue>
      </wpml:droneInfo>
      <wpml:waylineAvoidLimitAreaMode>0</wpml:waylineAvoidLimitAreaMode>
      <wpml:payloadInfo>
        <wpml:payloadEnumValue>%d</wpml:payloadEnumValue>
        <wpml:payloadSubEnumValue>%d</wpml:payloadSubEnumValue>
        <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
      </wpml:payloadInfo>
    </wpml:missionConfig>
    <Folder>
      <wpml:templateType>waypoint</wpml:templateType>
      <wpml:templateId>0</wpml:templateId>
      <wpml:waylineCoordinateSysParam>
        <wpml:coordinateMode>WGS84</wpml:coordinateMode>
        <wpml:heightMode>relativeToStartPoint</wpml:heightMode>
        <wpml:globalShootHeight>%.6f</wpml:globalShootHeight>
        <wpml:positioningType>GPS</wpml:positioningType>
        <wpml:surfaceFollowModeEnable>0</wpml:surfaceFollowModeEnable>
      </wpml:waylineCoordinateSysParam>
      <wpml:autoFlightSpeed>%.1f</wpml:autoFlightSpeed>
      <wpml:gimbalPitchMode>usePointSetting</wpml:gimbalPitchMode>
      <wpml:globalWaypointHeadingParam>
        <wpml:waypointHeadingMode>followWayline</wpml:waypointHeadingMode>
        <wpml:waypointHeadingAngle>0</wpml:waypointHeadingAngle>
        <wpml:waypointPoiPoint>0.000000,0.000000,0.000000</wpml:waypointPoiPoint>
        <wpml:waypointHeadingPathMode>followBadArc</wpml:waypointHeadingPathMode>
      </wpml:globalWaypointHeadingParam>
      <wpml:globalWaypointTurnMode>toPointAndStopWithDiscontinuityCurvature</wpml:globalWaypointTurnMode>
      <wpml:globalUseStraightLine>1</wpml:globalUseStraightLine>
      <wpml:globalHeight>%.6f</wpml:globalHeight>
%s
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
    drone_model$drone_enum,
    drone_model$drone_sub_enum,
    drone_model$payload_enum,
    drone_model$payload_sub_enum,
    altitude,
    speed,
    altitude,
    waypoints_str,
    if (is.null(drone_model$lens_index)) "wide" else drone_model$lens_index
  )
}

waypoint_waylines_wpml <- function(transects, altitude, speed, photo_interval,
                                   drone_model) {
  if (is.null(drone_model$drone_enum) || is.null(drone_model$payload_enum)) {
    stop("A supported DJI drone model is required for KMZ export.")
  }
  records <- build_dji_waypoint_records(transects)
  waypoints <- records$waypoints
  ranges <- records$transect_ranges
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

  # Stop at every endpoint so the timed action range ends exactly at the end of
  # each transect before the aircraft starts the connector leg.
  for (i in seq_along(waypoints)) {
    waypoints[[i]]$turn_mode <- "toPointAndStopWithDiscontinuityCurvature"
    waypoints[[i]]$turn_dist <- 0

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
    range_match <- which(vapply(ranges, function(x) x[["start"]] == wp$index, logical(1)))
    actions <- if (length(range_match) == 1L) {
      range <- ranges[[range_match]]
      generate_dji_interval_action_group(range_match - 1L, range[["start"]],
                                         range[["end"]], photo_interval)
    } else ""
    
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
          <wpml:waypointGimbalPitchAngle>-90</wpml:waypointGimbalPitchAngle>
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
      <wpml:globalTransitionalSpeed>15</wpml:globalTransitionalSpeed>
      <wpml:globalRTHHeight>100</wpml:globalRTHHeight>
      <wpml:droneInfo>
        <wpml:droneEnumValue>%d</wpml:droneEnumValue>
        <wpml:droneSubEnumValue>%d</wpml:droneSubEnumValue>
      </wpml:droneInfo>
      <wpml:waylineAvoidLimitAreaMode>0</wpml:waylineAvoidLimitAreaMode>
      <wpml:payloadInfo>
        <wpml:payloadEnumValue>%d</wpml:payloadEnumValue>
        <wpml:payloadSubEnumValue>%d</wpml:payloadSubEnumValue>
        <wpml:payloadPositionIndex>0</wpml:payloadPositionIndex>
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
    drone_model$drone_enum,
    drone_model$drone_sub_enum,
    drone_model$payload_enum,
    drone_model$payload_sub_enum,
    mission_distance,
    mission_duration,
    speed,
    waypoints_str
  )
}
