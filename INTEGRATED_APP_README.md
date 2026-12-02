# Seagrass Mapping Mission Planner

Run the combined application from this repository root:

```r
shiny::runApp()
```

Open `SEAGRASS_MAPPING_MISSION_PLANNER_TUTORIAL.html` in a web browser for the interactive end-to-end guide covering orthomosaic planning, the Stage 1-to-Stage 2 handoff, existing-plan uploads, spot-check planning, exports, verification, and the saved readiness checklist.

The sidebar includes an always-accessible **Instructions** tab, **1. Orthomosaic planning**, and a collapsible **2. Spot-check planning** menu. Configure and export the mapping mission in Stage 1, then select **Continue to 2. Spot-check plan**. The exported mapping AOI and selected aircraft are transferred directly into the spot-check planner, and its Upload, Point Generation, Flight Plan, Download, and Methods pages are grouped under the Stage 2 menu. Stage 2 has its own editable aircraft selector. To work from a plan created earlier, select **Use existing orthomosaic plan**, upload its boundary, and choose the export aircraft in Stage 2.

The planners offer only the mechanical-shutter mapping aircraft: **DJI Mavic 3E, Mavic 3M and Matrice 4E**. The Mavic 3M has two options: **RGB only**, and **RGB + multispectral**, which captures the RGB camera and the four multispectral bands (G, R, RE, NIR) together. In RGB + multispectral mode, line spacing and photo spacing use the narrower multispectral footprint (61.2° × 48.1°), and speed is limited by the multispectral 2 s minimum interval, so both image sets meet the chosen overlap. GSD planning remains based on the RGB camera; the multispectral GSD is shown alongside it. Orthomosaic planning starts in GSD mode at **1.00 cm/px** and calculates the appropriate height, footprint spacing, photo interval, and safe automatic mission speed from the selected RGB mapping camera. The selected aircraft and camera identifiers are written to both WPML files inside the exported KMZ and propagate to the spot-check planner.

Aircraft and camera identifiers were checked against the [DJI Developer Product Support enumeration table](https://developer.dji.com/doc/cloud-api-tutorial/en/overview/product-support.html); the Mavic 3M values (drone 77, sub-type 2; payload 68) come from the [DJI WPML common-element reference](https://developer.dji.com/doc/cloud-api-tutorial/en/api-reference/dji-wpml/common-element.html). Camera resolution, field of view, and minimum interval were checked against DJI's official [Mavic 3 Enterprise specifications](https://enterprise.dji.com/mavic-3-enterprise/specs), [Mavic 3 Multispectral specifications](https://enterprise.dji.com/mavic-3-m/specs) and [Matrice 4 Series specifications](https://enterprise.dji.com/matrice-4-series/specs).

Changing a mission-defining mapping setting after export revokes the handoff and returns the workflow to Stage 1; export again before continuing. Review all generated missions and aircraft safety settings before flight.

## Offline basemap edition

`offline_basemap_version/` runs this same planner with a local GeoTIFF basemap for planning without internet tile services. It loads this folder's `app.R`, so both editions share the planner code. See its [README](offline_basemap_version/README.md). It is excluded from shinyapps.io deployments.

## Land and restriction zones

Both planners now use the land mask and airspace layers from the Megafauna Drone Survey Planner. The modules `airspace_check.R` and `land_mask.R` and their data are copied, unchanged, into `restrictions/`. The seagrass-specific helpers are in `restrictions/restrictions.R`. The integrated app loads the data once and shares it between the two planners.

The maps show five advisory overlays, each switched on or off in the layer control: DJI GEO zones (purple), CASA no-fly zones (red), GBRMPA drone exclusion areas (green), CASA 300 ft zones (dotted blue) and CASA caution zones (dashed orange). The spot-check maps draw the zones simplified to 50 m. Clipping and checks always use the exact boundaries.

**Orthomosaic planning.** Two options under **Route Limits** are on by default:

- **Exclude land (DEA land mask)** removes land from the survey area. The mask follows the shoreline. In a spot check at the Cairns Esplanade, the intertidal mudflats were classed as water and stay in the survey. Check the clipped outline at your own site, and turn the option off if it removes target habitat. Islands lying wholly inside the area are kept and flown over.
- **Keep the mission out of no-fly zones** removes DJI GEO zones, CASA no-fly zones and GBRMPA exclusion areas at the current flight height, with a 30 m margin. Caution zones are not removed. The 300 ft outer approach paths are removed only above 91 m.

The restriction is applied to the survey polygon itself, not only to the flight lines. The export is a DJI mapping2d template, and Pilot 2 rebuilds the route from its polygon. The clipped polygon is drawn as a dashed cyan outline ("Survey area after restrictions"). A simple area exports as one DJI mapping mission, as before. A DJI mapping mission joins its flight lines with straight legs, so on a complex area (a headland, a bay, or a notch cut by a no-fly zone) those legs would cross land or the zone. Such an area is exported instead as **one DJI waypoint mission of independent transects**: each piece of a flight line is its own transect, the pieces are flown block by block, and any remaining leg detours around the land or zone via waypoints just outside it. The routing is the Megafauna planner's `route_around_zones()`, with land (inset 20 m, so legs that only graze the shore are allowed) added as an obstacle. Photos are timed on the survey lines only; dashed white lines on the map are transit. Pilot 2 flies a waypoint mission as a fixed route, so it cannot be edited there as a mapping area. Parts that could only be joined by a detour of more than 1.5 km become separate missions, exported as a ZIP with one KMZ per mission. The metrics panel shows the export type, the number of blocks and detours, and warns if any part of the route still crosses land or a zone.

**Spot-check planning.** The same two options sit under **Flight Parameters** on Upload & Setup. They apply at the spot-check altitude. Generated points are sampled only from the area clear of land and no-fly zones. Manually placed points on land or within 30 m of a no-fly zone are rejected. After the flight path is generated, the legs between points are checked against all zones, and any findings are shown on the Flight Plan and Download pages. Legs are checked, not rerouted: move or remove the affected points if a leg crosses a no-fly zone. Changing either option after points exist prompts you to generate them again.

Checked against DEA's 2024 intertidal extents at eight sites (Cairns, Townsville, Bowen, Hervey Bay, Moreton Bay, Broome, Darwin and Western Port), the land mask kept 96 of 98 intertidal sample points in the survey; the two it removed were low-confidence points near Pallarenda.

On wide screens, drag the edge between the settings panel and the map to resize the panel; the width is remembered in the browser, and a double-click on the edge resets it. The map stays in view while the settings scroll. This applies to orthomosaic planning and to the spot-check Point Generation and Flight Plan pages. Each map's layer list sits in a collapsible **Map layers** box, closed by default. While a plan recalculates for more than a moment, an **Updating plan…** badge shows on the map. The planner remembers recent results for the session, so returning to an earlier setting, or changing a display-only option, redraws without recalculating.

The check is advisory and is **not** CASA-verified. Before every flight, confirm the area in a CASA-verified drone safety app and in DJI FlySafe. The data sources, licences and limits are described in the Megafauna planner's README. They are openAIP (CC BY-NC-SA, non-commercial use), OpenStreetMap, OurAirports, DJI FlySafe, GBRMPA and Digital Earth Australia. To refresh the airspace data, run the build scripts from inside `restrictions/`:

```sh
cd restrictions
OPENAIP_API_KEY=your-key Rscript scripts/build_airspace_data.R
Rscript scripts/build_gbrmpa_exclusions.R
```

For deployment, deploy this repository root (not either child app directory) and include the `orthomosaic_planner/`, `spotcheck_planner/` and `restrictions/` directories. The combined app needs the union of the packages required by the two existing apps, including Shiny, shinydashboard, sf, s2, leaflet, leaflet.extras, shinyjs, dplyr, geosphere, zip, jsonlite, htmltools, and htmlwidgets.
