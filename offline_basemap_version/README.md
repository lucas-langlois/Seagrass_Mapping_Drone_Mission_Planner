# Seagrass Mapping Mission Planner — offline basemap edition

This folder runs the same two-stage planner as the parent folder (orthomosaic
planning, then spot-check planning) and adds a local GeoTIFF basemap, so you
can plan without internet tile services: in the field, on a laptop, or where
satellite imagery is out of date.

The planner code is not duplicated. `app.R` here loads `../app.R`, so aircraft
profiles (including the Mavic 3M), mission exports and restriction layers are
the same in both editions. Keep this folder inside the planner folder.

The hosted shinyapps.io app is the parent folder. This folder is excluded from
deployments by `../.rscignore`.

## Install dependencies

```r
install.packages(c(
  "shiny", "shinydashboard", "shinyjs", "leaflet", "leaflet.extras",
  "geosphere", "dplyr", "sf", "zip", "htmlwidgets",
  "terra", "leafem", "testthat"
))
```

`terra` 1.6-3 or newer is required.

## Run

Open `Seagrass_Mapping_Mission_Planner_Offline.Rproj`, or set this folder as
the working directory, then run:

```r
shiny::runApp()
```

In the sidebar under **Offline basemap**, choose **Load local GeoTIFF tile(s)**
and select one file or several adjacent tiles. The imagery appears as the
**Local GeoTIFF** base layer on every planner map:

- the Stage 1 orthomosaic map
- the Stage 2 preview, point-generation and flight-plan maps, including maps
  in tabs you open later

Maps on screen when you load the files zoom to the imagery. Maps that already
show a survey area keep their view. Use the map's layer list to switch between
the local layer and the online layers, or **Remove local basemap** to drop it
from every map.

Notes:

- Files stay in Shiny's session upload folder and are not modified or reduced
  in resolution. The browser reads only the TIFF blocks needed for the view.
  Tiled GeoTIFFs or Cloud Optimised GeoTIFFs with overviews are fastest.
- Adjacent tiles must share CRS, pixel resolution, pixel alignment and band
  count. Three- or four-band images are shown as RGB(A).
- Online-only layers (Esri satellite, OpenStreetMap, DEA tide composites)
  stay blank without internet. Planning, land-mask clipping, airspace and
  GBRMPA checks and exports use local data and work offline.

To test with real imagery, put GeoTIFF tiles in `local_imagery/`. The folder is
excluded from Git.

## Test

From this folder, run:

```powershell
Rscript tests/testthat.R
```

The tests cover GeoTIFF validation, tile mosaics, the byte-range server used
for streaming, and the order in which the page loads the map libraries.
