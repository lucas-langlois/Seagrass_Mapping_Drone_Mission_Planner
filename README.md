# Seagrass Mapping Drone Mission Planner

An R Shiny app for planning seagrass drone surveys in two stages: an
orthomosaic mapping mission, then spot-check points inside the mapped area.
Missions export for DJI Pilot 2 (KMZ) and Litchi. Supported aircraft: DJI
Mavic 3E, Mavic 3M (RGB only, or RGB + multispectral) and Matrice 4E.

- **Online edition** (this folder): `shiny::runApp()`. Hosted at
  [shinyapps.io](https://lucas-langlois-jcu.shinyapps.io/Seagrass_Mapping_Mission_Planner/).
  Pushing to GitHub does not update the hosted app.
- **Offline basemap edition**: [`offline_basemap_version/`](offline_basemap_version/README.md)
  adds a local GeoTIFF basemap for planning without internet tile services.

Full documentation: [INTEGRATED_APP_README.md](INTEGRATED_APP_README.md).
Step-by-step guide: `SEAGRASS_MAPPING_MISSION_PLANNER_TUTORIAL.html`.
