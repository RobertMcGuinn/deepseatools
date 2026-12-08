##### Header #####
## author: Robert P. McGuinn, robert.mcguinn@noaa.gov, rpm@alumni.duke.edu
## startdate: 20261208
## purpose: manual map checker for 'sub' data frames

##### linkage #####
current_file <- rstudioapi::getSourceEditorContext()$path
filename <- basename(current_file)
print(filename)
github_path <- 'https://github.com/RobertMcGuinn/deepseatools/blob/master/code/'
github_link <- paste(github_path, filename, sep = '')
# browseURL(github_link)

##### packages #####
library(leaflet)
library(dplyr)
library(marmap)
library(raster)
library(terra)
library(sf)

##### make leaflet map #####
# --- 1. Prepare point data ---
sub_clean <- sub %>%
  mutate(
    Latitude = as.numeric(Latitude),
    Longitude = as.numeric(Longitude)
  ) %>%
  filter(!is.na(Latitude), !is.na(Longitude))

# Create a color palette for categorical values in Flag
# (Switch to colorNumeric() if Flag is continuous numeric)
pal <- colorFactor(
  palette = "Set1", # or a named vector like c("OK" = "#2ca02c", "Review" = "#ff7f0e", "Error" = "#d62728")
  domain = sub_clean$Flag,
  na.color = "#808080"
)

# Helper to format missing/NA values cleanly in HTML popups
fmt_field <- function(x) {
  ifelse(is.na(x) | as.character(x) == "", "N/A", as.character(x))
}

# Build HTML popup content for each row
popup_html <- paste0(
  "<strong>CatalogNumber:</strong> ", fmt_field(sub_clean$CatalogNumber), "<br/>",
  "<strong>Flag:</strong> ", fmt_field(sub_clean$Flag), "<br/>",
  "<strong>FlagReason:</strong> ", fmt_field(sub_clean$FlagReason), "<br/>",
  "<strong>Latitude:</strong> ", fmt_field(sub_clean$Latitude), "<br/>",
  "<strong>Longitude:</strong> ", fmt_field(sub_clean$Longitude), "<br/>",
  "<strong>DepthInMeters:</strong> ", fmt_field(sub_clean$DepthInMeters)
)

# --- 2. Fetch global bathymetry and extract vector depth contours ---
# res = 15 (arc-minutes) keeps world-scale contour rendering fast in Leaflet
cache_file <- "world_depth_contours_res15.rds"

if (file.exists(cache_file)) {
  contours_sf <- readRDS(cache_file)
} else {
  bathy_obj <- marmap::getNOAA.bathy(
    lon1 = -180, lon2 = 180,
    lat1 = -85,  lat2 = 85,
    resolution = 15,
    keep = TRUE
  )

  bathy_r <- terra::rast(marmap::as.raster(bathy_obj))
  ocean_r <- terra::clamp(bathy_r, lower = -11000, upper = 0, values = FALSE)

  contour_levels <- c(-200, -1000, -2000, -4000, -6000)
  contours_sf <- terra::as.contour(ocean_r, levels = contour_levels) %>%
    sf::st_as_sf() %>%
    mutate(
      depth_m = abs(as.numeric(level)),
      contour_label = paste0(depth_m, " m depth")
    )

  saveRDS(contours_sf, cache_file)
}

contour_pal <- colorNumeric(
  palette = "Blues",
  domain = contours_sf$depth_m,
  reverse = FALSE
)

# --- 3. Build and print the leaflet map with Esri labels ---
m <- leaflet(sub_clean) %>%
  addMapPane("labels", zIndex = 450) %>%
  addProviderTiles(
    providers$Esri.OceanBasemap,
    options = providerTileOptions(variant = "Ocean/World_Ocean_Base"),
    group = "Esri Ocean"
  ) %>%
  addPolylines(
    data = contours_sf,
    color = ~contour_pal(depth_m),
    weight = 1.2,
    opacity = 0.75,
    label = ~contour_label,
    popup = ~paste0("<strong>Depth Contour:</strong> ", depth_m, " m"),
    group = "Depth Contours"
  ) %>%
  addProviderTiles(
    providers$Esri.OceanBasemap,
    options = providerTileOptions(
      variant = "Ocean/World_Ocean_Reference",
      pane = "labels"
    ),
    group = "Esri Ocean Labels"
  ) %>%
  addCircleMarkers(
    lng = ~Longitude,
    lat = ~Latitude,
    color = ~pal(Flag),
    fillColor = ~pal(Flag),
    fillOpacity = 0.8,
    radius = 6,
    stroke = TRUE,
    weight = 1.5,
    popup = popup_html,
    group = "Observations"
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal,
    values = ~Flag,
    title = "Flag",
    opacity = 0.8
  ) %>%
  addLegend(
    position = "bottomleft",
    pal = contour_pal,
    values = contours_sf$depth_m,
    title = "Contour Depth (m)",
    opacity = 0.75
  ) %>%
  addLayersControl(
    baseGroups = c("Esri Ocean"),
    overlayGroups = c("Depth Contours", "Esri Ocean Labels", "Observations"),
    options = layersControlOptions(collapsed = FALSE)
  )

print(m)
