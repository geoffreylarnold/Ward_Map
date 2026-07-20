require(leaflet)
require(httr)
require(sf)
require(ggplot2)
require(ggmap)
require(htmlwidgets)
library(ggthemes)
library(googlesheets4)
library(stringr)
library(dplyr)

gs4_auth(
  scopes = "https://www.googleapis.com/auth/spreadsheets.readonly"
)

ward_deets <- read_sheet("https://docs.google.com/spreadsheets/d/19jPnxOodMSNWmDcfTcxzi4ZPrDzQorMKiAPcfvXFGZY/") %>%
  filter(startsWith(Precinct, "W29")) %>%
  select(!c(`...6`, Key)) %>%
  mutate(DISTRICT_1 = str_replace(Precinct, "W29 D", ""),
         DISTRICT_1 = as.integer(DISTRICT_1),
         male_filled = case_when(is.na(Male) ~ 0,
                                 !is.na(Male) & Note %in% c("Vacant", "Reappointment", "Reappointments") ~ 0,
                                 !is.na(Male) ~ 1),
         female_filled = case_when(is.na(Female) ~ 0,
                                   !is.na(Female) & Note %in% c("Vacant", "Reappointment", "Reappointments") ~ 0,
                                   !is.na(Female) ~ 1),
         filled = female_filled + male_filled,
         color = case_when(filled == 2 ~ "purple",
                           female_filled == 1 ~ "cyan3",
                           male_filled == 1 ~ "orange",
                           filled == 0 ~ "grey"
                           ),
         text = case_when(filled == 2 ~ paste0("District: ", DISTRICT_1, "<br>Male Member: ", Male, "<br>Female Member: ", Female),
                           female_filled == 1 ~ paste0("District: ", DISTRICT_1, "<br>Male Member: Vacant<br>Female Member: ", Female),
                           male_filled == 1 ~ paste0("District: ", DISTRICT_1, "<br>Male Member: ", Male, "<br>Female Member: Vacant"),
                           filled == 0 ~ paste0("District: ", DISTRICT_1, "<br>Male Member: Vacant<br>Female Member: Vacant")
                          ),
         geom_text = case_when(filled == 2 ~ paste0("District :", DISTRICT_1, "\n Male Member: ", Male, "\n Female Member: ", Female),
                               female_filled == 1 ~ paste0(DISTRICT_1, "\n Male Member: Vacant\n Female Member: ", Female),
                               male_filled == 1 ~ paste0(DISTRICT_1, "\n Male Member: ", Male, "\n Female Member: Vacant"),
                               filled == 0 ~ paste0(DISTRICT_1, "\n Male Member: Vacant \n Female Member: Vacant")
                               )
         )

ward_29 <- read_sf(GET("http://services1.arcgis.com/vdNDkVykv9vEWFX4/arcgis/rest/services/Allegheny_County_Election_Districts/FeatureServer/0/query?where=WARD_1%3D29+AND+MUNICODE_1+%3D+188&objectIds=&geometry=&geometryType=esriGeometryEnvelope&inSR=&spatialRel=esriSpatialRelIntersects&resultType=none&distance=0.0&units=esriSRUnit_Meter&outDistance=&relationParam=&returnGeodetic=false&outFields=*&returnGeometry=true&returnCentroid=false&returnEnvelope=false&featureEncoding=esriDefault&multipatchOption=xyFootprint&maxAllowableOffset=&geometryPrecision=&outSR=&defaultSR=&datumTransformation=&applyVCSProjection=false&returnIdsOnly=false&returnUniqueIdsOnly=false&returnCountOnly=false&returnExtentOnly=false&returnQueryGeometry=false&returnDistinctValues=false&cacheHint=false&collation=&orderByFields=&groupByFieldsForStatistics=&returnAggIds=false&outStatistics=&having=&resultOffset=&resultRecordCount=&returnZ=false&returnM=false&returnTrueCurves=false&returnExceededLimitFeatures=true&quantizationParameters=&sqlFormat=none&f=pgeojson&token=")) %>%
  st_transform(4326) %>%
  left_join(ward_deets, by = "DISTRICT_1")

pal <- colorFactor(
  palette = unique(ward_29$color),
  domain = ward_29$color
)

ward_cent <- st_point_on_surface(ward_29)

m <- leaflet(ward_29) %>%
  addTiles(
    urlTemplate = "https://tiles.arcgis.com/tiles/vdNDkVykv9vEWFX4/arcgis/rest/services/Basemap_Raster_v4p0/MapServer/WMTS/tile/1.0.0/Basemap_Raster_v4p0/default/default028mm/{z}/{y}/{x}.png",
    options = tileOptions(tileSize = 256, minZoom = 9, maxZoom = 19),
    attribution = "Allegheny County GIS Division"
  ) %>%
  addPolygons(
    color = "black",
    opacity = 1,
    fillOpacity = 0.55,
    fillColor = ~pal(color),
    popup = ~paste(text)
  ) %>%
  addLabelOnlyMarkers(data = ward_cent,
                      label = ~DISTRICT_1,
                      labelOptions = labelOptions(noHide = TRUE,
                                                  textOnly = TRUE,
                                                  direction = "center"))

m

saveWidget(m, file="./docs/index.html")

bb <- st_bbox(ward_29)

pad <- 0.003

bbox_vec <- c(
  left   = bb[["xmin"]] - pad,
  bottom = bb[["ymin"]] - pad,
  right  = bb[["xmax"]] + pad,
  top    = bb[["ymax"]] + pad
)

base_map <- get_stadiamap(
  bbox = bbox_vec,
  zoom = 15,
  maptype = "stamen_toner"
)

ward_centroids <- st_centroid(ward_29)

ggmap(base_map) +
  geom_sf(data = ward_29,
          fill = NA, 
          color = "orange", 
          linewidth = 1.5,
          inherit.aes = FALSE) +
  geom_sf_label(
    data = ward_centroids,
    color = "orange",
    aes(label = DISTRICT_1),
    size = 5,            # adjust text size
    fontface = "bold",
    inherit.aes = FALSE) +
  theme_map()

ggsave(
  filename = "ward_29_map.pdf",
  plot = last_plot(),     # or replace with your plot object
  width = 8.5,
  height = 14,
  units = "in",
  dpi = 500               # good print resolution
)

  
  

