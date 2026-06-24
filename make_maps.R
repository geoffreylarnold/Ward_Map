require(leaflet)
require(httr)
require(sf)
require(ggplot2)
require(ggmap)
require(htmlwidgets)
library(ggthemes)
library(ggshadow)

ward_29 <- read_sf(GET("http://services1.arcgis.com/vdNDkVykv9vEWFX4/arcgis/rest/services/Allegheny_County_Election_Districts/FeatureServer/0/query?where=WARD_1%3D29+AND+MUNICODE_1+%3D+188&objectIds=&geometry=&geometryType=esriGeometryEnvelope&inSR=&spatialRel=esriSpatialRelIntersects&resultType=none&distance=0.0&units=esriSRUnit_Meter&outDistance=&relationParam=&returnGeodetic=false&outFields=*&returnGeometry=true&returnCentroid=false&returnEnvelope=false&featureEncoding=esriDefault&multipatchOption=xyFootprint&maxAllowableOffset=&geometryPrecision=&outSR=&defaultSR=&datumTransformation=&applyVCSProjection=false&returnIdsOnly=false&returnUniqueIdsOnly=false&returnCountOnly=false&returnExtentOnly=false&returnQueryGeometry=false&returnDistinctValues=false&cacheHint=false&collation=&orderByFields=&groupByFieldsForStatistics=&returnAggIds=false&outStatistics=&having=&resultOffset=&resultRecordCount=&returnZ=false&returnM=false&returnTrueCurves=false&returnExceededLimitFeatures=true&quantizationParameters=&sqlFormat=none&f=pgeojson&token=")) %>%
  st_transform(4326)

m <- leaflet(ward_29) %>%
  addTiles() %>%
  addPolygons(
    color = "black",
    fill = FALSE,
    popup = ~paste("District:", DISTRICT_1)
  )

saveWidget(m, file="/ward_map/index.html")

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
  geom_sf_text(
    data = ward_centroids,
    aes(label = DISTRICT_1),
    color = "orange",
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
  dpi = 300               # good print resolution
)

  
  

