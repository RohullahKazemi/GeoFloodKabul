# ==============================================================================
# ==============================================================================
#
#                             Western Kabul
#
# ==============================================================================
# ==============================================================================


library(terra)
library(sf)
library(whitebox)
library(jsonlite)

#install.packages("whitebox")

# ----------------------------
# #0 at current depth because there is no river existing and so 0 building 
#at 0 water level is at flood risk
# ----------------------------



library(terra)

setwd("/Users/rohullahkazimi/Documents/10_R/GeoFloodKabul")

dem <- terra::rast("data/dem.tif")

plot(dem)

water_depth <- dem
values(water_depth) <- 0


terra::global(water_depth, "min", na.rm = TRUE)

terra::global(water_depth, "max", na.rm = TRUE)

terra::compareGeom(dem, water_depth)

#save it
terra::writeRaster(
  water_depth,
  "data/water_depth.tif",
  overwrite = TRUE
)

# ----------------------------
# Section Title
# ----------------------------


# Run from the GeoFlood project directory. Change bbox and label to reuse.
library(sf); library(terra); library(elevatr); library(osmdata); library(jsonlite)
label <- "Regrishan Bazaar, West Kabul, Afghanistan"
  #"Regreshan Area, Western Kabul, Afghanistan"
bbox <- c(
  xmin = 69.03695,
  ymin = 34.49503,
  xmax = 69.06967,
  ymax = 34.52206
)

epsg <- 32642

n <- 180

aoi <- st_as_sfc(
  st_bbox(bbox, crs = 4326)
)

#dir.create('docs', showWarnings=FALSE); dir.create('data', showWarnings=FALSE)
#aoi <- st_as_sfc(st_bbox(bbox, crs=4326))

#lon <- mean(bbox[c('xmin','xmax')]); lat <- mean(bbox[c('ymin','ymax')]); zone <- min(60, floor((lon+180)/6)+1)
#epsg <- (if(lat>=0) 32600 else 32700)+zone
bounds <- st_bbox(st_transform(aoi, epsg))
#n <- 120L
raw <- get_elev_raster(st_as_sf(aoi), z=13, clip='tile', src='aws')
template <- rast(nrows=n,ncols=n,xmin=bounds[['xmin']],xmax=bounds[['xmax']],ymin=bounds[['ymin']],ymax=bounds[['ymax']],crs=paste0('EPSG:',epsg))
dem <- project(rast(raw),template,method='bilinear')
h <- as.numeric(values(dem)); if(any(!is.finite(h))) stop('Missing elevation values: try a smaller area or different DEM.')

writeRaster(dem,'data/dem.tif',overwrite=TRUE)
q <- function(key) osmdata_sf(add_osm_feature(opq(bbox=unname(bbox),timeout=120),key=key))
w <- q('waterway')$osm_lines

# Download buildings
b <- q("building")$osm_polygons

#didn't work so goigin with osm extract

# library(osmdata)
# 
# set_overpass_url(
#   "https://overpass.private.coffee/api/interpreter"
# )
# 
# get_overpass_url()
# 
# w <- opq(
#   bbox = unname(bbox),
#   timeout = 60
# ) |>
#   add_osm_feature(
#     key = "waterway",
#     value = "river"
#   ) |>
#   osmdata_sf()
# 
# w <- w$osm_lines
# 
# install.packages("osmextract")

library(osmextract)
library(sf)
library(terra)

# aoi <- st_as_sfc(
#   st_bbox(bbox, crs = 4326)
# )
# 
# dir.create("data", showWarnings = FALSE)

options(timeout = 2000)

#dowloaded the kabul case directly so no need for osmextract
# w <- oe_get(
#   place = "us/Arizona",
#   provider = "geofabrik",
#   layer = "lines",
#   boundary = aoi,
#   boundary_type = "clipsrc",
#   query = "SELECT * FROM lines
#            WHERE waterway IS NOT NULL",
#   download_directory = "data",
#   max_file_size = 2e9
# )
# #file.remove("data/geofabrik_arizona-latest.osm.pbf")
# nrow(w)

plot(st_geometry(w), col = "blue")

saveRDS(w, "/Users/rohullahkazimi/Documents/10_R/GeoFloodKabul/data/waterways.rds")

# ----------------------------
# download building data
# ----------------------------

library(osmextract)
library(sf)

options(timeout = 2000)

b <- osmextract::oe_get(
  place = "Afghanistan",
  provider = "geofabrik",
  layer = "multipolygons",
  boundary = aoi,
  boundary_type = "clipsrc",
  query = "SELECT * FROM multipolygons
           WHERE building IS NOT NULL",
  download_directory = "data",
  max_file_size = 2e9
)

b <- st_make_valid(b)
b <- b[!st_is_empty(b), ]

saveRDS(b, "/Users/rohullahkazimi/Documents/10_R/GeoFloodKabul/data/buildings.rds")

# Check number of buildings
nrow(b)

# Save final building dataset
saveRDS(b, "data/buildings.rds")

message("Total buildings: ", nrow(b))



w <- readRDS("/Users/rohullahkazimi/Documents/10_R/GeoFloodKabul/data/waterways.rds")
b <- readRDS("/Users/rohullahkazimi/Documents/10_R/GeoFloodKabul/data/buildings.rds")


# ----------------------------
# plot
# ----------------------------

library(terra)

plot(dem, col = terrain.colors(100),
     main = "Terrain, Buildings and Waterways")

plot(
  st_geometry(st_transform(b, crs(dem))),
  col = "gray40",
  border = NA,
  add = TRUE
)

plot(
  st_geometry(st_transform(w, crs(dem))),
  col = "blue",
  lwd = 2,
  add = TRUE
)






cx <- mean(bounds[c('xmin','xmax')]); cy <- mean(bounds[c('ymin','ymax')]); dx <- res(dem)[1]; dy <- res(dem)[2]
# Rivers are displayed as linework; use DEM samples along mapped waterways as a rough datum.
lines <- list(); samples <- numeric()
if(!is.null(w) && nrow(w)>0){
  w <- suppressWarnings(st_intersection(st_transform(w,epsg),st_transform(aoi,epsg)))
  w <- suppressWarnings(st_cast(st_collection_extract(w,'LINESTRING'),'LINESTRING'))
  for(i in seq_len(nrow(w))){
    p <- st_coordinates(w[i,])[,1:2,drop=FALSE]
    if(nrow(p)<2) next
    lines[[length(lines)+1]] <- unname(cbind(p[,1]-cx,cy-p[,2]))
    dense <- st_line_sample(st_geometry(w[i,]),density=1/max(dx,dy))
    if(length(dense) && !all(st_is_empty(dense))) {
      xy <- st_coordinates(dense)[,1:2,drop=FALSE]; samples <- c(samples,terra::extract(dem,xy)[,1])
    }
  }
}
if(!any(is.finite(samples))) stop('No usable mapped waterway samples; choose a river area or supply a surveyed reference level.')
ref <- median(samples[is.finite(samples)])
# Optional: replace ref with a known local water-surface elevation in the DEM vertical datum.
base <- min(h); buildings <- list()
if(!is.null(b) && nrow(b)>0){
  b <- st_transform(st_make_valid(b),epsg)
  pts <- suppressWarnings(st_point_on_surface(b)); xy <- st_coordinates(pts)[,1:2,drop=FALSE]
  cells <- cellFromXY(dem,xy); areas <- as.numeric(st_area(b))
  for(i in which(!is.na(cells) & is.finite(areas) & areas>0)){
    buildings[[length(buildings)+1]] <- list(x=xy[i,1]-cx,z=cy-xy[i,2],e=h[cells[i]]-base,size=max(4,min(40,sqrt(areas[i]))),height=8)
  }
}
out <- list(label=label,synthetic=FALSE,rows=n,cols=n,dx=dx,dz=dy,heights=h-base,reference=ref-base,datum=ref,buildings=buildings,waterways=lines)
write_json(out,'/Users/rohullahkazimi/Documents/10_R/GeoFloodKabul/docs/terrain.json',auto_unbox=TRUE,digits=4)
message('Saved docs/terrain.json. Building heights and shapes are approximations; flood extent is a static elevation-threshold scenario.')



# ----------------------------
# Try the server
# ----------------------------

install.packages("servr")

setwd("/Users/rohullahkazimi/Documents/10_R/GeoFloodKabul")


servr::httd(
  "docs",
  browser = TRUE,
  port = 4322,
  daemon = TRUE
)

#=========
#validation
#=========

building_elev <- vapply(
  buildings,
  function(x) x$e,
  numeric(1)
)

stages <- c(0, 0.5, 1, 2, 3, 5, 10)

results <- data.frame(
  water_stage_m = stages,
  exposed_buildings = sapply(
    stages,
    function(s) {
      sum(building_elev < (ref - base + s))
    }
  )
)

results$exposed_pct <- round(
  results$exposed_buildings / length(buildings) * 100,
  2
)

print(results)


plot(
  results$water_stage_m,
  results$exposed_buildings,
  type = "b",
  pch = 19,
  col = "steelblue",
  lwd = 2,
  xlab = "Water stage rise (m)",
  ylab = "Potentially exposed buildings",
  main = "Western Kabul - Flood Exposure"
)

grid()
