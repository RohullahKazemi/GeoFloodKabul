library(sf)
library(terra)
library(jsonlite)

# EDIT THESE SCENARIO PARAMETERS, THEN SOURCE THIS FILE AGAIN
rain_mm_h <- 50
hours <- 1.5
runoff <- 0.6
snapshot_seconds <- 60
playback_seconds <- 30
display_max_m <- 3
stopifnot(is.finite(rain_mm_h), rain_mm_h >= 0, is.finite(hours), hours > 0,
          is.finite(runoff), runoff >= 0, runoff <= 1,
          snapshot_seconds >= 30, snapshot_seconds %% 30 == 0, playback_seconds > 0)
dir.create('docs', showWarnings=FALSE)
label <- 'Regrishan Bazaar, West Kabul, Afghanistan'
dem <- rast('data/dem.tif')
b <- readRDS('data/buildings.rds')
stopifnot(nlyr(dem)==1, !is.lonlat(dem), st_crs(crs(dem)) == st_crs(32642))
h <- as.numeric(values(dem)); stopifnot(all(is.finite(h)))
base <- min(h); nr <- nrow(dem); nc <- ncol(dem)
dx <- res(dem)[1]; dz <- res(dem)[2]
cx <- (xmin(dem)+xmax(dem))/2; cy <- (ymin(dem)+ymax(dem))/2
water_depth <- rast(dem); values(water_depth) <- 0
writeRaster(water_depth,'data/water_depth.tif',overwrite=TRUE)
b <- st_transform(st_make_valid(b), st_crs(crs(dem)))
b <- b[!st_is_empty(b),]
b <- suppressWarnings(st_collection_extract(b,'POLYGON'))
# Keep one representative location per mapped footprint; avoid splitting multipolygons.
pts <- suppressWarnings(st_point_on_surface(b))
xy <- st_coordinates(pts)[,1:2,drop=FALSE]
cells <- cellFromXY(dem,xy); areas <- as.numeric(st_area(b))
valid <- which(!is.na(cells) & is.finite(areas) & areas>0)
buildings <- lapply(valid,function(i) list(x=xy[i,1]-cx,z=cy-xy[i,2],e=h[cells[i]]-base,size=max(4,min(40,sqrt(areas[i]))),height=8,cell=as.integer(cells[i]-1)))
# No assumed river water level. Waterways are not rendered as water.
out <- list(label=label,synthetic=FALSE,model='pluvial-v2',rows=nr,cols=nc,dx=dx,dz=dz,heights=h-base,reference=0,datum=base,initialDepth=rep(0,length(h)),buildings=buildings,waterways=list())
message('Exported ',length(buildings),' mapped buildings; initial water depth = 0 m.')
# Optional R reference implementation of the same conceptual routing as the browser.
# 30-second steps, uniform effective rain, four-neighbor redistribution, closed boundary.
run_scenario <- function(rain_mm_h=50, hours=1.5, runoff=0.6, snapshot=NULL) {
  stopifnot(rain_mm_h>=0,hours>=0,runoff>=0,runoff<=1)
  depth <- numeric(length(h)); ground <- h-base
  ids <- seq_along(h); rr <- (ids-1L)%/%nc; cc <- (ids-1L)%%nc
  edges <- rbind(cbind(ids[cc<nc-1],ids[cc<nc-1]+1L),cbind(ids[rr<nr-1],ids[rr<nr-1]+nc))
  a <- edges[,1]; z <- edges[,2]; dt <- 30
  if (!is.null(snapshot)) snapshot(depth, 0)
  for (step in seq_len(ceiling(hours*3600/dt))) {
    seconds <- min(dt,hours*3600-(step-1)*dt)
    depth <- depth+rain_mm_h/1000*seconds/3600*runoff
    diff <- (ground[a]+depth[a])-(ground[z]+depth[z]); src <- ifelse(diff>0,a,z); dst <- ifelse(diff>0,z,a)
    flux <- pmin(abs(diff)*0.125,depth[src]*0.2)*seconds/dt
    delta <- numeric(length(h)); sums <- rowsum(c(-flux,flux),c(src,dst),reorder=FALSE)
    delta[as.integer(rownames(sums))] <- sums[,1]
    depth <- pmax(0,depth+delta)
    elapsed <- min(step*dt,hours*3600)
    if (!is.null(snapshot) && (step*dt %% snapshot_seconds == 0 || elapsed >= hours*3600)) snapshot(depth, elapsed)
  }
  r <- rast(dem); values(r) <- depth
  list(depth=r,volume_m3=sum(depth)*dx*dz,area_km2=sum(depth>=0.01)*dx*dz/1e6,exposed=sum(depth[cells[valid]]>=0.1))
}

# Precompute playback frames in R, preserving actual depths above 3 m.
# Binary format: little-endian float32, row-major raster cells per frame.
times <- numeric(); metrics <- list()
con <- file("docs/flood_frames.bin.tmp", "wb")
result <- tryCatch(run_scenario(rain_mm_h, hours, runoff, snapshot=function(depth, seconds) {
  writeBin(as.numeric(depth), con, size=4L, endian="little")
  times <<- c(times, seconds)
  metrics[[length(metrics)+1L]] <<- list(area_km2=sum(depth >= 0.01)*dx*dz/1e6,
    exposed=sum(depth[cells[valid]] >= 0.1), maxDepth=max(depth), volume_m3=sum(depth)*dx*dz,
    over3=sum(depth > 3)*dx*dz/1e6)
}), finally=close(con))
expected <- rain_mm_h/1000*hours*runoff*length(h)*dx*dz
stopifnot(abs(result$volume_m3-expected) <= max(1e-5,expected*1e-8),
          file.info("docs/flood_frames.bin.tmp")$size == length(times)*length(h)*4)
stopifnot(file.rename("docs/flood_frames.bin.tmp", "docs/flood_frames.bin"))
out$scenario <- list(rain_mm_h=rain_mm_h,hours=hours,runoff=runoff,
  playbackSeconds=playback_seconds,displayMax=display_max_m,times=times,metrics=metrics,
  frameFile="flood_frames.bin")
write_json(out,'docs/terrain.json',auto_unbox=TRUE,digits=9)
message("Frames exported: ",length(times),"; actual maximum final depth: ",round(global(result$depth,"max")[[1]],3)," m")
message("Water balance check passed. Closed boundaries; not a calibrated flood forecast.")



# ----------------------------
# data check
# ----------------------------
library(jsonlite)

d <- fromJSON("docs/terrain.json")

check <- data.frame(
  minutes = d$scenario$times / 60,
  max_depth_m = d$scenario$metrics$maxDepth,
  flooded_area_km2 = d$scenario$metrics$area_km2,
  exposed_buildings = d$scenario$metrics$exposed
)

print(check)

plot(
  check$minutes,
  check$max_depth_m,
  type = "l",
  lwd = 3,
  col = "steelblue",
  xlab = "Simulation time (minutes)",
  ylab = "Maximum water depth (m)",
  main = "Flood Development Over Time"
)

grid()
# ----------------------------
# display
# ----------------------------

servr::daemon_stop_all()

servr::httd(
  "docs",
  browser = TRUE,
  port = 4330,
  daemon = TRUE
)

servr::httd(
  "docs",
  browser = TRUE,
  port = 4328,
  daemon = TRUE
)
