#' Build the fixed basemap behind the climate viewer's maps
#'
#' Downloads a handful of map tiles once (OpenStreetMap data, via a light
#' style), stitches them into one image covering the Lake Rotorua catchment cells
#' plus a margin, and writes `img/basemap.png` and `img/basemap.json` (the
#' bounding box and attribution) into the viewer folder. The viewer then draws
#' that picture under the climate cells; nothing is fetched when the page loads.
#'
#' Run by hand, not in the pipeline. Tiles belong to their providers: keep the
#' attribution the viewer shows, and do not re-run it more often than needed.
#'
#' @param viewer_dir the viewer folder
#' @param provider a `maptiles` provider name, e.g. "Esri.WorldGrayCanvas" (pale
#'   grey) or "OpenStreetMap" (standard OSM style). CARTO's free tiles now need a key.
#' @param zoom tile zoom level (12 is about 40 m per pixel here)
#' @param margin degrees added around the catchment cells
build_climate_basemap <- function(viewer_dir = here::here("website", "climate-viewer"),
                                  provider = "Esri.WorldGrayCanvas", zoom = 12, margin = 0.2) {
  man <- jsonlite::read_json(file.path(viewer_dir, "data", "climate", "manifest.json"),
                             simplifyVector = TRUE)
  ok <- as.logical(man$cells$catchment)
  bb <- c(xmin = min(man$cells$lon[ok]) - margin, xmax = max(man$cells$lon[ok]) + margin,
          ymin = min(man$cells$lat[ok]) - margin, ymax = max(man$cells$lat[ok]) + margin)
  ext <- sf::st_as_sfc(sf::st_bbox(bb, crs = 4326))
  r <- maptiles::get_tiles(ext, provider = provider, zoom = zoom, crop = TRUE,
                           cachedir = file.path(tempdir(), "tiles"))
  v <- terra::values(r); v[is.na(v)] <- 255
  img <- aperm(array(t(v[, 1:3]) / 255, dim = c(3, ncol(r), nrow(r))), c(3, 2, 1))
  dir.create(file.path(viewer_dir, "img"), showWarnings = FALSE)
  png::writePNG(img, file.path(viewer_dir, "img", "basemap.png"))
  ## bbox of the image in lon/lat (the corners of the web-mercator raster)
  corners <- terra::project(terra::vect(cbind(c(terra::xmin(r), terra::xmax(r)),
                                              c(terra::ymin(r), terra::ymax(r))),
                                        crs = terra::crs(r)), "EPSG:4326")
  cc <- terra::crds(corners)
  jsonlite::write_json(list(file = "img/basemap.png",
                            bbox = c(min(cc[, 1]), min(cc[, 2]), max(cc[, 1]), max(cc[, 2])),
                            attribution = switch(provider,
                              OpenStreetMap = "© OpenStreetMap contributors",
                              Esri.WorldGrayCanvas = "Tiles © Esri — Esri, DeLorme, NAVTEQ",
                              "© OpenStreetMap contributors © CARTO")),
                       file.path(viewer_dir, "img", "basemap.json"), auto_unbox = TRUE, digits = 6)
  if (exists("write_viewer_bundle", mode = "function")) write_viewer_bundle(viewer_dir)
  invisible(file.path(viewer_dir, "img", "basemap.png"))
}
