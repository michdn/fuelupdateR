#' Clip a SpatRaster by an area of interest
#'
#' `clip_by_aoi` returns a SpatRaster that has been clipped/cropped to a
#' SpatVector (an area of interest), extending the initial raster if needed
#' with NAs and giving a warning, rather than failing with an error. It is
#' designed for use with fuel or fuel vegetation rasters but can be
#' more generally used.
#'
#' @param rast A SpatRaster
#' @param aoi A SpatVector
#' @param mask Logical. Should the aoi be used to mask the raster? Passed to terra::crop()
#'
#' @returns A SpatRaster
#'
#' @export
#' @examples
#' library(terra)
#' r_full <- terra::rast(system.file("ex/elev.tif", package = "terra"))
#' v_full <- terra::vect(system.file("ex/lux.shp", package = "terra"))
#' v <- terra::subset(v_full, v_full$"NAME_2" == "Clervaux")
#' clip_by_aoi(rast = r_full, aoi = v, mask = TRUE)
#'
clip_by_aoi <- function(rast, aoi, mask = TRUE) {
  ## first check if AOI is covered by raster
  ##  if not, extend() first (so has NAs rather than failing)
  # switch to sf to use st_covered_by()
  aoi_ext_sf <- terra::ext(aoi) %>% terra::vect() %>% sf::st_as_sf()
  rast_ext_sf <- terra::ext(rast) %>% terra::vect() %>% sf::st_as_sf()
  # covered_by returns sparse geometry binary predicate, extracting TRUE/FALSE
  if (as.matrix(sf::st_covered_by(aoi_ext_sf, rast_ext_sf))[1, 1]) {
    # if true, then aoi in within/boundary of raster, and do not need to extend
    rast_to_clip <- rast
  } else {
    # if false, then extend the raster to aoi before clipping
    # this adds NAs rather than failing with an error
    rast_to_clip <- terra::extend(rast, aoi)
    # Return warning message
    warning("The AOI had larger extents than the raster.")
  }
  # default is to clip & mask raster just to AOI boundaries
  # but can also just do EXTENT if needed
  # DEVELOPER NOTE: Using safe "two-step" method because
  #  older versions of terra had issues with masking from large rasters with
  #  small AOIs. (Would get mask back instead of values.)
  #  And more recent versions didn't limit extent with only mask=TRUE step
  # DEVELOPER NOTE 2 : crop() default is touches = TRUE
  #  (any pixel even touched by boundary).
  rast_clip <- terra::crop(rast_to_clip, aoi, mask = FALSE)
  if (mask) {
    # this will be safe two-step crop, by using the previous result
    rast_clip <- terra::crop(rast_clip, aoi, mask = mask)
  }
  rast_clip
}
