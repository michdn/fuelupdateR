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
#' @param mask Logical. Should the aoi be used to mask the raster? Passed to [terra::crop()]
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

#' Identify the LANDFIRE zones that overlap with the area of interest
#'
#' @param aoi A SpatVector or sf object of an area of interest in CRS EPSG:5070
#' @param zones90km A SpatVector or sf object of the LANDFIRE 90km shapefile
#'   (conus_mz_90k.shp downloaded from LANDFIRE's website: https://www.landfire.gov/data-downloads/zip/LF_CONUS_mz90k_0k_shps.zip)
#' @param zone_field The zone number field, `ZONE_NUM`, (or equivalent) from LANDFIRE's conus_mz_90k.shp
#'
#' @returns A vector of zone numbers
#'
#' @export
#' @examples
#' \dontrun{
#' identify_zones(terra::vect("my_area.shp"), sf::st_read("conus_mz_90k.shp"))
#' }
identify_zones <- function(aoi, zones90km, zone_field = "ZONE_NUM") {
  # TODO Test & reproject CRS of aoi to EPSG 5070 if needed? separate function, used often?
  #
  # Convert to sf if necessary
  # vect to sf to be able to use sf::st_intersection()
  if ("SpatVector" %in% (class(zones90km))) {
    zones90km_sf <- zones90km %>% sf::st_as_sf()
  } else if ("sf" %in% (class(zones90km))) {
    zones90km_sf <- zones90km
  }
  if ("SpatVector" %in% (class(aoi))) {
    aoi_sf <- aoi %>% sf::st_as_sf()
  } else if ("sf" %in% (class(zones90km))) {
    aoi_sf <- aoi
  }
  withCallingHandlers(
    aoi_zones_sf <- sf::st_intersection(zones90km_sf, aoi_sf),
    warning = handle_const_attr
  )

  # list of zone numbers that overlap with AOI
  zones_lim <- aoi_zones_sf %>% dplyr::pull({{ zone_field }})
}

#' Handle (suppress) warning on assuming constant attributes
#'
#' @param w warning from [sf::st_intersection()]
#'
#' @returns Any other warnings if generated
#'
handle_const_attr <- function(w) {
  # st_intersection() gives warning about assuming spatial constant attribute variables
  # suppress that one warning while letting any others through
  condition <- conditionMessage(w)
  if (
    grepl(
      "attribute variables are assumed to be spatially constant",
      condition
    )
  ) {
    invokeRestart("muffleWarning")
  }
}

#' Handle (suppress) warning on no from values present during reclass
#'
#' @param w warning from [terra::subst()]
#'
#' @returns Any other generated warnings
#'
handle_no_special_NAs <- function(w) {
  # subst() gives warning if there were no from values
  #  (e.g. -1111, -9999 in the fuel and bps processing)
  # in that area of interest to reclassify.
  # Suppressing that one warning while letting any others through
  condition <- conditionMessage(w)
  if (
    grepl("all 'from' values are missing, returning a copy of 'x'", condition)
  ) {
    invokeRestart("muffleWarning")
  }
}
