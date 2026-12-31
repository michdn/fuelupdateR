#' Prepares a LANDFIRE fuel raster (CC, CH, CBH, CBD, or FBFM40)
#'
#' Processes a raw LANDFIRE fuel raster for use the next steps of
#'  updating the fuel values via LFTFCT rules.
#'  Crops & masks raster to the AOI. Replaces any -1111 and -9999 with NAs.
#'
#' @param fuel A SpatRaster of one of LANDFIRE's fuel rasters (CC, CH, CBH, CBD, or FBFM40)
#' @param aoi A SpatVector of the area of interest
#'
#' @returns A SpatRaster masked to the AOI
#'
#' @export
#' @examples
#' \dontrun{
#' process_fuel(
#'   fuel = terra::rast("LF2025_CC_CONUS.tif"),
#'   aoi = sf::read_sf("my_aoi.shp")
#' )
#' }
process_fuel <- function(
  fuel,
  aoi
) {
  # clip and mask raster to AOI
  this_clip <- clip_by_aoi(fuel, aoi = aoi, mask = TRUE)
  # Make -1111 and -9999 into NAs, if any exists within AOI
  withCallingHandlers(
    this_clip <- terra::subst(
      this_clip,
      from = c(-9999, -1111),
      to = c(NA, NA),
      others = NULL #keep other values as they are
    ),
    warning = handle_no_special_NAs
  )
  this_clip
}
