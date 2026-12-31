#' Prepares a LANDFIRE BpS (biophysical) raster
#'
#' Processes a raw LANDFIRE BPS raster for use in encoding a
#'   criteria raster for rule-matching with LFTFCT rules.
#'   Crops & masks raster to the AOI, and reclassifies -9999 as NAs, and
#'   allows for -1111 (are LFTFCT rules) but encodes as special value 8888.
#'
#' @param bps A SpatRaster of one of LANDFIRE's BPS rasters (most likely LF2020)
#' @param aoi A SpatVector of the area of interest
#'
#' @returns A SpatRaster masked to the AOI
#'
#' @export
#' @examples
#' \dontrun{
#' process_bps(
#'   fuel = terra::rast("LC20_BPS_220.tif"),
#'   aoi = sf::read_sf("my_aoi.shp")
#' )
#' }
process_bps <- function(
  bps,
  aoi
) {
  # Similar to fuel processing, but different enough for its own function
  ## Note: BPS extents changed between 2020 and 2024
  # clip_by_aoi negates the need to do any extending first here
  bps_clip <- clip_by_aoi(bps, aoi = aoi, mask = TRUE)
  # IS ALLOWED TO HAVE -1111, there are rules for it,
  #   but need to recode for encoding criteria (new value 8888)
  # remove -9999 (to NA)
  withCallingHandlers(
    bps <- terra::subst(
      bps,
      from = c(-9999, -1111),
      to = c(NA, 8888),
      others = NULL #keep other values as they are
    ),
    warning = handle_no_special_NAs
  )
  bps
}
