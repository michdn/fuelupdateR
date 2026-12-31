#' Prepares a LANDFIRE fuel vegetation raster (FVC, FVH, and FVT)
#'
#' Processes a raw LANDFIRE fuel vegetation raster for use in encoding a
#'   criteria raster for rule-matching with LFTFCT rules.
#'   Crops & masks raster to the AOI, and encodes the values into a shortened
#'   values (1 less digit), the "double-encoding" of creating the
#'   criteria-encoded raster for applying rules.
#'
#' @param fuel_veg A SpatRaster of one of LANDFIRE's fuel vegetation raster (FVC, FVH, or FVT)
#' @param fuelveg_rcl A Matrix crosswalk of original LANDFIRE values to shortened encoded values.
#'   See [create_fuelveg_rcl()].
#' @param aoi A SpatVector of the area of interest
#'
#' @returns A SpatRaster masked to the AOI
#'
#' @export
#' @examples
#' \dontrun{
#' process_fuelveg(
#'   fuel_veg = terra::rast("LF2025_FVT_CONUS.tif"),
#'   fuelveg_rcl = create_fuelveg_rcl(readr::read_csv("LF2025_FVT.csv")),
#'   aoi = sf::read_sf("my_aoi.shp")
#' )
#' }
process_fuelveg <- function(
  fuel_veg,
  fuelveg_rcl,
  aoi
) {
  # clip and mask raster to AOI
  this_clip <- clip_by_aoi(fuel_veg, aoi = aoi, mask = TRUE)
  ## Reclass / FV* encoding (first of the double encoding)
  # others = -1 to see if any did not reclass correctly (rcl has NA to NA)
  this_fv <- terra::classify(this_clip, rcl = fuelveg_rcl, others = -1)
  # test to see if -1 has shown up, stop if so
  this_min <- terra::global(this_fv, min, na.rm = TRUE)
  # time notes: global() 2 min; min() 7 min; # app() almost 10 min
  if (this_min == -1) {
    stop("Classification failed some values.")
  }
  # rename
  varname_fv <- terra::varnames(this_fv) # like varname : LF2025_FVH_CONUS
  name_new <- paste0(gsub("CONUS", "", varname_fv), "encoded")
  names(this_fv) <- name_new

  this_fv
}
