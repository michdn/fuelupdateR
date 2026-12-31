#' Calculate midpoints of LANDFIRE FVC or FVH rasters
#'
#' Creates FVC or FVH Midpoint rasters used later in CC or CH update calculations.
#' FVC goes with LUT_Cover, and is used in CC updates.
#' FVH goes with LUT_Height, and is used in CH updates.
#'
#' @param fuelveg A SpatRaster of LANDFIRE's fuel vegetation raster FVC or FVH
#' @param lut_fv A [tibble::tibble] of the LUT_Cover or LUT_Height table
#'   extracted from the LANDFIRE Fuel Rulesets Database (FRDB; MS Access database),
#'   available from: https://www.landfire.gov/fuel/fuel_rulesets_db (match the vintage)
#' @param aoi A SpatVector of the area of interest
#'
#' @returns A SpatRaster masked to the AOI
#'
#' @export
#' @examples
#' \dontrun{
#' # FVC midpoints to be used in CC update regression
#' calc_midpoints(
#'   fuelveg = terra::rast("LF2025_FVC_CONUS.tif"),
#'   lut_fv = readr::read_csv("LUT_Cover.csv")
#' )
#' # FVH midpoints to be used in CH update regression
#' calc_midpoints(
#'   fuelveg = terra::rast("LF2025_FVH_CONUS.tif"),
#'   lut_fv = readr::read_csv("LUT_Height.csv")
#' )
#' }
calc_midpoints <- function(
  fuelveg,
  lut_fv,
  aoi
) {
  ### DEV NOTE:
  # These LUTs are odd to me in that they only translate some of the EVC/EVH
  #  values to midpoint values, and then leave the rest as the original
  #  EVC/EVH value, so the raster ends up a mix of EVC/EVH values and
  #  the recoded MidPoint values?
  # We seem to be relying on the regression coefficient tables to strip
  #  out any nonsensical, I believe?
  # (With backup on canopy guide and previous cc = 0)
  # This seems odd, but these are the tables directly from the LFTFCT
  #  extract database so they stand as is.
  ###

  # Create reclassification guide
  this_rcl <- lut_fv %>%
    # The Cover table will have EVC and the Height table will have EVH
    #  Using any_of to sneakily select the right one without knowing which one is there
    dplyr::select(tidyselect::any_of(.data$EVC, .data$EVH), .data$MidPoint) %>%
    as.matrix()
  # AOI
  fv_clip <- clip_by_aoi(fuelveg, aoi)
  # Reclassify
  fv_mid <- terra::classify(fv_clip, rcl = this_rcl, others = NA)
  names(fv_mid) <- ("MIDPOINT")
  #TODO names -- maybe pull field name from this_rcl (evc or evh) to get fvc_ or fvh_ prefix?
  fv_mid
}
