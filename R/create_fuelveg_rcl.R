#' Create a reclassification (rcl) matrix for fuel vegetation raster values
#'
#' To be able to included all criteria values into one encoded value for
#'  LFTFCT rule-matching, 'double-encoding' of the fuel vegetation values
#'  was necessary. Now, only 14 digits are needed with double-encoding of FV*:
#'  DIST: 3, BPS: 4, FVH: 2 (from 3), FVC: 2 (from 3), FVT: 3 (from 4).
#'
#' @param fuelveg_LF_csvdata A [tibble::tibble()] of the LANDFIRE "CSV_Data" csv file associated
#'  with that LF version of that fuel vegetation layer (FVC, FVH, or FVT).
#'  Found in official LF unzipped download, like: "LF2025_FVT_CONUS/CSV_Data/LF2025_FVT.csv"
#'
#' @returns A two-column Matrix suitable for reclassifying the fuel vegetation
#'   raster to the shortened encoded value
#'
#' @export
#' @examples
#' \dontrun{
#' create_fuelveg_rcl(readr::read_csv("LF2025_FVT.csv"))
#' }

create_fuelveg_rcl <- function(
  fuelveg_LF_csvdata
) {
  fuelveg_LF_csvdata %>%
    # Remove -9999 for a moment
    dplyr::filter(!.data$VALUE == -9999) %>%
    dplyr::mutate(BECOMES = dplyr::row_number()) %>%
    # Rename for clarity
    dplyr::select(IS = .data$VALUE, .data$BECOMES) %>%
    # Note: LANDFIRE uses -9999 as an NA value
    dplyr::bind_rows(tibble::tibble(IS = -9999, BECOMES = NA)) %>%
    # add in explicit NA to NA so that we can track unmatched in QA
    #   (where default of -1 is used to identify unmatched, so we need the NA to NA)
    dplyr::bind_rows(tibble::tibble_row(IS = NA, BECOMES = NA)) %>%
    as.matrix()
}
