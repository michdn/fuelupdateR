test_that("clip_by_aoi() clips an aoi", {
  # example data
  r_full <- terra::rast(system.file("ex/elev.tif", package = "terra"))
  v_full <- terra::vect(system.file("ex/lux.shp", package = "terra"))
  # use a subset as our AOI
  v <- terra::subset(v_full, v_full$"NAME_2" == "Clervaux")

  # compute
  clip_mine <- clip_by_aoi(rast = r_full, aoi = v, mask = TRUE)
  # no need for extending, as known data
  clip_terra <- terra::crop(r_full, v, mask = TRUE)

  # Compare attributes
  expect_true(tidyterra::compare_spatrasters(clip_mine, clip_terra))
  # Compare values
  expect_identical(dplyr::as_tibble(clip_mine), dplyr::as_tibble(clip_terra))
})
