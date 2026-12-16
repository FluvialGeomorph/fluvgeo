test_that("sf_get_z preserves native metre and foot values without remote services", {
  points <- sf::st_as_sf(data.frame(ID = 1:3, x = c(0.5, 1.5, 2.5), y = 0.5),
                         coords = c("x", "y"), crs = 26914)
  before <- serialize(points, NULL)
  for (unit in c("m", "ft")) {
    dem <- terra::rast(nrows = 1, ncols = 3, xmin = 0, xmax = 3, ymin = 0, ymax = 1,
                       crs = "EPSG:26914")
    expected <- c(1.5, 20, 300) / if (unit == "ft") 0.3048 else 1
    terra::values(dem) <- expected
    names(dem) <- "elevation"
    terra::units(dem) <- unit
    raster_before <- terra::values(dem)
    z <- sf_get_z(points, dem)
    expect_s3_class(z, "data.frame")
    expect_identical(names(z), c("ID", "z", "x", "y"))
    expect_equal(z$z, expected)
    expect_equal(cbind(z$x, z$y), unname(sf::st_coordinates(points)))
    expect_identical(terra::values(dem), raster_before)
    expect_identical(terra::units(dem), unit)
    expect_identical(serialize(points, NULL), before)
  }
  other_crs <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 3857))
  expect_error(sf_get_z(other_crs, dem), "same crs")
})
