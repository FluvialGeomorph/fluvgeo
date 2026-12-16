level1_elevation_fixture <- function(smoothing = FALSE) {
  i <- 0:8
  points <- sf::st_as_sf(data.frame(
    ReachName = "Probe", POINT_X = 500000, POINT_Y = 100 * i,
    POINT_M = i / 10, km_to_mouth = i / 10, Z = 100 + i + sin(i),
    Seq = as.numeric(i + 1), Watershed_Area_SqMile = 1),
    coords = c("POINT_X", "POINT_Y"), remove = FALSE, crs = 32617)
  dims <- slope_sinuosity(points, 1L, 1L, smoothing, 1, "m")
  stations <- points[rep(seq_len(nrow(points)), each = 3), ]
  stations$POINT_M <- rep(c(0, 1, 2), nrow(points))
  stations$DEM_Z <- stations$Z + rep(c(1, 0, 1), nrow(points))
  stations$channel <- 1
  stations$floodplain <- 1
  features <- sf::st_sf(Name = "Reference", km_to_mouth = 0,
                       geometry = sf::st_geometry(points[1, ]))
  list(points = points, stations = stations, dims = dims, features = features)
}

test_that("native profile elevations are preserved with configurable labels", {
  f <- level1_elevation_fixture()
  before <- serialize(f, NULL)
  plots <- function(...) list(
    compare_long_profile("Probe", list(A = f$points), ...),
    compare_xs_long_profile("Probe", list(A = f$stations), ...),
    xs_compare_plot_L1("Probe", 1, list(A = f$stations), ...))
  old <- suppressMessages(suppressWarnings(plots()))
  metric <- suppressMessages(suppressWarnings(plots(
    vert_units = "m", vertical_datum = "Local survey datum")))
  for (j in seq_along(old)) {
    expect_identical(old[[j]]$labels$y, "Elevation (NAVD88 feet)")
    expect_identical(metric[[j]]$labels$y, "Elevation (Local survey datum meters)")
    # Changing elevation labels must not rescale either axis, data or annotations.
    expect_identical(old[[j]]$data, metric[[j]]$data)
    expect_equal(suppressWarnings(ggplot2::ggplot_build(old[[j]]))$data,
                 suppressWarnings(ggplot2::ggplot_build(metric[[j]]))$data)
  }
  expect_equal(ggplot2::ggplot_build(metric[[1]])$data[[1]]$y, f$points$Z)
  expect_equal(ggplot2::ggplot_build(metric[[3]])$data[[1]]$y,
               f$stations$DEM_Z[f$stations$Seq == 1])
  for (datum in list(NULL, "", "  ")) {
    p <- compare_long_profile("Probe", list(A = f$points),
                              vert_units = "m", vertical_datum = datum)
    expect_identical(p$labels$y, "Elevation (meters)")
  }
  expect_identical(serialize(f, NULL), before)
})

test_that("metrics convert only the working elevation plotting copy", {
  for (smoothing in c(FALSE, TRUE)) {
    f <- level1_elevation_fixture(smoothing)
    before <- serialize(f, NULL)
    old <- suppressWarnings(xs_metrics_plot_L1(f$dims, f$features, label_xs = FALSE))
    p <- suppressWarnings(xs_metrics_plot_L1(f$dims, f$features,
      vert_units = "m", vertical_datum = NULL, label_xs = FALSE))
    expect_identical(levels(old$data$metrics), c("Watershed Area (sq mile)",
      "Elevation (NAVD88 ft)", "Smoothed Elevation (NAVD88 ft)", "Slope", "Sinuosity"))
    expect_identical(levels(p$data$metrics), c("Watershed Area (sq mile)",
      "Elevation (m)", "Smoothed Elevation (m)", "Slope", "Sinuosity"))
    expect_equal(p$data$values[p$data$metrics == "Elevation (m)"], f$dims$Z)
    expect_equal(p$data$values[p$data$metrics == "Smoothed Elevation (m)"],
                 f$dims$Z_smooth * 0.3048)
    for (metric in c("Watershed Area (sq mile)", "Slope", "Sinuosity"))
      expect_identical(p$data$values[p$data$metrics == metric],
                       old$data$values[old$data$metrics == metric])
    expect_identical(serialize(f, NULL), before)
    built <- suppressWarnings(ggplot2::ggplot_build(p))
    expect_setequal(unique(built$data[[1]]$colour),
      c("coral3", "darkgoldenrod4", "mediumpurple4", "indianred4", "darkolivegreen"))
    # Feet remain unchanged when omitted or explicitly supplied.
    ft <- suppressWarnings(xs_metrics_plot_L1(f$dims, f$features,
      vert_units = "ft", vertical_datum = "NAVD88", label_xs = FALSE))
    expect_identical(old$data, ft$data)
    expect_equal(old$data$values[old$data$metrics == "Smoothed Elevation (NAVD88 ft)"],
                 f$dims$Z_smooth)
  }
})

test_that("invalid presentation settings fail before input access", {
  for (units in list("yards", NA_character_, character(), c("m", "ft"), 1, NULL)) {
    expect_error(compare_long_profile(NULL, NULL, vert_units = units), "vert_units")
    expect_error(level_1_report(vert_units = units), "vert_units")
    expect_error(level_1_report_b(vert_units = units), "vert_units")
  }
  for (datum in list(NA_character_, character(), c("A", "B"), 1))
    expect_error(level_1_report(vertical_datum = datum), "vertical_datum")
})

test_that("both report wrappers forward settings and preserve defaults", {
  skip_if_not_installed("rmarkdown")
  calls <- list()
  local_mocked_bindings(fc2sf = function(...) "fixture")
  local_mocked_bindings(render = function(input, output_format, output_options,
                                          params, output_file) {
    calls[[length(calls) + 1L]] <<- params
    file.create(output_file)
  }, .package = "rmarkdown")
  root <- tempfile(); dir.create(root)
  withr::defer(unlink(root, recursive = TRUE))
  args <- list(stream = "Probe", flowline_fc = "line", cross_section_fc = "xs",
    flowline_points_1 = "points", flowline_points_2 = NULL,
    flowline_points_3 = NULL, flowline_points_4 = NULL,
    xs_points_1 = "stations", xs_points_2 = NULL, xs_points_3 = NULL, xs_points_4 = NULL,
    survey_name_1 = "A", survey_name_2 = NULL, survey_name_3 = NULL, survey_name_4 = NULL,
    features_fc = "features", dem = "dem", profile_units = "kilometers",
    output_dir = root, output_format = "html_document")
  for (version in c("level_1_report", "level_1_report_b")) {
    a <- args
    if (version == "level_1_report_b") {
      a$channel_fc <- "channel"; a$floodplain_fc <- "floodplain"
    }
    do.call(get(version), a)
    expect_identical(tail(calls, 1)[[1]]$vert_units, "ft")
    expect_identical(tail(calls, 1)[[1]]$vertical_datum, "NAVD88")
    a$vert_units <- "m"; a["vertical_datum"] <- list(NULL)
    do.call(get(version), a)
    expect_identical(tail(calls, 1)[[1]]$vert_units, "m")
    expect_true("vertical_datum" %in% names(tail(calls, 1)[[1]]))
    expect_null(tail(calls, 1)[[1]]$vertical_datum)
  }
})

test_that("both templates deliver report settings to every project view", {
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  calls <- list()
  record <- function(...) { calls[[length(calls) + 1L]] <<- list(...); NULL }
  local_mocked_bindings(compare_long_profile = record, compare_xs_long_profile = record,
    xs_metrics_plot_L1 = record, xs_compare_plot_L1 = record,
    map_xs = record, fig_xs_profiles_L1 = record,
    xs_bearing = identity, gdb_raster2SpatRast = function(...) "raster")
  for (version in c("level_1_report", "level_1_report_b")) {
    template <- system.file("reports", paste0(version, ".Rmd"), package = "fluvgeo")
    defaults <- rmarkdown::yaml_front_matter(template)$params
    expect_identical(defaults$vert_units, "ft")
    expect_identical(defaults$vertical_datum, "NAVD88")
    script <- tempfile(fileext = ".R")
    withr::defer(unlink(script))
    knitr::purl(template, output = script, quiet = TRUE)
    expressions <- parse(script)
    # Execute actual template calls without loading plotting libraries or devices.
    expressions <- expressions[!vapply(expressions, function(x) is.call(x) &&
      (identical(x[[1]], as.name("library")) ||
       (identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name("params")))),
      logical(1))]
    for (datum in list("Local datum", NULL)) {
      calls <- list()
      env <- new.env(parent = asNamespace("fluvgeo"))
      env$print <- function(x, ...) { force(x); invisible(NULL) }
      env$cat <- function(...) invisible(NULL)
      env$params <- defaults
      env$params$vert_units <- "m"
      env$params["vertical_datum"] <- list(datum)
      env$params$aerial <- FALSE; env$params$elevation <- FALSE
      env$params$show_xs_map <- TRUE
      env$params$cross_section_sf <- data.frame(Seq = 1)
      eval(expressions, env)
      expect_length(calls, 5L - as.integer(version == "level_1_report_b"))
      for (call in calls) {
        expect_identical(call$vert_units, "m")
        expect_true("vertical_datum" %in% names(call))
        expect_identical(call$vertical_datum, datum)
      }
    }
  }
})

test_that("the composite section figure forwards settings to all four views", {
  skip_if_not_installed("tmap")
  calls <- list()
  record <- function(...) {
    calls[[length(calls) + 1L]] <<- list(...)
    ggplot2::ggplot()
  }
  local_mocked_bindings(map_xs = record, xs_compare_plot_L1 = record,
    dev.new = function(...) grDevices::pdf(NULL))
  local_mocked_bindings(tmap_grob = function(...) grid::rectGrob(), .package = "tmap")
  f <- fig_xs_profiles_L1(data.frame(ReachName = "Probe"), 1, NULL,
    xs_pts_sf_list = list(), vert_units = "m", vertical_datum = NULL)
  expect_s3_class(f, "patchwork")
  expect_length(calls, 4)
  for (call in calls) {
    expect_identical(call$vert_units, "m")
    expect_true("vertical_datum" %in% names(call))
    expect_null(call$vertical_datum)
  }
})

test_that("map legends use native units without changing DEM or hillshade values", {
  skip_if_not_installed("tmap")
  xs <- sf::st_sf(ReachName = "Probe", Seq = 1,
    geometry = sf::st_sfc(sf::st_linestring(rbind(c(499980, 100), c(500020, 100))),
                          crs = 32617))
  dem <- terra::rast(xmin = 499900, xmax = 500100, ymin = 0, ymax = 200,
                     resolution = 10, crs = "EPSG:32617")
  terra::values(dem) <- 100 + seq_len(terra::ncell(dem)) / 10
  original <- terra::values(dem)
  old <- map_xs(xs, 1, dem)
  metric <- map_xs(xs, 1, dem, vert_units = "m", vertical_datum = "Local datum")
  unknown <- map_xs(xs, 1, dem, vert_units = "m", vertical_datum = NULL)
  strings <- function(x) {
    if (is.character(x)) return(x)
    if (is.list(x)) return(unlist(lapply(x, strings), use.names = FALSE))
    character()
  }
  expect_true("Elevation \n(NAVD88, ft)" %in% strings(old))
  expect_true("Elevation \n(Local datum, m)" %in% strings(metric))
  expect_true("Elevation \n(m)" %in% strings(unknown))
  shapes <- function(x) Filter(function(y) inherits(y, "tm_shape"), x)
  for (i in 1:2) {
    expect_equal(terra::values(shapes(old)[[i]]$shp),
                 terra::values(shapes(metric)[[i]]$shp))
  }
  expect_identical(terra::values(dem), original)
})
