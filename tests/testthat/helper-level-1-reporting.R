# Do not silently replace representative legacy data with synthetic fixtures.
.level1_legacy_cache <- new.env(parent = emptyenv())

level1_legacy_fixture <- function() {
  if (exists("fixture", .level1_legacy_cache, inherits = FALSE))
    return(.level1_legacy_cache$fixture)
  if (!requireNamespace("fluvgeodata", quietly = TRUE))
    stop("Representative report tests require fluvgeodata. Install the sibling fluvgeodata checkout into the test library.")
  years <- c("2016", "2010", "2006")
  gdbs <- stats::setNames(vapply(years, function(y)
    system.file("extdata", paste0("y", y, "_R1.gdb"), package = "fluvgeodata"),
    character(1)), years)
  if (any(!nzchar(gdbs)) || any(!dir.exists(gdbs)))
    stop("Installed fluvgeodata lacks the Cole Creek File GDB fixtures; reinstall the complete checkout.")
  path <- function(layer, year = "2016") file.path(gdbs[[year]], "feature_dataset", layer)
  read <- function(layer, year = "2016") fc2sf(path(layer, year), quiet = TRUE)
  f <- list(stream = "Cole Creek R1", gdbs = gdbs,
    flowline = read("flowline"), dims = read("xs_50_dims_L1"), features = read("features"),
    channel = read("channel_103"), floodplain = read("floodplain_112"),
    points = stats::setNames(lapply(years, function(y) read("flowline_points", y)), years),
    stations = stats::setNames(lapply(years, function(y) read("xs_50_points", y)), years))
  f$dem_path <- file.path(gdbs[["2016"]], "dem_2016_hydro_50")
  f$dem <- gdb_raster2SpatRast(f$dem_path)
  f$sections <- sort(unique(f$dims$Seq))[c(1, 64, 128)]
  stopifnot(length(f$points) == 3L, length(f$stations) == 3L,
    all(vapply(f$points, nrow, integer(1)) > 0L),
    all(vapply(f$stations, nrow, integer(1)) > 0L),
    terra::hasValues(f$dem), all(is.finite(f$sections)))
  .level1_legacy_cache$fixture <- f
  f
}

# Bound only the expensive per-section render loop to contiguous central
# sections. The reader still loads real attributes and all three survey dates.
level1_bounded_legacy_reader <- function(reader) {
  force(reader)
  function(fc_path, ...) {
    x <- reader(fc_path, quiet = TRUE)
    if (grepl("^xs_", basename(fc_path)) && "Seq" %in% names(x))
      x <- x[x$Seq %in% 64:66, ]
    x
  }
}

level1_legacy_report_args <- function(version, output_dir) {
  f <- level1_legacy_fixture()
  path <- function(layer, year = "2016") file.path(f$gdbs[[year]], "feature_dataset", layer)
  args <- list(stream = f$stream, flowline_fc = path("flowline"),
    cross_section_fc = path("xs_50_dims_L1"), features_fc = path("features"),
    dem = f$dem_path, profile_units = "feet", aerial = FALSE, elevation = FALSE,
    show_xs_map = TRUE, output_dir = output_dir, output_format = "word_document")
  for (i in 1:4) {
    y <- if (i <= 3) names(f$gdbs)[i] else NULL
    args[paste0("flowline_points_", i)] <- list(if (is.null(y)) NULL else path("flowline_points", y))
    args[paste0("xs_points_", i)] <- list(if (is.null(y)) NULL else path("xs_50_points", y))
    args[paste0("survey_name_", i)] <- list(y)
  }
  if (version == "level_1_report_b") {
    args$channel_fc <- path("channel_103"); args$floodplain_fc <- path("floodplain_112")
    args$output_format <- NULL # Exercise the existing Word output default.
  }
  args
}

# knitr/tmap/device state from print-based smoke tests must not affect Word
# figure capture. Exercise each complete public report call in a fresh R child.
level1_render_legacy_in_child <- function(version, output_dir) {
  package_path <- getNamespaceInfo(asNamespace("fluvgeo"), "path")
  helper <- normalizePath(testthat::test_path("helper-level-1-reporting.R"), winslash = "/")
  callr::r(function(version, output_dir, package_path, helper) {
    if (file.exists(file.path(package_path, "R", "level_1_report.R"))) {
      pkgload::load_all(package_path, quiet = TRUE)
    } else {
      library(fluvgeo)
    }
    ns <- asNamespace("fluvgeo")
    if (!identical(normalizePath(getNamespaceInfo(ns, "path")), normalizePath(package_path)))
      stop("Report worker loaded a different fluvgeo package than the one under test.")
    fixture_env <- new.env(parent = ns)
    sys.source(helper, fixture_env)
    args <- fixture_env$level1_legacy_report_args(version, output_dir)
    fn <- getExportedValue("fluvgeo", version)
    options(lifecycle_verbosity = "error")
    knitr::opts_hooks$set(warning = function(options) {
      options$warning <- TRUE
      knitr::knit_hooks$set(warning = function(x, options) stop(x))
      options
    })
    testthat::with_mocked_bindings(
      suppressMessages(do.call(fn, args)),
      fc2sf = fixture_env$level1_bounded_legacy_reader(get("fc2sf", ns)),
      dev.new = function(...) grDevices::pdf(NULL), .package = "fluvgeo")
  }, args = list(version = version, output_dir = output_dir,
                 package_path = package_path, helper = helper), libpath = .libPaths())
}

level1_plot_contract <- function(p) {
  b <- suppressMessages(suppressWarnings(ggplot2::ggplot_build(p)))
  list(labels = lapply(c("title", "x", "y"), function(n) p$labels[[n]]),
       layers = b$data, panels = as.data.frame(b$layout$layout))
}

level1_default_contract <- function(f, functions) {
  list(flowline = level1_plot_contract(functions$compare_long_profile(f$stream, f$points, f$features)),
    sections = level1_plot_contract(functions$compare_xs_long_profile(f$stream, f$stations, f$features)),
    metrics = level1_plot_contract(functions$xs_metrics_plot_L1(f$dims, f$features)),
    profiles = lapply(f$sections, function(i) level1_plot_contract(
      functions$xs_compare_plot_L1(f$stream, i, f$stations))),
    maps = lapply(f$sections, function(i) level1_map_contract(functions$map_xs(
      f$dims, i, f$dem, channel = f$channel, floodplain = f$floodplain))))
}

level1_map_contract <- function(m) {
  strings <- function(x) {
    if (is.character(x)) return(x)
    if (is.list(x)) return(unlist(lapply(x, strings), use.names = FALSE))
    character()
  }
  rasters <- Filter(function(x) inherits(x, "tm_shape") &&
                      inherits(x$shp, "SpatRaster"), m)
  list(legend = grep("^Elevation", strings(m), value = TRUE),
    rasters = lapply(rasters, function(x) list(name = x$shp_name,
      values = terra::values(x$shp), extent = as.vector(terra::ext(x$shp)),
      resolution = terra::res(x$shp))))
}
