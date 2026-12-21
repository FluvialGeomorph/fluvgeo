for (report_version in c("level_2_report", "level_2_report_b", "level_3_report",
                         "estimate_bankfull")) local({
  version <- report_version
  test_that(paste(version, "renders real legacy Word inputs without warnings"), {
    package_path <- getNamespaceInfo(asNamespace("fluvgeo"), "path")
    output <- withr::local_tempdir()
    result <- callr::r(function(version, output, package_path, test_path) {
      pkgload::load_all(package_path, quiet = TRUE)
      cat("Rendering", version, "\n")
      options(lifecycle_verbosity = "error")
      grDevices::pdf(NULL)
      # Reuse the established three-survey real-data report arguments, without
      # running their separate live-service/shared-drive integration tests.
      inputs <- new.env(parent = asNamespace("fluvgeo"))
      for (expr in parse(test_path)) {
        if (is.call(expr) && identical(expr[[1]], as.name("test_that"))) break
        eval(expr, inputs)
      }
      fn <- getExportedValue("fluvgeo", version)
      args <- mget(intersect(names(formals(fn)), ls(inputs)), envir = inputs)
      args$output_dir <- output
      args$aerial <- FALSE
      args$elevation <- FALSE
      args$show_xs_map <- TRUE
      reader <- getExportedValue("fluvgeo", "fc2sf")
      base_dims <- reader(args$xs_dims_fc, quiet = TRUE)
      sections <- sort(unique(base_dims$Seq))
      middle <- ceiling(length(sections) / 2)
      sections <- sections[pmax(1L, pmin(length(sections), middle + (-1L:1L)))]
      bounded_reader <- function(fc_path, ...) {
        x <- reader(fc_path, quiet = TRUE)
        if ("Seq" %in% names(x)) x <- x[x$Seq %in% sections, ]
        x
      }
      # Override presentation-only warning flags during qualification: an
      # emitted chunk warning must fail, even if a report normally hides it.
      knitr::opts_hooks$set(warning = function(options) {
        options$warning <- TRUE
        knitr::knit_hooks$set(warning = function(x, options) stop(x))
        options
      })
      knitr::knit_hooks$set(warning = function(x, options) stop(x))
      testthat::with_mocked_bindings(
        withCallingHandlers(suppressMessages(do.call(fn, args)),
                            warning = function(w) stop(w)),
        fc2sf = bounded_reader,
        dev.new = function(...) grDevices::pdf(NULL), .package = "fluvgeo")
      files <- list.files(output, pattern = "[.]docx$", full.names = TRUE)
      stopifnot(length(files) == 1L)
      entries <- utils::unzip(files, list = TRUE)$Name
      list(bytes = file.info(files)$size,
           document = "word/document.xml" %in% entries,
           figures = sum(grepl("^word/media/", entries)))
    }, args = list(version = version, output = output, package_path = package_path,
                   test_path = normalizePath(test_path(paste0("test_", version, ".R")))),
       libpath = .libPaths(), show = TRUE)
    expect_gt(result$bytes, 0, label = paste(version, "bytes"))
    expect_true(result$document, info = version)
    expect_gte(result$figures, 3, label = paste(version, "figures"))
  })
})

test_that("overview chunks read only declared report parameters", {
  calls <- list()
  local_mocked_bindings(map_reach_overview = function(flowline_sf, cross_section_sf,
                                                       background, ...) {
    calls[[length(calls) + 1L]] <<- list(line = flowline_sf, xs = cross_section_sf,
                                      background = background)
    NULL
  })
  for (version in c("level_1_report", "level_1_report_b", "level_2_report",
                    "level_2_report_b", "level_3_report", "estimate_bankfull_report")) {
    calls <- list()
    script <- withr::local_tempfile(fileext = ".R")
    knitr::purl(system.file("reports", paste0(version, ".Rmd"), package = "fluvgeo"),
                output = script, quiet = TRUE)
    expressions <- Filter(function(x) is.call(x) &&
      identical(x[[1]], as.name("if")) &&
      any(all.vars(x[[2]]) %in% c("aerial", "elevation")), as.list(parse(script)))
    env <- new.env(parent = asNamespace("fluvgeo"))
    env$params <- list(aerial = TRUE, elevation = TRUE, show_xs_map = TRUE,
      flowline_sf = "line", xs_dims_sf = "sections", cross_section_sf = "sections",
      xs_label_freq = 2, extent_factor = 1.2, exaggeration = 10)
    env$print <- identity
    for (expr in expressions) eval(expr, env)
    expect_length(calls, 2)
    expect_equal(vapply(calls, `[[`, "", "background"), c("aerial", "elevation"))
    expect_true(all(vapply(calls, function(x)
      identical(x$line, "line") && identical(x$xs, "sections"), logical(1))), info = version)
  }
})

test_that("reach maps render when label intervals select no sections", {
  f <- level1_legacy_fixture()
  dims <- fc2sf(file.path(f$gdbs[["2016"]], "feature_dataset", "xs_50_dims_L3"),
                 quiet = TRUE)
  before <- serialize(list(f$flowline, dims), NULL)
  metric <- methods::new("FluvialGeomorphicMetric", metric = "Width Depth Ratio",
    definition = "bankfull width / bankfull depth", variable = "xs_width_depth_ratio",
    threshold_breaks = c(0, 10, 20, Inf),
    threshold_labels = c("Incised", "Stable", "Overwidened"), source = "Test")
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  maps <- list(map_reach_metric(metric, f$flowline, dims, xs_label_freq = 1e6),
               map_reach_overview(f$flowline, dims, background = "none",
                                    xs_label_freq = 1e6))
  for (map in maps) {
    expect_no_warning(grob <- tmap::tmap_grob(map))
    expect_s3_class(grob, "grob")
  }
  expect_identical(serialize(list(f$flowline, dims), NULL), before)
})
