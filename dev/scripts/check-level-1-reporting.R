# Run from the package root with the intended test library already configured.
root <- normalizePath(getwd(), winslash = "/")
if (!file.exists(file.path(root, "DESCRIPTION"))) stop("Run from the fluvgeo package root.")
required <- c("pkgload", "testthat", "callr", "sf", "terra", "raster", "rmarkdown", "knitr", "tmap",
              "terrainr", "withr", "xml2", "fluvgeodata")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing reporting-test prerequisites: ", paste(missing, collapse = ", "),
  ". Install the sibling fluvgeodata checkout for the real legacy fixtures; see dev/workflows/r-package-development.md.")
if (!rmarkdown::pandoc_available()) stop("Pandoc is unavailable; follow .agents/workstation.md and set RSTUDIO_PANDOC.")
pkgload::load_all(root, quiet = TRUE)
# Catch print-based legacy smoke tests without altering the default device
# function that knitr relies on to capture embedded report figures.
grDevices::pdf(NULL)
fixture_env <- new.env(parent = asNamespace("fluvgeo"))
sys.source(file.path(root, "tests/testthat/helper-level-1-reporting.R"), fixture_env)
f <- fixture_env$level1_legacy_fixture()
cat("Fixture package:", as.character(utils::packageVersion("fluvgeodata")), "\n")
cat("Survey years:", names(f$points), "\n")
cat("Flowline rows:", vapply(f$points, nrow, integer(1)), "\n")
cat("Section-point rows:", vapply(f$stations, nrow, integer(1)), "\n")
cat("Section dimensions:", nrow(f$dims), "; DEM cells:", terra::ncell(f$dem), "\n")
results <- testthat::test_local(root,
  filter = "^(level_1_|compare_long_profile$|compare_xs_long_profile$|xs_metrics_plot_L1$|xs_compare_plot_L1$|map_xs$|sf_get_z$)",
  reporter = "summary", stop_on_failure = FALSE)
summary <- as.data.frame(results)
cat("Reporting qualification:", sum(summary$passed), "passed assertions;",
    sum(summary$failed), "failures;", sum(summary$error), "errors;",
    sum(summary$warning), "warnings;", sum(summary$skipped), "skips.\n")
if (any(summary$failed > 0 | summary$error | summary$skipped | summary$warning > 0))
  stop("Reporting qualification requires no failures, errors, warnings or skipped tests.")
