# Run from the fluvgeo root, explicitly naming the pre-patch revision.
# Rscript dev/scripts/update-level-1-default-contract.R <reviewed-revision>
# Never run automatically from tests: this updates the regression oracle.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L || !grepl("^[a-f0-9]{7,40}$", args[1]))
  stop("Supply one explicitly reviewed baseline Git revision.")
root <- normalizePath(getwd(), winslash = "/")
pkgload::load_all(root, quiet = TRUE)
source(file.path(root, "tests/testthat/helper-level-1-reporting.R"))
baseline <- new.env(parent = asNamespace("fluvgeo"))
targets <- c("compare_long_profile", "compare_xs_long_profile", "xs_metrics_plot_L1",
             "xs_compare_plot_L1", "map_xs", "fig_xs_profiles_L1",
             "level_1_report", "level_1_report_b")
for (name in targets) {
  script <- tempfile(fileext = ".R")
  status <- system2("git", c("show", paste0(args[1], ":R/", name, ".R")), stdout = script)
  if (status != 0) stop("Cannot read baseline source for ", name)
  sys.source(script, baseline)
  unlink(script)
}
fixture <- level1_legacy_fixture()
contract <- suppressMessages(suppressWarnings(level1_default_contract(fixture, baseline)))
reference <- list(revision = args[1], fixture_package = as.character(utils::packageVersion("fluvgeodata")),
  ggplot2 = as.character(utils::packageVersion("ggplot2")),
  survey_years = names(fixture$points), sections = fixture$sections,
  flowline_rows = vapply(fixture$points, nrow, integer(1)),
  station_rows = vapply(fixture$stations, nrow, integer(1)),
  formals = stats::setNames(lapply(targets, function(n) formals(get(n, baseline))), targets),
  contract = contract)
folder <- file.path(root, "tests/testthat/fixtures")
dir.create(folder, showWarnings = FALSE)
saveRDS(reference, file.path(folder, "level-1-default-contract.rds"), version = 2, compress = "xz")
cat("Saved defaults from", args[1], "using all three Cole Creek surveys.\n")
