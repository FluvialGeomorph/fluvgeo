# Rscript dev/scripts/compare-level-1-default-reports.R <reviewed-sha> [output-dir]
# Compare document body and embedded images, excluding ZIP/core timestamps.
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) || !grepl("^[a-f0-9]{7,40}$", args[1]))
  stop("Supply the reviewed pre-patch Git revision.")
if (!requireNamespace("pander", quietly = TRUE))
  stop("The historical template requires pander; install it into the test library.")
root <- normalizePath(getwd(), winslash = "/")
pkgload::load_all(root, quiet = TRUE)
# lifecycle emits dependency deprecations only once per session. Suppress those
# equally on both sides so render order cannot change the document body.
# Other warnings, report data, plots and text are not normalized or removed.
options(lifecycle_verbosity = "quiet")
# Repelled annotations draw randomness when each chunk is plotted, after
# namespace/loading work may have consumed RNG. Reset at every chunk boundary.
knitr::opts_chunk$set(fluvgeo_parity_seed = 52L)
knitr::opts_hooks$set(fluvgeo_parity_seed = function(options) {
  set.seed(options$fluvgeo_parity_seed)
  options
})
source(file.path(root, "tests/testthat/helper-level-1-reporting.R"))
f <- level1_legacy_fixture()
baseline <- new.env(parent = asNamespace("fluvgeo"))
revision <- args[1]
targets <- c("level_1_report", "level_1_report_b", "compare_long_profile",
  "compare_xs_long_profile", "xs_compare_plot_L1", "xs_metrics_plot_L1", "map_xs", "fig_xs_profiles_L1")
for (name in targets) {
  script <- tempfile(fileext = ".R")
  stopifnot(system2("git", c("show", paste0(revision, ":R/", name, ".R")), stdout = script) == 0)
  sys.source(script, baseline)
  unlink(script)
}
out <- if (length(args) >= 2L) args[2] else tempfile("fluvgeo-default-report-parity-")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(out, winslash = "/")
templates <- file.path(out, "baseline-templates"); dir.create(templates, showWarnings = FALSE)
for (name in c("level_1_report.Rmd", "level_1_report_b.Rmd", "word_template.docx"))
  stopifnot(system2("git", c("show", paste0(revision, ":inst/reports/", name)),
                    stdout = file.path(templates, name)) == 0)
# Adapt only template lookup. Do not mock rmarkdown::render: it uses bindings
# in its own namespace while rendering, and replacing it changes that context.
baseline$system.file <- function(..., package = "base", mustWork = FALSE) {
  parts <- list(...)
  if (package == "fluvgeo" && length(parts) == 2L && parts[[1]] == "reports")
    return(file.path(templates, parts[[2]]))
  base::system.file(..., package = package, mustWork = mustWork)
}
reader <- level1_bounded_legacy_reader(fluvgeo::fc2sf)
render_pair <- function(destination) {
  dir.create(destination, showWarnings = FALSE)
  for (version in c("level_1_report", "level_1_report_b")) {
    set.seed(52)
    call_args <- level1_legacy_report_args(version, destination)
    suppressMessages(suppressWarnings(do.call(getExportedValue("fluvgeo", version), call_args)))
  }
}
if (length(args) < 3L || args[3] != "--compare-only") {
testthat::with_mocked_bindings(render_pair(file.path(out, "baseline")),
  level_1_report = baseline$level_1_report, level_1_report_b = baseline$level_1_report_b,
  compare_long_profile = baseline$compare_long_profile,
  compare_xs_long_profile = baseline$compare_xs_long_profile,
  xs_compare_plot_L1 = baseline$xs_compare_plot_L1,
  xs_metrics_plot_L1 = baseline$xs_metrics_plot_L1, map_xs = baseline$map_xs,
  fig_xs_profiles_L1 = baseline$fig_xs_profiles_L1,
  fc2sf = reader, dev.new = function(...) grDevices::pdf(NULL), .package = "fluvgeo")
testthat::with_mocked_bindings(render_pair(file.path(out, "current")),
  fc2sf = reader, dev.new = function(...) grDevices::pdf(NULL), .package = "fluvgeo")
}
matched <- TRUE
for (version in c("level_1_report", "level_1_report_b")) {
  name <- paste0("Cole_Creek_R1_", version, ".docx")
  folders <- vapply(c("baseline", "current"), function(side) {
    dest <- file.path(out, paste(side, version, sep = "-"))
    dir.create(dest, showWarnings = FALSE)
    utils::unzip(file.path(out, side, name), exdir = dest)
    dest
  }, character(1))
  parts <- lapply(folders, function(folder) c("word/document.xml",
    file.path("word/media", list.files(file.path(folder, "word/media")))))
  hashes <- Map(function(folder, files) unname(tools::md5sum(file.path(folder, files))), folders, parts)
  # XML serialization whitespace/line endings are not visible Word content.
  bodies <- lapply(folders, function(folder)
    as.character(xml2::read_xml(file.path(folder, "word/document.xml"))))
  same <- identical(parts[[1]], parts[[2]]) && identical(bodies[[1]], bodies[[2]]) &&
    identical(hashes[[1]][-1], hashes[[2]][-1])
  cat(version, ": identical canonical document body and media =", same,
      "; parts =", length(hashes[[1]]), "\n")
  if (!same) {
    matched <- FALSE
    print(data.frame(part = parts[[1]], baseline = hashes[[1]], current = hashes[[2]]))
  }
}
cat("Comparison artifacts:", out, "\n")
if (!matched) stop("Default report content changed; review the comparison artifacts.")
