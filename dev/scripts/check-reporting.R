# Run from the package root with the intended isolated test library configured.
run_reporting_qualification <- function() {
  previous <- options(lifecycle_verbosity = "error")
  on.exit(options(previous), add = TRUE)
  if (!requireNamespace("pander", quietly = TRUE))
    stop("Hydraulic report qualification requires the suggested package pander.")
  source("dev/scripts/check-level-1-reporting.R", local = TRUE)
  results <- testthat::test_local(
    filter = paste0("^(report_warning_regression|flowline_metrics|gof_graph|",
      "reach_rhg_graph|xs_compare_plot_L2|xs_metric_plot|xs_metrics_plot_L[23]|",
      "xs_plot|xs_profile_plot|ggplot2_compatibility|bend_radius_plot)$"),
    reporter = "summary", stop_on_failure = FALSE)
  checks <- as.data.frame(results)
  cat("Additional reporting qualification:", sum(checks$passed), "passed assertions;",
      sum(checks$failed), "failures;", sum(checks$error), "errors;",
      sum(checks$warning), "warnings;", sum(checks$skipped), "skips.\n")
  if (any(checks$failed > 0 | checks$error | checks$warning > 0 | checks$skipped))
    stop("Reporting qualification requires no failures, errors, warnings or skipped tests.")
}
run_reporting_qualification()
