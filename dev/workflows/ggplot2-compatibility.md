# ggplot2 compatibility review

Reviewed 2026-12-21 against the official ggplot2 4.0.5 documentation:
[changelog](https://ggplot2.tidyverse.org/news/index.html),
[aesthetic mappings](https://ggplot2.tidyverse.org/reference/aes_.html), and
[theme settings](https://ggplot2.tidyverse.org/reference/theme.html).

## Scope and findings

Reviewed all 18 R source files containing ggplot2 calls/imports, plus plotting
chunks in `inst/reports/`. No major plotting redesign or scientific changes were
needed. The compatibility changes are:

- Replace `size` with `linewidth` for line geoms and `element_line()`, retaining
  numeric widths. Keep point sizes, text sizes and ggrepel's `segment.size`.
- Replace `aes_string()` in goodness-of-fit and regional hydraulic geometry
  plots with `aes()` and the `.data` pronoun. Remove the unused namespace import.
- Replace numeric `legend.position` values with `legend.position = "inside"`
  and `legend.position.inside`, retaining coordinates and justification.
- Use one point annotation for a fitted bend center instead of recycling a
  constant aesthetic over every bankline point.
- Replace deprecated `is.ggplot()` checks in the existing plotting tests with
  `inherits(..., "ggplot")`, also supported by the declared minimum version.

Declare ggplot2 >= 3.5.0 because inside legend positioning requires that version
(and was already used by `compare_long_profile()`). Production code does not
implement custom ggplot2 extensions or inspect ggplot2 internals, so the S7
transition does not require an application API migration. Existing formulas in
facets/secondary axes remain supported. Tables using gridExtra/grid and the
patchwork figure assemblers do not need ggplot2 parameter changes. Report
template plotting chunks already use supported parameters.

## Compatibility boundary

Function arguments, analytical data, units, geometry, exported fields and report
labels are unchanged. Downstream ArcGIS/QGIS clients, `ohwm2`, `RegionalCurve`
and `fluvgeodata` need no source or schema migration; installations must satisfy
the declared ggplot2 minimum. The obsolete repeated bend-center points become a
single visible point at the same fitted coordinates.

Existing tidyselect warnings from `.data` in `gather()`/selection expressions
are separate from ggplot2 aesthetic mappings and remain outside this review.
Do not remove `.data` from `aes()` to address tidyselect warnings.

## Verification

Use the workstation routing instructions and an isolated R library for ggplot2
version qualification. Do not update the workstation's shared library to run
this review. The focused command is:

```r
testthat::test_local(
  filter = paste0("^(ggplot2_compatibility|bend_radius_plot|compare_long_profile|",
    "compare_xs_long_profile|flowline_metrics|gof_graph|reach_rhg_graph|",
    "xs_compare_plot_L[12]|xs_metric_plot|xs_metrics_plot_L[123]|xs_plot|",
    "xs_profile_plot|level_1_default_regression)$"))
```

On R 4.6.0 with ggplot2 4.0.5, all 150 focused assertions passed, with no failures,
errors or skips. Real legacy Cole Creek surveys exercise comparison/metric
plots and the frozen Level 1 contract. New deterministic tests treat lifecycle
deprecations as errors and build grobs for both goodness-of-fit statistics,
regional hydraulic geometry branches and the single bend-center annotation.
They also check facet counts, widths, point sizes and reference-line positions.
Existing tidyselect and installed-package R-version warnings remain.

The focused tests ran against the working tree, preserving its pre-existing
edits. A separate snapshot of only the staged changes passed `R CMD build` and
`R CMD check --no-tests --no-manual --no-vignettes`, including installation,
loading, code/documentation consistency and examples. Check finished with zero
errors, one warning (non-ASCII in unchanged `survey_collections.R`) and four
notes (existing C++11 request, undeclared `methods`, existing global bindings,
and existing Rd brace markup). Pending unrelated repairs were excluded.

The full working-tree suite was attempted but did not finish: authentication,
cross-section and report-overview tests reported errors before the exhaustive
128-section figure loop. That run was stopped during the loop; its partial
output does not establish a full-suite pass or the causes of those failures.
Generated plot PDFs were moved to the temporary review directory outside the
repository. No baseline fixture or unrelated repair was committed.
