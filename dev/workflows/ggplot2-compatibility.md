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

## Warning cleanup

The follow-up review also addresses tidyselect warnings in report plots. Quoted
column names replace `.data` only in selection contexts; dynamic metric selection
uses `dplyr::all_of()`. Keep `.data` in `aes()` and other data masks. This follows
[tidyselect's lifecycle guidance](https://tidyselect.r-lib.org/news/index.html).

Hydraulic templates use declared `params` values rather than inheriting variables
from the report wrapper. Bankfull Word tables retain their Pandoc representation;
HTML/LaTeX styling is applied only to those respective formats. Reach maps skip
an empty label layer when a valid label interval selects no sections. Geometry,
metrics, field names, units and ordinary label placement are unchanged.

Package-check cleanup declares the already-used `methods` dependency, qualifies
actual `stats`/`httr2` calls, registers verified data-mask column symbols for static
checking, escapes Unicode source strings without changing their values, requests
C++17, and regenerates the affected help files with valid package markup. These
repairs include already-present edits reviewed as part of this warning cleanup;
unrelated authentication and test-output edits remain outside the commit.

## Verification

Follow workstation routing and `r-package-development.md`. The repeatable command
is `Rscript dev/scripts/check-reporting.R`; it includes the Level 1 qualification
and additional plotting, template and hydraulic Word tests. It rejects warnings,
deprecations, failures, errors and skips. Word workers override hidden chunk
warnings during qualification and fail on them rather than suppressing them.

Validation uses R 4.6.1 and ggplot2 4.0.5 in an isolated library. The installed
CRAN binaries of ggplot2 and pander targeted a newer R patch release, so both were
rebuilt from source into that library. Shared libraries were not changed.

- Expanded plot/frozen-output checks: 315 assertions passed, without reported
  warnings, failures, errors or skips.
- Strict Level 1 qualification: 216 assertions passed, including both actual Word
  report variants, local DEM maps, native-value sampling and the frozen contract.
- Hydraulic report, overview-parameter and empty-label regression checks: 35
  assertions passed, including actual Level 2/2b/3 and bankfull Word reports.
- Native routing regression tests: 32 assertions passed after the build change.

`R CMD build` and `R CMD check --no-tests --no-manual --no-vignettes` completed
with `Status: OK` (zero errors, warnings or notes), including a fresh C++17 build,
installation/loading, static checks, help checks and examples. Production source
matches the staged changes; the existing authentication-test redaction was also
preserved in the temporary check snapshot. Tests ran separately as described
above. The package check does not claim a complete integration-suite pass.

All six Word variants use real legacy Cole Creek inputs, retain three survey
dates and render three central sections to bound cost. The strict report checks
have zero warnings, failures, errors or skips. The empty-label tests also verify
that source geometry and attributes remain unchanged.

External imagery/elevation retrieval and shared-drive writes remain separate
integrations. A full-suite attempt encountered existing ArcGIS authentication
failures because the isolated session has no client configured, and was stopped;
no full-suite pass is claimed. Overview parameter tests exercise both requested
backgrounds without accessing those services.
