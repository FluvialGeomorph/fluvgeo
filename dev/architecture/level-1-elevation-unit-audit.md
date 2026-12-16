# Level 1 elevation units and the longstanding report-label bug

Updated: 2026-12-16. Status: verified baseline findings and implemented minimal
Level 1 reporting remedy in the working tree. Analytical methods and stored
dataset contracts are unchanged.

Issue: <https://github.com/FluvialGeomorph/fluvgeo/issues/52>.
Inspected baseline revisions: fluvgeo `040c777bf1bf32861ddbe98a74d585a8acc96a1f`;
FluvialGeomorph-toolbox `1e961999617b209c5c27c887a05750d9d91ec24a`.
Paths below are relative to fluvgeo unless a sibling repository is named.
Sections 1–7 describe the audited baseline; section 8 records the reporting fix;
section 9 records harness repairs, default-output comparisons and package gates.
Section 10 records backend completion and the companion ArcGIS Pro handoff.

## 1. Finding: what the historical workaround does and does not guarantee

The owner's recollection is correct for **sampled elevations and the principal
Level 1 profile plots**: a metre DEM supplies metre-valued `Z` and `DEM_Z`, and
those plots draw the existing numbers while labeling them NAVD88 feet. Merely
reading or reporting those inputs does not convert them to feet. The report has
no vertical-unit selector; `profile_units` changes longitudinal distance only.

However, the stronger statement, “consistent DEM units make all elevation
calculations correct and only labels are wrong,” is **not universally true**.
Even within the Level 1 derivation route, consistency alone is insufficient:

- `cross_section_dimensions_L1()` must receive the correct `vert_units`, passed
  through to `slope_sinuosity()`. Metre data declared as feet produce incorrect
  slopes. Consistent input values do not substitute for that argument.
- The slope method assumes longitudinal `POINT_M` is kilometres, independent
  of the horizontal CRS. The generic `flowline_points()` API defaults to metre
  measures; its kilometre/legacy profile is required for this route.
- REM thresholds must follow the native-unit convention around the artificial
  baseline 100. Raster slope has its own XY/Z conversion setting.
- Equal units do not establish equal vertical datums, height types, or epochs.
  NAVD88 is a reference, not a unit, and is not established by selecting feet.

With these qualifications, the metre and foot Level 1 slope paths are
numerically equivalent within floating-point precision and share a small
pre-existing distance-conversion error described below. Internal conversion to
feet is legitimate and does not itself make the dimensionless slope wrong.

The exception to native elevation preservation is the retained set of working
fields: `Z_smooth`, `upstream_z`, `downstream_z`, and `rise` are intended as feet.
Raw `Z` remains native. The metrics report plots both raw `Z` and `Z_smooth`, so
a metre-based dimensions table has two different elevation units to present.

This finding supports a small Level 1 presentation fix. It does not certify
metric support throughout fluvgeo, all historical workflows, or an unexamined
Ecuador project.

## 2. Elevation path from DEM to Level 1 reports

“Preserved” below means numeric units; it does not promise that unit metadata
survives every driver or intermediate operation.

| Stage / source | Numeric behavior | Unit responsibility |
|---|---|---|
| External DEM / legacy field imports | External DEMs are not universally normalized. Legacy field-import descriptions assume NAVD88 feet. | Establish units and reference from source/preparation evidence. |
| `R/get_dem.R` | Multiplies fetched metre elevations by `3.28084` before horizontal projection. | This acquisition route explicitly produces feet; external DEMs do not necessarily pass through it. |
| Toolbox `tools/_02_HydroDEM.py` | Burns minima sampled from the same DEM. | Preserves native elevation scale. |
| Toolbox `tools/_06_FlowlinePoints.py`; `R/flowline_points.R` | ArcPy samples `Z` with `z_factor=1.0`; R uses `terra::extract()` without scaling. | `Z` retains DEM units. Legacy route measures are kilometres; the generic R API also supports metre measures. |
| Toolbox `tools/_07_DetrendDEM.py`; `R/detrend.R`; `R/detrend_supported.R` | Interpolate raw flowline `Z`, smooth the trend spatially, then calculate `DEM - trend + 100`. | Elevation differences retain native units if DEM and point values agree; 100 is a native-unit baseline. |
| Toolbox `tools/_08_WaterSurfaceExtent.py` | Compares REM values with an analyst-supplied threshold. | Threshold must be in native REM units. A 103-ft REM threshold is not 103 m. For equivalent 3-ft relative depth, a metre REM with baseline 100 needs `100 + 3 * 0.3048`. |
| Toolbox `tools/_09_ChannelSlope.py` | Calls ArcGIS raster slope with an explicit `z_factor`. | Analyst must match vertical units to horizontal units. This is separate from longitudinal slope. |
| Layout / watershed enrichment | Layout uses horizontal distances; watershed area is supplied in square miles. | Neither normalizes elevations. A metric elevation patch need not change horizontal or area conventions. |
| Toolbox `tools/_13_XSRiverPosition.py`; `R/cross_section.R` | Join nearest flowline point `Z` onto each cross section. | Raw section `Z` inherits the DEM unit without scaling. |
| Toolbox `tools/_14_XSPoints.py` | Samples DEM and optional REM with scale 1, saves `DEM_Z` and `Detrend_DEM_Z`, records supplied `dem_units` as text. | Metadata declaration does not perform conversion. Across-section `POINT_M` is metres, unlike longitudinal kilometre measures. |
| `R/cross_section_points.R` | Extracts DEM/REM values with stars into the same elevation fields. | Values stay native; this function does not emit an analogous `dem_units` field. |
| Toolbox `tools/_15a_XSDimensions.R` | Passes the selected `vert_units` and smoothing settings to `cross_section_dimensions_L1()`. | This Level 1 entry point supports an explicit source-unit choice. |
| `R/cross_section_dimensions_L1.R` | Validates cross sections, calls `slope_sinuosity()`. | Raw `Z` stays native; working elevation fields become feet. |
| Toolbox Level 1 persistence / `R/sf2csv.R` | Drops geometry and writes attributes to CSV for downstream joining. | No additional unit conversion; mixed raw/working elevation conventions persist. |
| `R/fc2sf.R`; `R/gdb_raster2SpatRast.R` | Read attributes with sf and rasters with terra. | No explicit numeric normalization when loading report inputs. |
| `R/level_1_report.R`, `R/level_1_report_b.R` and their templates | Read saved inputs and assemble plots. | They do not rerun Level 1 slope or choose smoothing. `profile_units` is horizontal only. |

The separate toolbox `tools/_04b_Gradient.R` calls the same slope function but
**hard-codes `vert_units="ft"`**. For metre-valued input that route does not
honor native units automatically. It is a distinct entry point from
`_15a_XSDimensions.R`; whether an actual historical/Ecuador workflow used it
must be established from its processing records. Do not generalize support in
one wrapper to all wrappers.

## 3. Exactly what choosing smoothing changes

The switch belongs to the dimensions/gradient calculation, not report rendering.
The function defaults to `use_smoothing=FALSE` and `loess_span=0.5`; some older
comments advertise different span defaults, so the signature is the code truth.
The Level 1 toolbox wrapper passes the tool's selections through. The separate
gradient wrapper supplies TRUE and span 0.05 when its corresponding inputs are
absent.

For each processed Reach, `slope_sinuosity()` sorts by `POINT_M` and does:

| Setting | Construction of `Z_smooth` | Meaning |
|---|---|---|
| `use_smoothing=FALSE` | `Z * vert_con_factor` | Unsmoothed elevation converted to working feet. The field name remains `Z_smooth`. |
| `use_smoothing=TRUE` | `predict(loess(Z ~ POINT_M, span=loess_span)) * vert_con_factor` | LOESS-fitted elevation at the input stations, then converted to working feet. |

For source metres the factor is `3.28084`; for international feet it is 1.
Unit conversion occurs in **both** branches. Turning smoothing off does not
turn conversion off. `loess_span` has no numerical effect in the FALSE branch;
in the TRUE branch it controls the LOESS neighborhood, not the elevation unit.

The remaining chain always uses `Z_smooth`, regardless of its name or switch:

1. `upstream_z` and `downstream_z` are shifted working elevations selected by
   `lead_n` and `lag_n`. Endpoint fallbacks use maximum/minimum working
   elevations, so smoothing can also affect those fallbacks.
2. `rise = upstream_z - downstream_z`, in working feet.
3. `run` comes from longitudinal kilometre measures multiplied by `3280.48`.
4. `slope = rise / run`. Negative values are clipped to zero in the separate
   `slope_gte_zero` field; the original signed `slope` is retained.

Smoothing can therefore change `Z_smooth`, the endpoint elevations, rise,
signed slope, and clipped slope. It changes the estimated profile and gradient,
not just the appearance of a line. Differences between smoothing on and off
are intentional estimation differences, not evidence of a unit error. Later
slope consumers such as
`shear_stress()` and `stream_power()` can inherit that difference if invoked;
those are not part of Level 1 report generation.

It does **not** overwrite raw `Z`, change its units, alter stationing or XY
geometry, or affect the geometric sinuosity calculation. The input object is
also left unchanged by the returned-table calculation.

Report consequences:

- `compare_long_profile()` reads raw `Z`. Running dimensions with smoothing
  on/off does not change that raw-elevation line.
- `compare_xs_long_profile()` and `xs_compare_plot_L1()` read raw `DEM_Z`.
  They do not use the smoothing switch or `Z_smooth`.
- `xs_metrics_plot_L1()` plots both raw `Z` and derived `Z_smooth`, plus clipped
  slope. The latter two panels can change with smoothing.
- `flowline_metrics()` plots `Z_smooth` and slope and likewise reflects the
  calculation choice; it is a separate reporting consumer.

The spatial focal smoothing in DEM detrending is a **different operation**.
The inspected detrending functions use raw point `Z`, not `Z_smooth`, to create
the trend and REM. Changing the dimensions LOESS switch alone does not select
that raster smoothing or regenerate an REM.

## 4. Which Level 1 report values and labels are wrong

| Consumer | Values actually drawn | Existing label / issue |
|---|---|---|
| `compare_long_profile()` | Native raw flowline `Z`. | Always NAVD88 feet; wrong for metre data or a different/unknown datum. |
| `compare_xs_long_profile()` | Native minimum section `DEM_Z` per survey/section. | Same label defect. Annotation offsets `0.25`/`1.5` are in plotted elevation units. |
| `xs_compare_plot_L1()` | Native `DEM_Z`; section distance separately multiplied by `3.28084` for horizontal feet. | Y always NAVD88 feet. Minor Y breaks use one native unit. |
| `xs_metrics_plot_L1()` raw panel | Native section `Z`. | NAVD88 ft even when raw values are metres. |
| `xs_metrics_plot_L1()` smoothed panel | Feet-based `Z_smooth`, whether LOESS is on or off. | Feet is the correct working unit for the metre/foot calculation routes, but NAVD88 is not established. To display all elevations in metres this panel needs a temporary conversion, not just relabeling. |
| `map_xs()` | Supplied DEM's native values for colour; hillshade computed from DEM. | Legend always NAVD88 ft; `tm_shape` specifies `unit="ft"` without explicit elevation scaling. Hillshade has its own XY/Z compatibility requirement. |
| `fig_xs_profiles_L1()` | Composes `map_xs()` and three section-profile views. | Unit settings must reach every component. Version-b template calls this figure unconditionally, irrespective of `show_xs_map`. |
| `map_reach_overview(background="elevation")` | Separately fetched terrainr raster, assumed metres, explicitly converted to feet for colour. | This is not the supplied project DEM. Project unit/datum settings cannot simply be applied to its values/reference. Optional in the report. |

The standalone toolbox `_Longitudinal_Profile_Compare.R` calls
`compare_long_profile()` and shares the native-value/mislabeled-axis behavior.
The differently named `_Longitudinal_Profile.R` calls `xs_profile_plot()` on
later bankfull/water-surface dimensions, a different field contract.

## 5. Why consistent units do not certify the entire package

These are limits on the broad historical assumption, not reasons to require a
package-wide overhaul before fixing the Level 1 report:

- `xs_geometry()` converts section station metres to feet but assumes
  `DEM_Z` and detrended depths already are feet. Supplying homogeneous metre
  elevations produces feet-times-metres area, not the documented square feet.
  Consistent metre DEMs do not satisfy this later hydraulic API's contract.
- `floodplain_volume()` documents feet-valued input elevations and always
  multiplies the depth difference by 0.3048 before reporting cubic metres.
  Homogeneous metre inputs therefore give a wrongly scaled volume. This is
  unsupported input to the current API, not evidence that the raw profile plot
  silently converts metres.
- The separate gradient wrapper hard-codes feet, as described above.
- Raster slope and hillshade require compatible horizontal/vertical units;
  native elevation preservation by itself does not establish that compatibility.
- `slope_sinuosity()` uses `3280.48` instead of approximately `3280.84` ft/km.
  A synthetic exact 0.01 gradient yielded 0.0100011, about 0.011% high. This
  pre-existing constant affects both metre and foot paths.
- Its US-survey-foot factor `0.999998000004` is the reciprocal of the expected
  factor to international feet (approximately `1.000002`). This investigation
  does not certify US-survey-foot analysis.
- It returns inside the Reach loop. Multi-Reach callers require separate
  qualification; the numerical checks here deliberately use a single Reach.

## 6. Executed checks and limits of the evidence

All probes sourced current repository functions under registry-selected R
4.6.0 with installed spatial dependencies. No package code was changed, no
ArcGIS tool was executed, and no full report was rendered. Warnings included
workstation locale, dependencies built under 4.6.1, and plotting deprecations.

### Native DEM sampling and report-data check

A synthetic EPSG:3857 metre DEM, one Flowline and eight cross sections were
processed through the R sampling and plot functions. Assertions passed:

| Check | Result |
|---|---|
| `flowline_points()` versus direct raster extraction | Native `Z` preserved exactly; first value 99.95 m. |
| `cross_section_points()` versus direct extraction | Native `DEM_Z` preserved; range 100.95–107.95 m. |
| Built flowline / section profile line coordinates | Same native Y values, under NAVD88 feet labels. |
| Section longitudinal plot data | Minimum elevations remained 100.95–107.95 under the feet label. |
| Dimensions, smoothing FALSE, source metres | Raw 99.95 retained; `Z_smooth` became 327.92 ft. |
| Metrics plot data | Both 99.95 and 327.92 appeared in their respective elevation facets, both labeled ft. |

### Unit declaration and smoothing check

For a nonlinear profile, use 41 projected EPSG:32617 points indexed `i=0:40`,
100 m apart, longitudinal `POINT_M=i/10` km, with metre elevations:

```r
Z <- 100 + 0.2*i + 2*sin(i/2) + ifelse(i == 20, 6, 0)
```

Calls used `lead_n=2`, `lag_n=2`, and LOESS span 0.35, also tested against
span 0.75. Equivalent feet input was `Z * 3.28084`, matching the implementation
factor. The following assertions/comparisons passed:

| Check | Result |
|---|---|
| Metres declared `m` versus equivalent feet declared `ft`, smoothing FALSE | Maximum slope difference 0. |
| Same comparison, smoothing TRUE | Maximum slope difference `3.47e-16`. |
| Homogeneous metre data incorrectly declared `ft`, either switch | Slope was approximately 0.3048 times the correctly declared result. |
| FALSE branch versus raw elevation | `Z_smooth == Z * 3.28084`. |
| TRUE branch versus independent LOESS prediction | Matches `predict(loess(Z ~ POINT_M, span=0.35)) * 3.28084`. |
| Raw `Z`, with switch FALSE / TRUE | Preserved exactly in both outputs. |
| Sinuosity, FALSE / TRUE | Identical. |
| Changing span with smoothing FALSE | No change in working elevations. |
| Changing switch FALSE to TRUE | Maximum fitted-elevation change 4.493862 m; maximum signed-slope change 0.01193676. These are properties of this deliberately irregular synthetic profile, not universal bounds. |
| Changing span 0.35 to 0.75 with smoothing TRUE | Maximum signed-slope change 0.01064907. |
| Built raw profile line before / after smoothing | Identical Y coordinates. |

### Counterexamples to package-wide correctness

The same probe compared physically equivalent all-metre and all-foot inputs:

- A triangular section with stations 0, 1, 2 m, bed elevations 1, 0, 1 m,
  water elevation 0.5 m, and REM baseline 100 produced `xs_area=0.82021` for
  native metre elevations versus `2.690978` for properly converted foot
  elevations. The ratio is 0.3048. The former is not valid square feet.
- A four-cell projected DEM with a uniform 2 m water depth produced volume
  approximately 244.0352 from all-metre elevations versus 800.641 from
  equivalent feet elevations. Ratio approximately 0.3048; the check used
  `1e-6` ratio tolerance for raster arithmetic precision. Both physical inputs
  represent the same water volume, but only feet input satisfies this API.

These checks establish concrete behavior; they do not establish the complete
history of every deployed version. Ecuador DEMs, saved dimensions, processing
settings/logs, and issue PDF attachments have not been examined. Whether the
correct vertical-unit and raster-slope settings were used there remains unknown.

## 7. Compatibility and historical documentation

The Technical Manual `data_dictionary.csv` describes raw `Z` and `DEM_Z` as
NAVD88 feet. The ArcPy producers instead sample at scale 1; `_14_XSPoints.py`
explicitly documents native DEM units and records their declaration. There are
other dictionary/producer differences: dictionary `dem_units` is double versus
producer text, and `REM_DEM_Z` differs from producer `Detrend_DEM_Z`.

FGDB's accepted `dev/schemas/legacy-derived-feature-compatibility.md` defines
flowline-point `Z` in source DEM units and requires preservation of legacy
field names, types, units and meanings. The report fix must not reinterpret or
overwrite those stored fields. Later-stage contracts must not be declared
complete by resolving legacy conflicts silently.

The bundled `sin_flowline_points_sf` has no source-unit field. Documentation
describes feet by convention; its numeric range is not independent proof of
units or datum. Existing Level 1 validators largely establish structure and
numeric types, not vertical-unit/reference correctness. Existing slope tests
largely exercise feet inputs and structural checks, rather than proving
complete native-metre reporting.

## 8. Implemented minimal remedy and release evidence

The immediate defect is missing elevation-unit/reference presentation settings
combined with unconditional historical labels. A comprehensive unit overhaul
is not required to fix it for qualified Level 1 metre/foot inputs.

Implemented behavior:

1. Both Level 1 report APIs append `vert_units="ft"` and
   `vertical_datum="NAVD88"`. `vert_units` accepts `m` or `ft` for the native
   elevations shared by all supplied surveys. Reference text can be any
   scalar string; NULL, empty or whitespace-only text omits an unknown datum.
   Invalid settings fail before input access. No datum is inferred from units
   or horizontal CRS; no independent source/output-unit selector is introduced.
2. Preserve raw `Z`, `DEM_Z`, supplied DEM values and stored datasets. Label
   those native values correctly. No independent source/output-unit selector
   is needed for this immediate bug.
3. For `vert_units="m"`, the metrics plot multiplies only its temporary
   feet-based `Z_smooth` copy by exactly 0.3048. It does not rescale slope,
   sinuosity or area, or write back to the caller's table. Existing rounded
   analytical conversion constants remain untouched.
4. Settings propagate through both Level 1 report wrappers/templates, relevant
   profile/metrics functions, `fig_xs_profiles_L1()` and `map_xs()` legends.
   Colour keys follow the configured facet labels. Native data, existing
   annotation offsets, horizontal units, raster values and hillshade remain
   unchanged. Templates now read the corresponding report parameters rather
   than relying on ambient aerial/elevation or section-profile variables; the
   unused standard-template `pander` import was removed.
5. Treat the optional remotely fetched elevation overview as its own source;
   it explicitly produces feet colour values. Do not relabel those unchanged
   numbers as metres or assert the project datum applies to that service.
6. Scope is the fluvgeo R report APIs and templates. Existing downstream calls
   retain feet/NAVD88 defaults. ArcGIS wrapper/UI exposure is separate downstream
   integration; section 10 records the companion wrapper/archive changes and
   handoff, which are outside this repository patch.

Usage: add `vert_units="m", vertical_datum="Project reference"` to either
existing report call; use `vertical_datum=NULL` if the reference is unknown.
Neither option changes the dimensions calculation settings used upstream.

Before claiming the actual Ecuador report is correct, establish its DEM and
sampled-field units, vertical reference, dimensions `vert_units`, kilometre
longitudinal measures, and any REM/raster-slope settings used. Resolve declared
metadata conflicts from evidence; missing legacy metadata may be supplied by
the analyst. With smoothing off, `Z_smooth/Z` near 3.28084 can help diagnose a
metre-to-feet calculation but is not independent provenance. With smoothing on,
that pointwise ratio is not expected to be constant.

Verification of the patch:

- Seven focused tests in `tests/testthat/test_level_1_elevation_labels.R` pass.
  They cover native plot coordinates and annotations, legacy/default labels,
  custom and omitted datum, both smoothing branches, isolated working-elevation
  conversion, unchanged non-elevation metrics and input objects, colour keys,
  early validation, both wrapper parameter lists, execution of both templates,
  all four composite views, and actual map legends/DEM/hillshade values.
- Both templates rendered offline to HTML from synthetic native-metre inputs,
  with actual embedded section maps: standard report with a custom datum,
  version b with NULL datum. Representative profile, metrics and composite-map
  PNGs were visually inspected. A temporary PDF graphics device replaced
  `dev.new()` during this check so no interactive window was needed.
- Public help for the eight affected APIs was regenerated in a scratch package
  and only those Rd files copied back; NAMESPACE was not regenerated. NEWS
  describes the new arguments and their limits.
- The missing `centerline` dependency and its prerequisites were installed into
  an isolated temporary test library, leaving the workstation library intact.
- The initial broader checks exposed missing fixture installation and stale
  namespace dependency declarations. These were subsequently addressed and the
  reporting qualification expanded as recorded in section 9. The initial failed
  package check is not evidence against the elevation calculations or a clean
  package-wide result.

Distance constants, US-survey-foot conversion, multi-Reach behavior, general
raster XY/Z handling, and later hydraulic APIs remain separate findings. Their
existence limits the historical blanket claim but does not expand this
Level 1 display patch into an overhaul. No accepted data contract is changed.

## 9. Harness repair and default-call regression review

### Fixture and dependency causes

The legacy profile failures came from an uninstalled `fluvgeodata` package,
not absent/corrupt data in its local checkout. Installing the complete sibling
package (version 2025.04.12) restored the 2006/2010/2016 Cole Creek GDBs and the
real DEM. The original profile and metrics smoke tests then passed.

The namespace contained 28 stale unconditional imports from eight optional
packages whose current R call sites already use qualified calls/local bindings.
A globals scan found no remaining unqualified reliance on those imports.
The stale entries were removed rather than promoting all optional graphical,
network and test packages to production Imports. `pander` (other report
templates/historical comparison), `pkgload`, `withr` and `xml2` are declared in
Suggests. `methods` is declared and imported for the existing S4 slot access.
Four existing bindings now explicitly name their owners: `stats::ave` in two
network/region functions, `httr2::req_headers`, and `dplyr::all_of` in DEM sampling.
These binding repairs do not change algorithms or stored fields.
R >= 4.1 is now declared to match already-used source syntax. Two screening
message em dashes use equivalent Unicode escapes for source portability; their
visible text is unchanged. A test checks namespace declarations against metadata without counting pkgload shims
as production imports.

### Representative and repeatable qualification

`dev/scripts/check-level-1-reporting.R` checks packages, Pandoc, real surveys,
layer reads and the real GDB DEM before testing. It fails on missing prerequisites
or any skipped qualification test. It does not silently substitute synthetic
data. The workflow and isolated-library setup, including a valid Windows UTF-8
locale, are in `dev/workflows/r-package-development.md`.

The qualification passes **216 assertions, zero failures, zero errors and zero
skips**. Known dependency build-version/deprecation warnings are reported.
Coverage includes all three survey dates, 2,205 flowline points and 21,248
section points per survey, all 128 section dimensions/minima, and section
profiles/maps at 1, 64 and 128. Word integration tests render all three surveys
with three contiguous central sections, including actual DEM maps, in fresh R
children so earlier tests' devices, namespace mocks and knitr state cannot
contaminate figure capture. Each worker verifies that it loaded the intended
checkout/installed package. Missing embedded images are a failure, not ignored.

Report output goes to disposable temporary directories. The older hydraulic
report tests no longer write to HOME or an unconditional corporate share;
shared-drive checks require `FLUVGEO_TEST_NETWORK_DIR`. The skipped authorization
test now reads its token from an environment variable rather than storing one
in source. No credential value is included in the new test artifacts.

### Comparison against the pre-patch implementation

The frozen reference in `tests/testthat/fixtures/level-1-default-contract.rds`
was generated explicitly from revision
`040c777bf1bf32861ddbe98a74d585a8acc96a1f`, not from the patched functions.
It records original argument order/defaults for all eight affected APIs and
semantic plot output: labels, every built layer including colours/annotations,
facet layouts, and map DEM/hillshade values. All match with the new presentation
arguments omitted. The preserved argument prefix also protects positional calls.

`dev/scripts/compare-level-1-default-reports.R` additionally renders both
original wrappers/templates/plot functions and the current implementation from
the same real data. Both Word report variants match: canonical document bodies
and every embedded image (9 images in the standard report, 7 in version b).
The comparator fixes RNG at each plotting chunk because repelled annotation
positions are stochastic; it suppresses lifecycle deprecations equally on both
sides because their once-per-session emission otherwise depends on render order.
Other warnings remain. ZIP/core timestamps and insignificant XML serialization
whitespace are outside the comparison. No scientific values or plot differences
are normalized away.

No regression was found in these qualified default Level 1 paths. Native
elevation storage and analytical methods are unchanged. The template changes
remove reliance on ambient variables, while normal wrapper-provided defaults
retain the same report content. Remote imagery/service availability, corporate
file shares, interactive authorization, later-level metric support and the
unexamined Ecuador processing settings are not certified by this offline check.

The entire package suite and package check are separate gates; passing this
reporting qualification must not be presented as a clean package-wide result.

### Package-wide results and remaining baseline defects

With real fixtures restored, the full package test run completed with **4,655
passed assertions, six failures, 154 warnings and 25 skips**. The enclosing
`R CMD check --no-manual --no-examples` reported one ERROR (test failures), one
WARNING (non-ASCII R source, subsequently repaired with equivalent escapes) and
four NOTEs. Existing interactive/network skips remain visible; the bounded
reporting qualification requires zero skips.

| Remaining failure | Evidence and boundary |
| --- | --- |
| `estimate_bankfull`, Level 2, Level 2 b, Level 3 and elevation `map_reach_overview` tests: `invalid 'cex' value` | All five fail through the optional fetched elevation overview's graphics/legend path. Direct replay of that primitive with original revision and current code reproduces the error on both, using real legacy data and fetched terrain. The overview implementation is unchanged by this patch. Individual historical hydraulic reports were not all rerendered for this baseline replay. |
| `xs_upstream`: not every `fixed_start` is TRUE | Original and current functions both identify terminal section 128. Its fallback upstream point coincides with its own point, producing a zero cross product. `xs_upstream` and `start_left` are unchanged. Resolving orientation requires a separate geometry decision; the test has not been weakened. |

The full suite preceded the final explicit namespace bindings, source escapes
and offline sampler test. Follow-up binding, survey-screening, dependency and
sampling checks pass **263 assertions with zero failures, errors or skips**,
in addition to the reporting qualification above; these sets overlap and must
not be added as a count of unique assertions. The sampler test
now verifies exact native metre/foot extraction from a known local raster,
unchanged source values/metadata/points, and CRS mismatch rejection. It no
longer requires ArcGIS credentials just to test extraction; retrieval has its
own integration tests. These repairs do not claim that the six independent
baseline failures are resolved or that the package-wide suite is green.

The combined working tree at that stage passes `R CMD check --no-manual --no-tests
--no-examples` with **zero ERRORs, zero WARNINGs and three NOTEs**. Dependency
checks, namespace load/unload, source portability and code/help consistency
pass. The remaining NOTEs concern the existing C++11 request, nonstandard-
evaluation globals and braces in unrelated legacy help files. Tests and
examples were explicitly excluded from this final static check; the full-suite
and focused results above remain distinct evidence. `git diff --check` passes,
and the sibling fixture checkout remains unchanged.

Commit boundary: the namespace-owner fixes in network/region/watershed code,
S4 `methods` import, survey-message portability, credential-test hygiene and
older hydraulic-report output changes remain uncommitted and on hold. Their
checks above are historical working-tree evidence, not a claim about the
elevation-only commit. The elevation commit includes the reporting dependency
declarations and native DEM sampling binding/test needed by its qualification.
An isolated checkout of the exact staged elevation-only tree was qualified
again: **216 assertions passed, zero failures/errors/skips**. This excludes the
uncommitted repairs listed above and confirms the patch does not depend on them.

## 10. Backend completion and companion toolbox handoff

The backend elevation-report implementation, generated help, default-output
reference, focused/native-unit tests and durable audit are ready for review in
the working tree. No additional analytical change is required for this minimal
patch. The owner explicitly deferred the independent overview-rendering and
terminal-orientation fixes until elevation reporting is complete; do not treat
those defects as part of this patch or silently skip their package tests.

Companion `FluvialGeomorph-toolbox` changes append optional native-unit/datum
inputs in five R wrappers. Old short input lists retain feet/NAVD88; supplied
blank datum omits the reference. Existing input positions, outputs and feature
data are preserved. Offline wrapper qualification passes **217 assertions with
zero failures/errors/skips**, including matches to the real backend signatures.
No Python calculation or producer change is needed.

Only four corresponding tools are currently registered in `FluvialGeomorph.atbx`;
the standard Level 1 report wrapper is source-only. The archive contains JSON
definitions and stored scripts; three affected tools have external links, while
`XSMetricsPlotL1` originally had only embedded R. The companion archive is now
updated locally: all four tools append the new optional parameters, use external
R links and contain no stored R execution copies. Exactly 15 archive entries
changed; 408 unrelated entry payloads are byte-identical. Licensed ArcGIS Pro
smoke testing remains outstanding. Install patched fluvgeo into ArcGIS Pro's selected
R library before deploying the updated wrapper scripts/shared utility.

The exact parameter names, defaults, indexes, script-refresh steps, offline
checks and licensed acceptance steps are maintained in the sibling repository's
`dev/workflows/level-1-elevation-reporting.md`. Its read-only
`tests/check-level-1-atbx.R` validates definitions, help references, external links
and absence of embedded execution scripts. Passing offline checks does not complete licensed UI
integration. Backend test/check results in section 9 remain the release evidence;
this companion source integration does not make the full package suite green.
