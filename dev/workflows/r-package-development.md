# R package development

## Applicable evidence

- Package metadata and dependencies: `DESCRIPTION`
- Exported interface: `NAMESPACE`, roxygen source, and generated `man/`
- Implementation: `R/`
- Behavioral verification: `tests/testthat/`
- User guidance: `README.Rmd`, vignettes, and pkgdown configuration

## Procedure

1. Inspect `DESCRIPTION`, `NAMESPACE`, relevant R functions, tests, and documentation.
2. Keep exported behavior, roxygen comments, generated help, examples, and tests aligned.
3. Prefer deterministic functions with structured return values for automation.
4. Run focused `testthat` tests, regenerate documentation when needed, then run package-level checks.
5. Review generated-file changes separately from hand-authored source changes.

For a targeted help update, generate in a scratch package and copy only the
intended Rd output back after review. Do not run `roclet_output()` on a partial
block set against this repository: its default cleanup deletes other generated
help files. Full roxygen regeneration can also reformat legacy NAMESPACE entries;
inspect the baseline and preserve unrelated existing edits.

## Warning-free reporting qualification

Run `Rscript dev/scripts/check-reporting.R` with the workstation routing and
isolated library described below. This includes Level 1 qualification and the
hydraulic report plots, real-data Word rendering for Level 2/2b/3 and bankfull
estimation, and empty-label map regression tests. All six report variants retain
three real survey dates and render three central cross sections to bound cost.
Local DEM maps are exercised. External overview fetches and shared-drive tests
are separate integrations; template parameter tests exercise the overview calls
without requesting network data.

The command rejects warnings, deprecations, failures, errors and skipped tests.
Word test workers temporarily expose chunk warnings and make them errors rather
than relying on presentation flags such as `warning=FALSE`. Fix the cause of a
warning; do not suppress it in the qualification harness. Installed packages
built with a newer R patch release can also warn when loaded: use a matching R
runtime or rebuild those dependencies from source into the isolated test library
using the intended runtime. This does not require changing the shared library.

## Representative Level 1 reporting qualification

Run `Rscript dev/scripts/check-level-1-reporting.R` from the package root after
following the workstation routing instructions. The command fails if required
packages, Pandoc, real legacy surveys, or the GDB DEM are missing; synthetic
tests alone are not a substitute. It also fails on skipped qualification tests.

On this Windows workstation, an isolated library can be prepared in PowerShell:

```powershell
$rInstall = (Get-ItemProperty 'HKCU:\SOFTWARE\R-core\R').InstallPath
$testLibrary = Join-Path $env:TEMP 'fluvgeo-52-r-library'
New-Item -ItemType Directory -Path $testLibrary -Force | Out-Null
$env:R_LIBS = $testLibrary
$env:LC_ALL = '.UTF-8' # Windows UCRT locale; avoids invalid C.UTF-8 startup settings.
& (Join-Path $rInstall 'bin\R.exe') CMD INSTALL --library=$testLibrary ..\fluvgeodata
$env:RSTUDIO_PANDOC = Join-Path $env:LOCALAPPDATA 'Programs\Positron\resources\app\quarto\bin\tools'
& (Join-Path $rInstall 'bin\Rscript.exe') --vanilla dev/scripts/check-level-1-reporting.R
```

Install the package's required dependencies and the script's stated development
prerequisites in that library first. `fluvgeodata` remains a suggested fixture
package, not a production dependency. Missing data must be repaired by installing
the complete fixture package, not by replacing file paths with empty strings or
skipping the reporting qualification. The shared test helper checks all three
Cole Creek surveys and reads their real DEM and attributes.
The sampling unit test uses a known local raster to check exact native metre
and foot values and source immutability; it does not authenticate to fetch a DEM.
Service retrieval retains its separate integration tests.

Default output is checked against a frozen pre-patch reference generated from
revision `040c777bf1bf32861ddbe98a74d585a8acc96a1f`. See
`tests/testthat/fixtures/level-1-default-contract.md` for its provenance and
deliberate regeneration procedure. The reference covers full survey profiles,
all section metrics/minima and downstream/central/upstream section maps/profiles.
Word integration tests run in fresh R children, retain all three surveys and
render three contiguous central sections to bound run time. They omit the new elevation arguments and
disable only remote overview backgrounds; local DEM maps are exercised.

For a full Word artifact comparison against that revision, install `pander`
(needed only by the historical template), then run:

```powershell
& (Join-Path $rInstall 'bin\Rscript.exe') --vanilla dev/scripts/compare-level-1-default-reports.R 040c777bf1bf32861ddbe98a74d585a8acc96a1f
```

This renders both implementations from real legacy inputs and compares the Word
canonical XML document body and every embedded image. Insignificant XML
serialization whitespace and ZIP/core timestamps are excluded; a
fixed random seed at each plotting chunk and equally suppressed lifecycle dependency-deprecation output
prevent render order from causing false differences. Other warnings are retained.
The script leaves comparison artifacts in its printed temporary directory and
exits with an error on a mismatch. It reads old sources/templates with `git show`
and never switches or resets the checkout.

Level 1 report tests write to temporary directories. The older hydraulic-report
test-output and shared-drive repairs remain outside the elevation-report commit.
Remote imagery, authorization and live-service tests remain separate
integration concerns; do not count their absence as offline reporting coverage.

The reporting command is a bounded qualification, not a substitute for the
whole package suite and `R CMD check`. Record their failures separately and
distinguish fixture/environment defects from analytical regressions.
