# Level 1 default-output regression reference

Source: fluvgeo `040c777bf1bf32861ddbe98a74d585a8acc96a1f`, before the issue 52
reporting patch. Fixture: public `fluvgeodata` 2025.04.12 Cole Creek R1 File GDBs
for 2006, 2010 and 2016. The RDS records its dependency version and input counts.

The reference contains semantic plot results, not serialized ggplot closures:
axis/title text, built layer values (including annotations and colours), facet
layouts, and DEM/hillshade map values and elevation legends. It includes all
three full longitudinal surveys and all 128 section minima/metrics, with section
profiles/maps at the downstream, central and upstream sections (1, 64, 128).
It also freezes the original argument order/defaults for all eight affected
report/plot/figure APIs, protecting existing positional calls.

Tests compare existing calls with the new arguments omitted against this frozen
reference. Do not regenerate it merely to pass a failed test. To deliberately
review a baseline, run from the repository root with the required test library:

```r
# Shell: Rscript dev/scripts/update-level-1-default-contract.R <reviewed-sha>
```

The generator reads source from that revision with `git show`; it never changes
the branch or working tree checkout. A dependency upgrade may require a reviewed
reference refresh if ggplot2's built-data representation changes. The test also
verifies fixture counts so a missing survey cannot silently reduce coverage.
