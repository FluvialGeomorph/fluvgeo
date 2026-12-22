# fluvgeo 2026.12.22.9075

* Give the existing cross-section/reference-support API set a distinct development
  version so FG Studio can declare its actual minimum backend. This metadata and
  documentation alignment adds no scientific calculation changes. Earlier
  development snapshots with the preceding version are not sufficient evidence
  of the newer APIs. This does not create a release or Windows binary.

# fluvgeo 2026.11.12.9074

* Remove deprecated tidyselect column references from report plots and repair
  parameter lookup in the hydraulic templates. Apply bankfull table styling
  only to HTML/LaTeX output, and allow reach maps whose label interval selects
  no sections. Reporting qualification now rejects warnings, exposes hidden
  chunk warnings, and exercises all six Word reports. Clean package metadata,
  C++ standard, and help markup without changing report calculations or legacy
  data fields.

* Update report graphs for current ggplot2: use `linewidth` for lines and grid
  elements, `aes()` with `.data` instead of `aes_string()`, and explicit inside
  legend positions. Preserve existing widths, legend coordinates and point/text
  sizes. Draw bend centers once as annotations. Require ggplot2 >= 3.5.0 for
  inside legend support.

* Repair reporting-test prerequisites: remove stale unconditional namespace
  imports for optional packages, declare test dependencies, and state the R 4.1
  minimum already required by the source syntax. Qualify default Level 1 output
  against a frozen pre-patch reference using all three legacy Cole Creek surveys.
  Word smoke tests use temporary outputs and local DEM maps.

* Level 1 reports and their project plots accept `vert_units = "ft"` or `"m"`
  and configurable `vertical_datum` text (NULL/empty omits the datum). Existing
  feet/NAVD88 defaults remain. Native DEM, `Z` and `DEM_Z` values are preserved;
  metre metrics plots convert only their temporary feet-based `Z_smooth` copy.
  These settings do not recalculate dimensions or transform vertical references;
  the optional fetched elevation overview retains its separate source legend.

* Preserve resolved canonical Reach cut controls through final Stream ownership.
  Reconcile tributaries at their unique upstream shared-channel exit while
  retaining discarded downstream overlap evidence. Assemble unchanged canonical
  interiors between incident seam transitions. Evaluate tied local attachments
  as complete routes; explicit equal-cost review retains alternatives and a
  reproducible flagged candidate without accepting a route or frame.

* Channel reference v3 uses unique owned-endpoint component membership and
  complete native reference span. Retain internal Flowline guide excursions
  for human review without changing channel levels or permitting partial routes.

* Separate saved-corridor Stream parentage and finite-dependency interpolation
  sampling from common Flowline stationing. Retain excluded nonfinite outer
  samples explicitly; missing relevant samples still fail. Channel reference
  preparation uses channel-only regions without requiring an overbank partition.
  Preserve tributary downstream context until the physical junction is resolved.

* Inspect retained reference-cell terrain, REM and focal-neighborhood evidence
  separately from processing-fringe coverage. Partition final connected Stream
  references into exact Reach-owned physical intervals after junction trimming.
  Preserve canonical smoothed boundary crossings during supported Flowline
  division and eliminate false shared-vertex projection ambiguity from cumulative
  floating-point roundoff. Existing legacy fields and measures are unchanged.

* Add whole-route/terminal native-grid coverage inspection, including read-only
  Event support proposals; no Event edits or completeness acceptance is inferred.
  Add supported Reach-sequence assembly and declared Stream-network junction
  candidates with exact incident nodes, nonduplicated ownership and new physical
  measures. These do not accept frames or change legacy station fields.

* Add `channel_reference_candidate()` for expanded REM reference preparation,
  retaining the complete owned-core channel and separate fringe evidence.
  Supported connection candidates trim explicit owned construction intervals
  and count shared lengths once. Exact connected overlay fragments are merged;
  disconnected paths still fail. Existing section stationing is unchanged.

* Add separate Event processing-support masks, context-aware acquisition/outlet
  queries, complete-cutline validation and support lineage. Ownership products
  and legacy fields retain their established meaning.
* Add `detrend_supported()` for halo-before-trimming REM preparation and
  `trim_flowline_support()` for separating context from owned route measures.

* Add `reconcile_channel_references()` for review candidates between adjacent
  Reach-specific channel references. A contained shared-channel skeleton
  transition replaces overlap tails and partitions ownership at one shared cut.
  Original evidence and metric diagnostics remain available. Missing/ambiguous
  evidence fails explicitly; computational support and Study-frame acceptance
  remain unqualified, and existing section stationing is unchanged.

* Add explicit `station_reference="channel_centerline"` RAS-style v12 layout,
  with Reach-local metre positions on the prepared channel centerline. Existing
  callers retain Flowline-based v11 sampling and accepted pruning/routing.
  Exact reference geometry, method/type metadata and original station anchors
  accompany the layout; `check_cross_section_reference()` validates them.
  Missing or partial channel routes fail rather than using Flowline stationing.
  Manual bank edits retain anchors and flag detached positions for review.
  Channel reference identity excludes floodplain and cross-section spacing inputs.

* Method v11 extends channel bank-order/contact repair to sections with mapped
  overbanks before constructing their legs. A bounded whole-bend pass jointly
  plans outer endpoints and routes, including complete but crowded families,
  preferring useful separation and fewer unnecessary turns after full coverage.
  Accepted v10 channel pruning, saved Flowline stationing and established fields
  remain unchanged; unsuccessful proposals retain the existing layout.

* Extend cross-section layout for tributary arms and tight meanders: prepare the
  mainstem channel using its own polygon medial centerline, retain raw/removal
  evidence, associate hidden floodplain centerlines through contained geodesic
  paths, and reconsider local groups with fixed targets and a crowding preference.
  Method v10 uses depth-screened, single-attachment envelope pruning for large,
  hooked, stubby and narrow arms without repeated whole-channel splits. Raw
  evidence, attachment-depth/status diagnostics, topology guards and the
  established endpoint/Seq/ReachName contract remain explicit, together with
  inferred-direction/group-selection flags.
* Add the accepted cross-section geometry MVP: separate channel/LOB/ROB polygons
  and Voronoi-derived, cartographically smoothed centerlines; full-width,
  station-preserving channel XS segments; ordered bank/outer anchors and
  nonintersecting fixed-target overbank routing. Additional floodplain vertices
  are enabled by default without a bend-count or centerline-placement restriction.
  Channel-only and one-sided overbanks are legitimate. Joint bounded angular
  search deconflicts channel-only contact windows without a width/length
  objective. Explicit direction, coverage, order and contact diagnostics survive
  editing and persistence. Geometry and candidate-table validators preserve
  established cross_section field contracts. Hydraulic acceptance and legacy
  export remain separate workflows.

* Reuse recently prepared Hydro DEM viewports from a bounded 12-entry,
  file-backed display cache. Flowline and Flowline Points clients can share the
  crop, hillshade, and display reprojection work without retaining raster
  values in R or accumulating browser layers.
* Add `prepare_hydro_dem_display_cache()` so a background producer can
  precompute elevation/hillshade COG overviews and statistics. Immutable content
  identities keep that cache valid across atomic publication moves.

# fluvgeo 2026.10.06.9073

* Add `study_area_flowline_points()` to derive a single mouth-referenced
  kilometer frame across all Streams and Reaches in a Study Area. Stream
  corridors determine tributary parentage, confluences are projected onto the
  saved downstream Flowline, and raster-resolution-aware connection checks
  fail closed on gaps, ambiguity, multiple outlets, or cycles.

# fluvgeo 2026.10.06.9072

* Complete the uncalibrated FG Studio Flowline Points replacement profile with
  required `POINT_M_uncalibrated` and `calibration_diff` fields, one-meter
  default spacing for ordered saved Reach Flowlines, and strengthened cross-
  field validation.
* Let `cross_section()` honor explicit kilometer `POINT_M_units` while retaining
  the established implicit-metre behavior used by `{ohwm2}`.

# fluvgeo 2026.10.06.9071

* Add continuous Stream-outlet measures and explicit Reach identity to Flowline
  Points derived from ordered saved Reach Flowlines. The wrapper emits the
  ArcPy-replacement profile with `POINT_M` and `km_to_mouth` in kilometres while
  retaining the established 5 m sampling default.
* Make `flowline_points()` retain the input projected CRS, accept an optional
  offset and explicit measure-unit profile, handle arbitrary single-layer DEM
  names and fail explicitly on invalid spacing or missing sampled elevations.
  Its existing three-argument metre-based call remains compatible for current R
  clients such as `{ohwm2}`.
* Strengthen Flowline and Flowline Point validators for exact legacy fields,
  geometry, finite values, coordinate agreement, measure ordering and the
  explicit FG Studio kilometer replacement profile.

# fluvgeo 2026.10.06.9070

* Divide a topology-selected, smoothed Stream path deterministically into one
  continuous Flowline per saved Reach using ordered retained-segment transitions,
  exact shared endpoints and fail-closed mapping checks.
* Extend `flowline()` with an opt-in topology-preserving direction mode while
  retaining the historical DEM endpoint orientation as its default.

# fluvgeo 2026.10.05.9069

* Qualify the historical 2–5 map-unit range as progressively more aggressive
  bounded `smooth_flowline()` candidates for analyst selection.

# fluvgeo 2026.10.05.9068

* Add bounded `smooth_flowline()` Gaussian-kernel smoothing with the historical
  2-map-unit Flowline default, fixed endpoints and recorded validation evidence.

# fluvgeo 2026.10.05.9067

* Add deterministic `select_stream_mainstem()` path selection from a directed
  synthetic Stream Network using full-route NHDPlusV2 reference agreement,
  longest-path resolution and retained source-segment evidence.
* Allow `flowline()` to accept correctly defined projected terrain linework while
  preserving its historical WGS84/Web Mercator GeoJSON repair behavior.

# fluvgeo 2026.09.29.9066

* Replace the unavailable Mapbox aerial background with credential-free USDA
  NAIP imagery. Requests are bounded to the mapped reach and cached for the R
  session so repeated rendering does not repeat the download.
* Add native, file-backed synthetic stream extraction from a reviewed Hydro DEM:
  outlet approximation, compact Priority-Flood conditioning, resolved D8 routing,
  upstream-cell accumulation, hectare thresholding and consolidated GeoPackage
  linework. Threshold-only updates reuse saved direction and accumulation rasters.
* Allow viewport display without building missing full-raster pyramids. Reuse
  existing caches; otherwise calculate hillshade only on the bounded display
  window, leaving analytical elevations and input files unchanged.

# fluvgeo 2026.09.29.9065

* Restrict cutline zone calculations to a padded, grid-aligned cutline envelope.
  Merge the resulting patch over the complete source using file-backed native
  operations, preserving elevations, NoData, grid, CRS, units and provenance.

# fluvgeo 2026.09.29.9064

* Cache elevation and hillshade COG display pyramids independently of source
  DEMs; viewport extraction uses GDAL overview-aware window reads.
* Identify NoData cutlines individually and apply valid cutlines while reporting
  omitted lines. Fully covered cutlines no longer block other cuts.

# fluvgeo 2026.09.29.9063

* Clip geographic view bounds to the DEM before local projection; wrapped/world
  views and views outside terrain no longer fail with a crop-overlap error.
* Add file-backed cutline hydro modification with touched-cell zones, minimum
  elevations, deterministic shared-cell assignment and retained source masks.

# fluvgeo 2026.09.28.9062

* Prepare cropped elevation and hillshade views for close-scale channel inspection,
  retaining analytical inputs and reporting whether display aggregation occurred.

# fluvgeo 2026.09.28.9061

* Identify matching horizontal and vertical datums independently of projection
  and units, avoiding unnecessary datum choices while retaining review for
  distinct realizations and unresolved or epoch-dependent references.

# fluvgeo 2026.09.28.9060

* Add reference-pair operation catalogs for terrain transformation planning.
  Retain full pipelines, local grid checksums, area screening and software/database
  identity. Missing-resource, ballpark and epoch-dependent operations remain
  visible but unselectable. Discovery neither selects nor executes an operation.

# fluvgeo 2026.09.28.9059

* Template-driven DEM mosaics support differing source cell sizes/alignment in
  one CRS. Consecutive compatible tiles are joined before bilinear resampling;
  outputs retain saved first/last-valid priority, compound CRS and elevation units.

# fluvgeo 2026.09.28.9058

* `mosaic_terrain_tiles(template=...)` joins compatible native-grid DEM tiles with
  interpolation support, then bilinearly resamples to a same-horizontal-CRS
  template. Output retains source elevation units and compound CRS. Existing
  calls without a template retain source-grid behavior.

# fluvgeo 2026.09.24.9057

* Mosaic a requested source-grid window directly from saved DEM files with native file-backed terra crops before assembly. Existing full-tile calls remain supported.

# fluvgeo 2026.09.23.9056

* Add native terra conversion from explicit NAVD88 metre elevations to international feet, preserving the horizontal grid and Float32 storage.

# fluvgeo 2026.09.23.9055

- Add `mask_terrain_mosaic()` to apply a saved aligned one/NoData raster using
  native terra crop/mask. Preserve the terrain grid, datatype, full CRS and units;
  compare horizontal CRS components when terrain has a compound vertical CRS.
  Real Reach-window tests cover retained elevations and excluded cells.

# fluvgeo 2026.09.23.9054

- Add `mosaic_terrain_tiles()` for native, file-backed joining of compatible
  source-grid elevation tiles with explicit first/last-valid precedence.
  No resampling or elevation conversion. Initial validation uses small windows
  from actual downloaded DEMs; full Stream assembly is not yet integrated.

# fluvgeo 2026.09.22.9053

- Inspect receipt-bound source DEMs with one cold checksum read and optional
  session-owned metadata/display caches. Explicit refresh rechecks integrity.
- Reuse Study Area masks across Streams, consolidate native summaries,
  and reopen managed masks without repeated raster scans or temporary mask writes.
- Repair horizontal warping by removing the deleted custom block dependency.
  Use native summaries; remove cell/row-width/disk-estimate admission rules and
  forced working precision/memory settings. Preserve explicit no-vertical-shift
  behavior and Float32 storage. Affine rotated/unequal-spacing sources and
  ordinary overviews no longer receive blanket rejection.

# fluvgeo 2026.09.22.9052

- Fetch all source DEM catalog pages; `max_records` now controls page size.
- Stream downloads without file-size or healthy-transfer-duration caps, including
  when executing legacy requests. Retain connection/idle recovery and cancellation.
- Reuse verified local files across refreshed selection metadata when source ID,
  collection, URL, and known size match. Remote freshness remains unchecked.

# fluvgeo 2026.09.21.9049

- Default horizontal terrain outputs to Float32 storage with Float64 working
  precision. Float64 storage remains explicit opt-in. Verify aligned samples
  after storage rounding and reject samples outside Float32 range.
- Add Float32 preflight byte estimates while retaining the Float64 estimate
  for compatibility. No shared runtime or analyst source files are changed.

# fluvgeo 2026.09.21.9048

- Add a bounded horizontal terrain warp with explicit 2D operation selection,
  disabled vertical shifts, Float64 output and retained compound-CRS evidence.
  Static projected CRSs must share an identified geodetic reference. Datum/epoch
  operations and nonidentity scale/offset remain blocked. No app mosaic workflow
  or production runtime is enabled by this backend qualification increment.

# fluvgeo 2026.09.21.9047

- Add verified hierarchical One/NoData Stream and Reach masks with saved Event spacing,
  shared-anchor subwindows, strict center membership, parent intersection,
  bounded block I/O, resource admission and immutable attempt manifests.
- Add mask reopening/checksum verification and reuse group validation in preflight.
  No source elevation operations or DEM mosaics are enabled.

# fluvgeo 2026.09.20.9046

- Add read-only Stream/Event preflight with shared-anchor grid envelopes and
  storage estimates, receipt-bound source screening, exact linear-unit conversion
  and stale-input checks. No masks, mosaics or elevation operations are enabled.

# fluvgeo 2026.09.20.9045

- Add conservative acquisition-month proposals and immutable local acquisition
  groups with reviewed collection/Stream membership, explicit Event spacing,
  retained date evidence and optional links to existing Reach Events.
- Preserve Reach Event ownership and original assets; no masks, mosaics or
  coordinate operations are added.

# fluvgeo 2026.09.20.9044

- Add metadata-only vertical target specification, local vertical CRS discovery,
  explicit elevation units, coordinate epoch/evidence and intended model fields.
- Context schema 7 preserves the structured target through later revisions;
  earlier schemas remain readable. No source or elevation conversions occur.

# fluvgeo 2026.09.20.9043

- Discover projected EPSG systems for Study Area bounds from the installed PROJ
  database through sf/GDAL, including area coverage, datum, exact units and catalog
  provenance. No network search or automatic selection is performed.
- Block epoch-dependent analysis choices until an explicit coordinate-epoch
  workflow is qualified; definitions may still be explored in the catalog.

# fluvgeo 2026.09.19.9042

- Add projected 2D Study Area analysis CRS validation and immutable recording of
  canonical WKT with boundary checks and attributed rationale. Source geometry
  and vertical references are preserved. Existing terrain processing records
  block changes pending a product migration workflow.
- Preserve UTF-8 GeoPackage text across context revisions under the Windows C
  locale, including non-ASCII characters in coordinate-system WKT.

# fluvgeo 2026.09.19.9041

- Elevation previews accept validated source pixel windows and report whether
  display data were downsampled. Value and mask reads use the same exact window;
  source files and receipts remain unchanged.

# fluvgeo 2026.09.19.9040

- Add bounded source-grid elevation previews for recorded DEM downloads. The
  receipt-bound worker samples base pixels and embedded masks, applies band
  scale/offset, and verifies the unchanged original source afterward. Temporary
  displays do not establish terrain suitability or create analytical terrain.

# fluvgeo 2026.09.19.9039

- Inspect a downloaded DEM against its immutable receipt, then compare ordinary
  and embedded compound-CRS metadata. Reader observations now include grid size,
  source-coordinate spacing, units, affine transform, type and declared NoData.
  Inspection is read-only and does not establish terrain suitability.
- Additive API consumed by FG Studio 9029; no other client migration required.

# fluvgeo 2026.09.19.9038

- Prepare, execute, cancel and read local source DEM download attempts from saved
  selections. Sequential bounded transfers preserve original files, SHA-256
  identities, immutable receipts and per-file failures. Offline reopening and
  reuse verify local integrity; acquisition does not establish terrain suitability.
- Adoption is limited to FG Studio's isolated development library. Existing
  selection/context/Event contracts and other clients remain compatible.

# fluvgeo 2026.09.19.9037

- Clarify that an empty Stream DEM tile query does not imply absence elsewhere
  in the Study Area.

- Save/read immutable Stream DEM file-choice snapshots with source and query
  evidence. Choices are acquisition intent, not downloaded or accepted terrain.

# fluvgeo 2026.09.19.9036

- Find source DEM file metadata for a Stream polygon using supported USGS source
  directory links and CRS-aware file-bound intersection. Query limits, failures
  and unsupported links are explicit; no raster downloads or schema migration.

# fluvgeo 2026.09.19.9035

- Expose explicit reported DEM pixel size in meters and screen the owner-required
  1 m-or-finer resolution without asserting scientific suitability. Unknown raster
  resolution is not inferred from lidar point spacing.

# fluvgeo 2026.09.19.9034

- Review product-specific catalog evidence without assuming availability.
- Retain explicit DEM/point-cloud acquisition plans in v2 selection snapshots;
  v1 remains readable. No downloading, processing or Event creation is implied.

# fluvgeo 2026.09.19.9033

- Discover reported Survey Collections using bounded USGS 3DEP/USIEI queries,
  with catalog-specific success, partial and failure evidence.
- Save/reopen immutable GeoPackage selection-intent snapshots without creating
  Survey Events, downloading data or inferring cross-catalog acquisition identity.
- Survey Collection terminology is distinct from FGDB Collection of Study Areas.

# fluvgeo 2026.09.17.9032

- Add snapped saved-Reach splits in the inherited metric CRS, regenerating two
  buffered extents while retaining one identity and naming a new Reach.
- Preserve source COMIDs separately from versioned local piece IDs/assignments.
  Add/Combine continue after splitting; earlier evidence and contexts survive.
- Refuse dependent Survey Events, linked terrain/network references, ambiguous
  chains, endpoint cuts and distant clicks rather than guessing reassignment.

# fluvgeo 2026.09.17.9031

- Add identity-preserving Stream/Reach name revisions with parent-scoped name
  validation. Source evidence and all geometry/child records remain unchanged.
- Add whole-network downstream-to-upstream ordering without a navigation origin.
  Saved Stream segment readers derive Reach candidate order from original
  reference lines, not clipped geometry, selection order or numeric COMIDs.

# fluvgeo 2026.09.17.9030

* Allow one or more retained Stream segments to define one new Reach. Preserve
  every source ID, inherited buffer settings and prior single-segment mappings.
* Add reviewed saved-Reach merging under one selected retained identity. Preserve
  Survey Event IDs/attributes, redirect retired parents, retain earlier revisions,
  and block unresolved source evidence or linked network/terrain manifests.

# fluvgeo 2026.09.16.9029

* Read retained Stream segments and preview/save one Reach per segment, inheriting
  buffer settings and processing CRS. Verify source checksums and containment;
  preserve previous records and retain Reach evidence without live discovery.

# fluvgeo 2026.09.15.9028

* Add read-only `order_drainage_flowlines()` for branch-aware upstream/downstream
  browsing of NLDI reference channels using sfnetworks/igraph. Preserve all
  features and label unresolved order; no geometry repair or new service query.

# fluvgeo 2026.09.15.9027

* Stream corridors now clip selected lines before buffering, then clip the
  resulting area. Preserve original and clipped line evidence with per-source
  retained lengths. Crossing selections no longer fail simply for crossing.
* Replace unlabelled longitude/latitude topology with sf/GEOS operations in an
  explicit local metric CRS, using sf/lwgeom geographic edge densification.
  Document the regional domain, 1 mm grid and 2 mm numerical margin; these are
  not source-accuracy claims. Boundary-aware previews retain their metric CRS.
  Unrestricted spherical previews remain compatible.

# fluvgeo 2026.09.15.9026

* Fix false containment rejection after clipping against slanted Study Area
  edges. If the polygon predicate fails, verify the actual outside difference
  with GEOS overlay. No tolerance, boundary expansion or source edits are added;
  genuinely outside geometry still fails. Line coverage remains strict.

# fluvgeo 2026.09.15.9025

* Stream corridors now require line coverage, then clip buffer overflow to the
  Study Area. Preview exposes original area, clipping flag and removed area;
  saved evidence retains clipping details. Source lines remain unchanged.
* Use boundary-inclusive GEOS topology on stored WGS84 coordinate edges for
  containment and clipping, avoiding S2 coincident-edge endpoint artifacts.
  S2 metric buffering remains unchanged; unrestricted previews remain supported.

# fluvgeo 2026.09.14.9024

* Add `preview_stream_corridor()` for explicit per-side metre/international-foot
  buffers using sf/S2. An approximate outer buffer, not floodplain delineation.
* Add read-only `check_study_area_containment()` with inside/outside/unknown
  results and boundary-inclusive spherical coverage.
* Add `add_study_stream_corridor()` to publish one contained Stream with retained
  line/parameter evidence. Existing spatial identities remain; a single names-only
  Stream can receive an area by ID. Legacy context interfaces remain unchanged.

# fluvgeo 2026.09.14.9023

* Add `combine_study_area_polygons()` for explicitly selected polygon candidates.
  Spherical union returns a reviewable WGS84 boundary, retaining holes and
  disconnected parts without repair, buffering, simplification or file writes.

# fluvgeo 2026.09.14.9022

* Drainage discovery preserves per-request warnings and distinguishes explicit
  empty results, transport failures, and unresolved responses. The additive
  `status$outcome` field leaves existing available/unavailable status compatible.
  NULL without transport evidence is never interpreted as no coverage.
* Optional `include_names` adds attribute-only GNIS channel-name lookup by COMID.
  Default behavior for existing callers remains unchanged; failed name enrichment
  retains the candidate geometries and reports its own outcome.

# fluvgeo 2026.09.14.9021

* Add `locate_drainage_stream()` and `get_drainage_context()` for review-only
  drainage discovery through hydrogeofetch. A near-channel click is snapped
  within 200 m; distant trace results are rejected. Return WBD 2025 HUC12,
  catchment-based basin and distance-limited upstream/downstream channels with
  per-layer availability. No project geometry or hierarchy is created or changed.

# fluvgeo 2026.09.14.9020

* Add opt-in `study_area_purpose` to Study Area creation/revision. Schema 6
  separates the current customer question from retained analyst/provenance notes;
  NA explicitly clears Purpose. Existing calls and schema 1-5 reads are unchanged.
  Define Study Area reports display current Purpose separately from supporting notes.

# fluvgeo 2026.09.13.9019

* Added `clip_terrain_to_aoi()` and `terrain_clip_report()`: real AOI crop/mask
  execution with automatic receipts, exact retained-value checks, preserved
  source data and a compact visual review. This first writer slice requires
  self-contained projected 2D GeoTIFFs and same-CRS polygon AOIs. No unit/datum
  conversion, event reassignment or retrospective account entry is performed.

# fluvgeo 2026.09.13.9018

* Record ordered terrain preparation accounts in schema-5 Study Area snapshots,
  linked to source-use claims and optional retained processing documents. All
  report views show supplied steps, unknowns and next actions. Literal parameters
  are not executed; no source claim, terrain reference or scientific finding is changed.

# fluvgeo 2026.09.13.9017

* Retain selected metadata snapshots and processing records against source-use
  accounts in schema-4 contexts. Copies are fingerprinted, older snapshots are
  preserved, and all report views show fresh attachment integrity and next actions.
  No source claim is promoted and no processing execution is inferred.

# fluvgeo 2026.09.13.9016

* Record attributed terrain source-use evidence in new schema-3 Study Area
  snapshots. Candidate, recorded-use and rejected claims remain distinct;
  target fingerprints prevent transferring claims to replaced terrain bytes.
  All three report views share the evidence and next actions. No source matching,
  metadata acceptance, terrain processing or client deployment is performed.

# fluvgeo 2026.09.12.9015

* Protect shared gt table fragments as raw HTML during Markdown rendering, so
  generated CSS is not rewritten into paragraphs. No data or schema changes.

# fluvgeo 2026.09.12.9014

* Record or revise explicitly attributed Study Area analysis-reference choices in
  new context snapshots. Choices use schema 2; schema-1 inputs remain readable.
  Reports reuse saved choices without changing DEMs, manifest assertions,
  scientific assessment or source lineage. Proposals and recollections remain
  qualified; recording does not certify transformation execution or CRS validity.

# fluvgeo 2026.09.12.9013

* Improve early-workflow HTML report tables using the user-selected gt package,
  padded separated cells, clear headers, alternating rows, wrapped text and contained
  horizontal scrolling for wide inventories. Report width adapts to the viewport.
  Data, decisions, row order and report workflows are unchanged. gt is
  now declared as a suggested dependency, required for these HTML renderers.

# fluvgeo 2026.09.12.9012

* Saved Study Area summaries/reports opt in to deterministic reference review of
  explicitly selected event DEMs. File observations, existing manifest assertions
  and supplied project choices remain separate; blocked files are not substituted.
  No saved context, metadata or scientific acceptance is changed.
* Record the FG boundary between AI-assisted development and user tooling that
  does not depend on AI services. Future AI experiments require separate approval.

# fluvgeo 2026.09.12.9011

- Added `terrain_reference_review()` and optional terrain evidence in the survey-
  opportunity report: file declarations, evidenced analysis choices and preparation
  history stay separate, with detailed definitions collapsed. Read failures and
  unknown references remain visible; no metadata acceptance or conversion occurs.

# fluvgeo 2026.09.12.9010

- Added read-only `inspect_terrain_vertical_reference()` to compare ordinary GDAL
  CRS exposure with internal compound-CRS declarations. Preserves observed units
  and definitions without accepting metadata, modifying terrain or changing
  existing intake manifests.

# fluvgeo 2026.09.12.9009

- Added offline `survey_opportunity_summary()` and a self-contained R Markdown
  `survey_opportunity_report()` for one Study Area/focus. Multiple catalogs,
  existing event intervals, explicit review evidence and search limitations remain
  distinct; no source identity, new acquisition or scientific comparability is inferred.

# fluvgeo 2026.09.11.9008

- Removed the experimental finite-cell/rectangle coverage API and report metrics:
  intentional AOI masking is not missing-data or quality evidence.
- Added `record_study_terrain_metadata()` for evidenced, attributed initial
  elevation-unit/vertical-reference entries without altering raster data.

# fluvgeo 2026.09.11.9007 (withdrawn experiment)

- Added read-only `review_study_terrain_coverage()` for explicitly selected event
  terrain: whole-grid finite-cell counts and optional Reach coverage fractions.
  Optional reporting adds a coverage table/chart without resampling or acceptance.

# fluvgeo 2026.09.11.9006

- Added `associate_study_terrain()` for explicit event-to-GeoTIFF selection,
  preserving prior artifact snapshots in a new manifest and linked context.
- Define Study Area reports display terrain associations, integrity/grid status,
  unknown vertical metadata and the next scientific review decisions.

# fluvgeo 2026.09.11.9005

- Added `record_study_survey_event()` for explicit acquired-event inventory under
  existing Reaches, preserving date precision and existing identities.
- Define Study Area reports summarize recorded acquisitions and distinguish
  source references from verified terrain links and comparison readiness.

# fluvgeo 2026.09.11.9004

- Added `set_study_reach_areas()` to assign or revise explicitly keyed polygons
  without changing Reach identities, parentage, events or other context.

# fluvgeo 2026.09.11.9003

- Added `add_study_reaches()` for progressive, explicitly parented Reach additions
  that preserve existing hierarchy, event identities and linked evidence.
- Define Study Area reports show Reach names/parents, optional areas and Streams
  still lacking Reach definitions. Partial inventories do not imply completeness.

# fluvgeo 2026.09.11.9002

- Added `define_study_streams()` for an explicitly named initial inventory with
  optional native polygon areas under a saved Study Area. Existing Streams or
  related hierarchy/network records are refused, not re-identified.
- Define Study Area reports add a numbered Stream inventory and optional area map.

# fluvgeo 2026.09.11.9001

- `revise_study_context()` can explicitly supply or replace the Study Area
  boundary, preserving identity, other records and source context. Requires a
  valid single XY polygon feature and an appended source/rationale note.
- Define Study Area reports map supplied boundaries in their stored CRS.

# fluvgeo 2026.09.11.9000

- Added `study_context_report()` for explicit terrain/definition/staging views
  of saved context, and optional `report_purpose` for name/note revisions.
  Existing calls retain Terrain Development reporting; view selection does not
  alter the context schema, study identity or acquisition/acceptance semantics.

# fluvgeo 2026.09.10.9001

- Added `start_study_context()` for genuinely new, named drafts with optional
  purpose/scope notes, using the existing saved context and one new local UUID.
  Added `define_study_area_report()` as a prospective design view, without
  legacy-staging prerequisites or terrain gates. No geometry or Survey Events
  are inferred. Existing context, revision and reporting APIs remain compatible.

# fluvgeo 2026.09.10.9000

- Added read-only `inspect_legacy_staging()` and optional `legacy_staging` report
  input for FileGDB source-layer inventory and missing staging structure.
  Added `study_staging_report()` to separate project reconstruction and analyst
  decisions from terrain-quality reporting, using the existing shared context.
  No dates, identities, clean-source approval or conversion readiness are inferred.

- Added `revise_study_context()` for intentional Study Area display-name changes
  and appended scope notes, saved in a new same-folder context copy with optional
  refreshed reporting. Other records and evidence links remain unchanged. No
  identity reconciliation, in-place replacement or acceptance is performed.

# fluvgeo 2026.09.9.9000

- Added new-file Study Area context GeoPackage persistence and read-only reopening
  for Terrain Development reports. Supplied hierarchy, optional AOIs, event
  inventory, forensic interpretations and notes persist with pinned relative
  network/manifest links. No identities, raster selections or acceptance are
  inferred. Existing network-only and terrain-intake APIs remain compatible.

# fluvgeo 2026.09.4.9000

## Terrain Development reporting

- Added optional `event_links` to `write_terrain_manifest()` (intake schema 2):
  explicit file/event associations, evidence, attribution and report-DEM choice.
  Reports resolve these links and reopen selected unblocked event grids; missing
  context/files remain findings and conflicting DEM choices fail. Schema-1
  calls remain compatible. This is not FGDB identity reconciliation or acceptance.

- Polished the scope and next-action presentation with labelled facts, paragraph
  separation and an explicit review-order explanation instead of a "Group" column.
  Geographic hierarchy and network Configuration/Observation records now have
  separate diagrams. Supporting-record inventories are unchanged; no new UI
  framework, dependency or summary contract is introduced.

- Added a grouped review overview and expandable supporting record, keeping maps
  and study structure visible without showing every technical table by default.
  Summary schema 2 gains `review_actions` and `review_action_members`; original
  findings and decisions are preserved. Blocking checks stay visible even when
  no human-input flag is set. This is presentation triage, not a readiness verdict.

- Added `write_terrain_manifest()` and `inspect_terrain_folder()` for a portable
  selected-file intake inventory, plus optional `folder_manifest` reporting.
  Checks cover missing/changed files, relative-path safety, raster metadata,
  known companions and vertical-reference gaps/conflicts. This is not a complete
  event manifest, archive converter or FGDB acceptance. The Cole Creek demo now
  supports `--folder` for verified GeoTIFF copies and an intake-aware report.

- Extended the report with a Study Area hierarchy/network relationship diagram,
  per-event evidence matrix and terrain extents, plus a forensic archive
  interpretation ledger. Named Study Areas can be described before an AOI is
  supplied. New optional `survey_dems` and `reconstruction` inputs preserve
  explicit associations and decisions without creating hierarchy or acceptance.
  Summary schema 2 adds reusable visual data and limited stage-specific prompts;
  the renderer still accepts schema-1 summaries. Added a bounded Cole Creek
  GeoPackage conversion probe; this is not a general archive migration adapter.

- Added read-only `terrain_development_summary()` and offline HTML
  `terrain_development_report()` for pre-Level-1 scope, terrain extent, selected
  Streams/Reaches, Survey Event inventory and network findings. Missing context
  stays explicit; no dates, AOIs, acceptance or Level 1 readiness are inferred.
  Added a Cole Creek R1 demonstration using the retained 2006/2010/2016 data and
  the new GeoPackage path, without ArcPy or source-data modification.

## Stream Network relations

- Added `accept_stream_network()` for explicit, validated local acceptance, with
  reviewer provenance and appended validation history. It never supplies missing
  inspection decisions. Added new-file GeoPackage write/read with staged exact
  value/geometry round-trip checks, UTC timestamps, and retained lineage/reviews.
  Drafts can be saved unresolved; accepted state is revalidated. File-geodatabase
  binding, UPDATE/overwrite, reopening, and enterprise loading remain deferred.

- Added explicit `classify_stream_network_segments()` decisions with structured
  role values and ordered operation provenance, without approving inspections.
  Added read-only `validate_stream_network()` for WORKING/ACCEPTANCE checks on
  retained networks: recomputed geometry/connectivity, memberships, node and
  connection consistency, source/operation references, and current review
  decisions. PASS is not observation acceptance. Stale approvals and unqualified
  partial legacy observations remain blocking. Geometry assessment is shared
  with preparation instead of implementing a second set of spatial checks.

- Added `connect_stream_network()` and optional preparation `connect = TRUE`.
  Exact endpoints receive reusable candidate node UUIDs; hydroloom derives
  and orders all downstream relationships, including diversions. Storage
  geometry and source lineage are preserved. Unresolved direction, ambiguous
  geometry, or directed cycles defer assignment. Role/acceptance review remains
  explicit. The default seven-table return remains unchanged; opting in adds
  node and connection tables and records ordered node-assignment operations.

- Added `build_logical_stream_links()` using sfnetworks to join degree-two
  continuations without a length cutoff. It preserves source membership,
  declared boundaries, junctions, and questionable geometry. Preparation opts
  in with `consolidate = TRUE`, before DEM orientation, with many-source lineage
  and ordered consolidation/direction operations. Raw endpoint coverage still
  gates automatic processing. No snapping, node assignment, or acceptance.

- Added reusable `orient_lines_from_dem()` and an optional `dem` argument to
  Stream Network preparation. Supported endpoint comparisons now resolve
  direction automatically, with reversals, evidence, and operation history.
  `flowline()` uses the same method and warns when direction is unresolved.
  Endpoint evidence distinguishes outside-extent from in-extent NoData values.
  Automatic network preparation rejects incomplete DEM coverage;
  `VALIDATE_ONLY` exposes coverage diagnostics without applying corrections.

- Added `prepare_stream_network_from_features()` for retained-source topology
  checks and linked pending spatial inspection features. It flags unresolved
  direction, duplicate/closed/self-intersecting lines, interior intersections,
  and endpoint near misses without applying repairs or accepting candidates.
- Fixed normalization of mappings whose optional `reach_id` column is entirely
  `NA`.

- Added `normalize_retained_stream_network()` to create candidate governed
  segments, source lineage, and working validation results from retained legacy
  Stream Network features using an explicit per-feature identity mapping.

## Dependency update

* Replaced the retiring `nhdplusTools` dependency with its supported successor,
  `hydrogeofetch`. The existing watershed lookup continues to use
  `get_raindrop_trace()` and `get_split_catchment()` with their preserved APIs.

## Stream Network relational model

* Added constructors for Stream Network Configuration, Configuration–Stream
  membership, and time-specific Stream Network Observation tables. The
  constructors validate governed identities, cardinality, temporal precision,
  provenance, units, and lifecycle defaults without requiring FGDB access.

## Bug fix

* Added explicit required, optional, and skipped watershed lookup modes to
  `cross_section()`. Clients that do not require drainage area can now continue
  cross-section processing when the remote watershed service is unavailable.
  `check_cross_section()` now applies the same validation policy, and
  geometry-focused tests no longer depend on live watershed lookup.

***

# fluvgeo 2025.07.08

## Bug fix
* Fixed a bug in the `floodplain_volume` and `hydroflatten_dem` functions when the input raster extents did not match. 

***

# fluvgeo 2025.06.18.3

## Minor Changes
* Updated terminology from "detrended elevation" to "relative elevation". 

***

# fluvgeo 2025.06.12

## Minor Changes
* For the `get_leaflet` function, exposed zoom as a parameter. 

***

# fluvgeo 2025.05.03

## Major changes
* Adopted the `nhdplusTools` r package to gain access to USGS Network Linked Data Index (NLDI) services. 
* Added the `pt_watershed_area` function to retrieve delineated watersheds from NHDPlus via the NLDI. 
* Incorporated the `pt_watershed_area` function into the processing steps for cross sections to identify NHD reaches (reachcode, comid) and calculate upstream drainage basin areas. 

## Minor changes
* Added hillshading to the `get_terrain_leaflet` function. 
* Added channel_ and floodplain_polys to the `get_results_leaflet` function. 

***

# fluvgeo 2025.04.19

## Major changes
* Added several functions to support use in Shiny web apps:

  * Renamed the `dem2rem` function to `detrend` to support the return of both an `rem` and `trend` surface. Trend surfaces can be used to model water surfaces. 
  * `water_surface_area` - Derive a polygon representing the water surface area at a specified `rem` elevation. Eliminates disconnected off-channel areas and simplifies the geometry. Used to create `channel_poly` and `floodplain_poly` sf objects. 
  * `xs_pts_classify` - Classifies cross_section_points as falling in the channel and floodplain. 
  * `hydroflatten_dem` - Uses a `trend` surface to add a water surface to a dem. 
  * `floodplain_volume` - Calculates the volume between two surfaces, such as a DEM and water surface. 

* Updated the `detrend` function to not extend the interpolated `trend` surface beyond the extent of the input `flowline_points`. This was required to prevent extrapolation of the surface at each end of the reach beyond the available input data. In many cases, this extrapolation was distorting the `trend` surface at each end of the reach. 

** Minor changes
* Updated `get_dem` to enable multiple threads for download. 

## Bug fix
*

***

# fluvgeo 2025.04.17

## Bug fix
* Remediation of apparent `terra::SpatRaster` object corruption. Was getting error: "expansion is not yet allowed" when nothing seemed to be wrong with the extent, crs, or resolution of the object. 

***

# fluvgeo 2025.04.14

## Bug fix
* Fixed documentation mistake which prevented building package from source on linux. 

***

# fluvgeo 2025.04.12

## Major changes
* Start using the new data package `FluvialGeomorph/fluvgeodata` for testing newly added functions. 
* Added new functions to support `fluvgeo` use in shiny apps:

  * `flowline` - Create a valid flowline object from raw linework. 
  * `flowline_points` - Create a valid flowline_points object from a flowline object. 
  * `cross_section` - Create a valid cross_section object from raw linework. 
  * `cross_section_points` - Create a valid cross_section_points object from a cross_section object.
  * `dem2rem` - Convert a DEM to an REM. 
  * `get_dem` - Get a DEM from the latest ESRI terrain image server.
  * `get_leaflet` - Get a basic leaflet object.
  * `get_results_leaflet` - Get a leaflet objet with fluvgeo objects. 
  * `get_terrain_leaflet` - Get a leaflet object with a DEM. 
  * `arcgis_auth` - Authorize to an AGOL service. 
  * `check_crs_3857` - Check if sf or terra objects are CRS 3857.
  * `sf_fix_crs` - Fix sf objects that might have mis-specified CRS's 3857 and 4326.
  * `sf_get_z` - Get z value from an elevation model for an sf object. 

## Minor changes
* Switched to using `tmap` v4 from CRAN. 

***

# fluvgeo v0.1.54 (2025-04-08)

## Major changes
* Updated reports to use a series of new functions to improve data quality and labeling. 
* Added a series of functions to streamline the editing and drawing of cross sections in the sf format. 

  * `start_left` - Determines if a cross section starts to the left of the flowline. 
  * `sf_line_end_point` - Returns the x,y corrdinates of the start or end of a line. 
  * `sf_point_attributes` - Write the x and y coordinate values into columns.
  * `xs_upstream` - Determine the upstream cross section and write its vlues into new columns.   * `xs_bearing` - Calculate the bearing of a cross section. 

## Minor changes
* None.

***

# fluvgeo v0.1.53 (2025-02-04)

## Major changes

* Converted all functions to tmap version 4 (well, v3.99). 
* Discovered that the [`arcgisbinding::arc.open`](https://github.com/R-ArcGIS/r-bridge/issues/91) function now no longer works reliably (see issue [#91](https://github.com/R-ArcGIS/r-bridge/issues/91)).
* Removed all remaining dependencies on the ESRI `arcgisbinding` R package as many of its primary IO functions are no longer reliably working. Removed remaining functions that relied on `arc.open` or `arc.write`:

  * `arc_raster2SpatRaster` replaced by `gdb_raster2SpatRast`
  * `arc2sf` replaced by `fc2fs`
  * `get_arc_wkt`
  * `sf2arc_table` 
  * `sf2arc` 

* Discovered that the GDAL v3.7+ OpenFileGDB driver can now read rasters. 
* The `terra` package for rasters is currently bundled with > GDAL 3.7
```
> terra::gdal()
[1] "3.9.3"
>terra::gdal(drivers = TRUE) |> filter(name == 'OpenFileGDB')
         name raster vector        can  vsi    long.name
1 OpenFileGDB   TRUE   TRUE read/write TRUE ESRI FileGDB
```
* Added a test function to verify that the GDAL OpenFileGDB driver can replace `arcgisbindings`.

## Minor changes
* Fixed some broken test data. 

***


# fluvgeo v0.1.52 (2024-06-15)

## Major changes
* Added the new Level 2 Report "b" version. This report sports new a cross section figure which is more compact and information dense. Updated the hydraulic dimensions table to only use cross section stations from within the channel portion of the cross section.  
* Updated the Level 1 Report "b" version. This report also sports a new cross section figure which is more compact information dense. 
* Refactored the `fig_xs_profiles` function into two functions, each specialized for either L1 or L2 reports. These figures were made more compact to ensure they fit on a single page. 
* Refactored the `xs_compare_plot_L1` and `xs_compare_plot_L2` functions to be more compact. 
* Added a new function `table_xs_dimensions` that returns a `gtable` object of hydraulic dimensions for a cross section. 

## Minor changes
* Added the helper function `justify_gtable` to improve formatting of gtables. 

***


# fluvgeo v0.1.51 (2024-05-26)

## Major changes
* Added the report `level_1_report_b` to enable a modification of the level 1 workflow and improve cross section figures. 
* Added the new `fig_xs_profiles` figure to more compactly represent individual cross section maps and their plots. 
* Updated the `map_xs` function to map the `channel` and `floodplain` polygons instead of the `banklines` line feature class. 
* Extended the `xs_compare_plot_L1` function to support filtering of cross section station locations to either all, floodplain, or channel.

## Minor changes
* Fixed a bug in the `cross_section_dimensions_L2` function. 

***


# fluvgeo v0.1.50 (2024-04-11)

## Major changes
* None 

## Minor changes
* Added the function `sf2csv` to eliminate the need for `arcgisbinding` functions to read and write data into file geodatabases. 

***

# fluvgeo v0.1.49 (2024-04-02)

## Major changes
* The function `xs_geometry` previously calculated the maximum cross section depth and was changed to calculate the mean depth of each cross section. This change was made to better align with the hydraulic geometry literature. 
* Configured the `slope_sinuosity` function to optionally smooth the `flowline_points` z-elevations. As the quality of LiDAR data collection continually increases, there is less need to smooth longitudinal profile z-elevations. 

## Minor changes
* Added field survey test data. 

***

# fluvgeo v0.1.48 (2023-09-07)

## Major changes
* Removed all dependencies on the `sp` package ahead of its decommissioning in favor of the R package `sf`. This included converting all package data, tests, checks, and documentation. 

## Bug Fixes
* Migrated to the `mapboxapi` R package to display aerial photos with labels on overview maps. 

## Minor changes
* Continued substituting `terra` functions to replace `raster` functions ahead of its decommissioning. 

***

# fluvgeo v0.1.46 (2023-08-21)

## Major changes
* None  

## Bug Fixes
* Removed immediate dependencies on `rgdal` to address issues with the Level 1 Reports failing.
See [Issue 26](https://github.com/FluvialGeomorph/fluvgeo/issues/26)

## Minor changes
* None

***

# fluvgeo v0.1.45 (2023-03-21)

## Major changes
* None  

## Bug Fixes
* Added `terrainr` get_tiles function to address `ceramic` display issues for background elevation imagery in reports.
See [Issue 20](https://github.com/FluvialGeomorph/fluvgeo/issues/20)

## Minor changes
* Added `terra` functions to replace `raster` functions in elevation map hillshade generation.

***

# fluvgeo v0.1.44 (2023-03-01)

## Major changes
* None  

## Bug Fixes
* Added `maptiles` get_tiles function to address `ceramic` display issues for aerial imagery in reports.
See [Issue 20](https://github.com/FluvialGeomorph/fluvgeo/issues/20)

***

# fluvgeo v0.1.43 (2023-02-09)

## Major changes
* Added the ability to turn off aerial or elevation backgrounds to map functions. 

## Bug Fixes
* The R package `ceramic` is passing GDAL output that is interrupting the display of maps in reports. 

***

# fluvgeo v0.1.42 (2023-01-21)

## Major changes
* Added the `sx2arc_table` function to write `sf` and `sp` objects to a file geodatabase table. 

## Bug Fixes
* Discovered that [`arcgisbinding::arc.write`](https://github.com/R-ArcGIS/r-bridge/issues/38) frequently fails writing feature classes to a geodatabase. "Wild caught" file geodatabase feature classes produced by the `FluvialGeomorph-toolbox` when converted to `sp` or `sf` inside `fluvgeo` frequently fail to create a valid feature class (i.e., missing geometry, no coordinate system) when saved to a file geodatabase using `arc.write`.
* This behavior is described in the `arcgisbinding` issues listed below. These outstanding issues identify and generally discuss the problems, but provide no fix or clear workaround guidance.

  - [Issue 108](https://github.com/R-ArcGIS/r-bridge-install/issues/108)
  - [Issue 38](https://github.com/R-ArcGIS/r-bridge/issues/38)
  
* The workarounds identified in these issues were implemented in the `sp2arc` and `sf2arc` functions. No combination of these suggestions were able to produce a reliable workaround. 
* Since no comprehensive solution is currently being provided for these issues in `arc.write`, we have chosen to minimize our exposure. We have decided to only write table data back to the file geodatabase. 
* If the `arcgisbinging` team addresses these issues, we may choose to go back to trusting the writing of file geodatabase feature classes using `arc.write`.  

***

# fluvgeo v0.1.38 (2023-01-21)

## Bug Fixes
* Updated the fc2sf function to enforce feature dataset usage. 
* Updated all test functions to reference test data in feature datasets.  
* Updated test data to use feature dataset for vector feature class storage. This implements the corrdinate reference system workaround. 



# fluvgeo v0.1.37 (2023-01-03)

## Bug Fixes
* Developed workaround to the [`arcgisbinding` failure to comprehensively handle coordinate reference system conversions between ESRI-GDAL-ESRI](https://github.com/R-ArcGIS/r-bridge/issues/38). The workaround is to require the user to read and write geodatabase (GDB) feature classes into a feature dataset. The feature dataset then enforces the coordinate reference system. 
* Determined that the `arcgisbinding` recommendation to handle coordinate reference system conversions between ESRI-GDAL/PROJ6-ESRI using the `arc.write()` `shape_info` method does not work, [Issue 38](https://github.com/R-ArcGIS/r-bridge/issues/38). 

***

# fluvgeo v0.1.36 (2022-11-15)

## Bug Fixes
* Updated the process for identifying horizontal coordinate systems and setting linear unit conversion factors for slope and sinuosity calculations.  
* Fixed bug when calculating sinuosity when linear units not meters. 
* Identified ESRI arcgisbinding bug in properly handling coordinate reference systems on read and write (see `arcgisbinding` issue 26 & 38) (https://github.com/R-ArcGIS/r-bridge/issues/38)[https://github.com/R-ArcGIS/r-bridge/issues/38]. 

***

# fluvgeo v0.1.35 (2021-02-28)

## Major Changes
* Updated all metric calculations to include an additional variable for each metric modified to only contain the values within the logical limits of that metric. This improves interpretation by eliminating technical possible, but confusing results from the display. The unmodified variables are also included for review and troubleshooting. 
* Slope and sinuosity are now calculated based on an upstream AND downstream centered moving window. Previously the calculation had been made with just an upstream moving window [69d9835](https://github.com/FluvialGeomorph/fluvgeo/commit/69d983518a3b5318b66d39b1c94c36db8c3ae7d8). 

## Bug Fixes
* Updated and cleaned test data.  

***

# fluvgeo v0.1.34 (2020-12-14)

## Major Changes
* Updated the Estimate Bankfull report to use the `riffle_floodplain` feature class. 

## Bug Fixes
* Updated Cole Creek test data.  

***

# fluvgeo v0.1.33 (2020-11-21)

## Major Changes
* Added the option to display an aerial photo or elevation background to the `map_reach_metric` function. 

## Bug Fixes
* Updated the `slope_sinuosity` function to ensure that coordinate systems with linear units of meters, feet, or US survey feet are handled properly. 

***

# fluvgeo v0.1.32 (2020-09-27)

## Bug Fixes
* Fixed a bug that prevented the Level 1 and 2 reports from displaying slope. 
* Adjusted the `loess_span` default values. 

***

# fluvgeo v0.1.31 (2020-09-21)

## Major Changes
* Added the Level 3 report (formerly named the `xs_metrics_report`). 
* Added `map_xs` to the Level 1 and Estimate Bankfull reports. 
* Made the banklines parameter in `map_xs` optional to support its use in the Level 1 report and the Estimate Bankfull report before banklines are created. 
* Added the `esri_raster2RasterLayer` function to standardize raster retrieval. 
* Moved the legend of `xs_compare_plot_L1` into the plot area to be consistent with the level 2 plots. 

## Bug Fixes
* Clarified the x-axis label in the `xs_compare_plot_*` to more clearly communicate the orientation of the cross section. 
* Restructured the way XS maps are drawn in reports when called in a loop. Changed the `map_xs` function to accept a `raster::RasterLayer` so that the site DEM is only loaded once rather than being loaded each time the `map_xs` function is called. 

***

# fluvgeo v0.1.30 (2020-09-13)

## Major Changes
* Added a new Level 1 cross sections dimensions tool. This supports the new Level 1 workflow that calculates the dimensions possible at this stage of the analysis. 
* Updated the Level 1 Report with a new cross section metrics graph. 
* Updated the Estimate Bankfull Report cross section graphs to use a square aspect ratio.
* Updated the Level 2 Report cross section graphs to use a wide aspect ratio.
* Added a labeling frequency parameter to the following functions: `xs_metrics_plot_L1`, `xs_metrics_plot_L2`, `compare_xs_long_profile`, `xs_long_profile`, `xs_profile_plot`, `map_reach_metric`, `xs_metric_plot`. 

## Bug Fixes
* Fixed Level 1 graph series order to match Level 2 report series order. 
* Added a parameter check to the `check_cross_section_dimensions`. 
* `check_cross_section_dimensions` now accepts sf input. 
* Fixed some failing tests.

***

# fluvgeo v0.1.29 (2020-09-07)

## Major Changes
* Updated the Level 1 Report with new options. 
* Updated the Estimate Bankfull Report with new options.
* Updated the Level 2 Report with new options. 
* Upgraded the `map_reach_overview` function to use aerial photos and coarse-scale elevation from [Mapbox](https://www.mapbox.com/maps/satellite). This functionality is provided by the `ceramic` R package. Use of Mapbox requires an API key to access a relatively generous free tier of mapping services. 
* Added the Lever 2 compare xs plot graph that allows users to compare multiple surveys with the "base year" survey. Displays the detrended elevation for the "base year" survey.
* Added level 2 test data for the Cole Creek R1 test site. This site contains multiple surveys. 

## Bug Fixes
* Updated the `map_reach_overview` to use the `ceramic` R package to retrieve  [Mapbox](https://www.mapbox.com/maps/satellite) aerial photos and coarse-scale elevation in place of the broken `tmaptools::read_osm`. 
* Removed the floodprone water surface series from the longitudinal profile graph. 

***

# fluvgeo v0.1.28 (2020-08-31)

## Major Changes
* The `map_xs` function now handles inputs in different coordinate systems. It does this by reprojecting all inputs to match the dem. 
* Added the `flowline_metrics` function that plots Level 1 metrics. 

## Bug Fixes
* Made the cross section map optional in the Level 2 Report and the cross section metrics report. This works around a bug that causes reports to fail when the `map_xs` function is called in a report. 
* Fixed the `xs_metrics_report`. 
* Fixed examples.
* Lots of little bug fixes. R CMD check now runs with only test errors. 

***

# fluvgeo v0.1.27 (2020-08-16)

## Major Changes
* Added the `Level 2 Report`. 
* Created a new Level 2 cross section metrics plot function, `xs_metrics_plot_2` for the Level 2 Report that only displays xs metrics complete at Level 2. 
* Updated functions used in Level 1 and 2 reports to accept `sf` objects in addition to `sp` objects. sf` R package for spatial data. 
* Switched x-axis direction for all longitudinal profile graphs. 

## Bug Fixes
* Sort Level 1 report cross sections. 
* Fixed `Estimate Bankfull` report. 

***

# fluvgeo v0.1.26 (2020-07-23)

## Bug Fixes
* Fixed several CMD Check issues.


- Survey Event settings accept empty optional rationale notes; provider acquisition evidence remains retained independently.

- Event masks now use standard terra rasterization, classification, crop and mask
  operations. Removed custom per-cell geometry testing and arbitrary size/space
  cutoffs. Native cell-center semantics are recorded; legacy masks remain readable.
