# Schemas

## Whole-route coverage and declared channel topology

`channel_reference_candidate()` method `supported-channel-reference-v3` selects
one continuous component containing both construction endpoints (one micrometre
numerical boundary tolerance), and requires a complete, nonfragmented native
reference spanning their context-route measures. Internal Flowline guide
excursions do not redefine the channel; `guide_outside_channel`, construction
endpoints and metre diagnostics retain review evidence. The candidate does not
accept bankfull interpretation, postprocessing or a Study frame.

`stream_flowline_parentage()` applies saved-corridor membership independently
of common Flowline stationing. It rejects competing parents, cycles and multiple
outlets without assigning a confluence location or copying old offsets.
`reconcile_channel_reach_sequence()` retains a downstream context reference for
tributaries until native junction reconciliation establishes physical ownership.
`cross_section_regions(channel_only=TRUE)` retains the established channel
preparation/centerline recipe while omitting an unrelated overbank partition.
Its cache key is distinct; the default three-region behavior and keys are unchanged.

`channel_reference_core_support()` counts unique native-grid cells touched by
retained reference/channel geometry, separating valid terrain, valid REM and
complete executed focal neighborhoods. It retains file-backed touched-cell and
coverage evidence. Unlike requested-domain totals, these counts describe the
retained core. They are evidence, not a universal all-cells acceptance rule or
qualification of cartographic postprocessing. Inputs must share the executed grid.

`channel_reference_reach_ownership()` projects saved construction Reach boundary
controls, or the already reconciled pre-junction channel cuts, uniquely onto the
final Stream reference. Construction and canonical control points remain
separate evidence; original construction-to-cut distance retains its meaning,
with an additive control-to-cut distance. Its Reach lines
partition that exact geometry once, beginning at the resolved tributary junction;
new `from_distance_m`/`to_distance_m`/`length_m` values are physical metres, not
copied Flowline measures. Original boundary points and projection distances remain
evidence. Reversed, ambiguous or collapsed intervals fail; no frame is accepted.
Supported `derive_reach_flowlines(ownership=...)` validates the full fixed-endpoint
raw/smoothed pair before clipping each to ownership. Owned crossings can differ;
the delivered path remains the exact canonical smoothed interval, without snapping.

`flowline_support_points()` retains the complete context geometry's finite sample
pool and original context measures. The dependency area buffers saved reference
support by the executed IDW radius plus the focal half-diagonal, conservatively
circumscribed for GEOS arc approximation. Missing samples inside it fail. Missing
outer samples are recorded as exclusions and cannot influence requested REM
cells; they are never filled. Ordinary owned `flowline_points()` remains strict.

`channel_reference_support()` inspects requested reference/source polygons on
the exact DEM grid, including missing cells outside its extent. Its coverage
table has domain, requested/valid/missing cells and a terrain-only status;
terminal sf rows retain requested versus available route context. Source terminal
windows include the recorded additional margin. A horizontally equivalent logical
XY domain may carry the terrain's verified compound CRS without coordinate or
elevation transformation. No terrain is extrapolated or pooled. Optional
`event_processing_support(profile=...)` inspects a proposal without revising the Event.

`reconcile_channel_reach_sequence()` assembles exact incident cuts from the
original fixed contexts. Interior pieces join through existing common vertices;
fragmented overlays use the canonical interior between incident transition
anchors. That complete interval must match both seam results within one
micrometre before joining at a canonical vertex. Canonical interior joins are
recorded; physical divergences and ambiguous seams still fail.
`reconcile_channel_junction()`
uses independent parent/tributary channel intersection and all three branch
controls, preserving an exact shared skeleton node and removing the duplicated
tributary parent tail. `connect_channel_reference_network()` requires every saved
Stream and one outlet, rejects cycles/unknown parents and overlapping junction
neighborhoods, and derives new physical-metre offsets/lengths from reconciled
geometry. Original geometry and quantitative evidence remain separate. Status is
`REVIEW_CANDIDATE` with `UNQUALIFIED` support; no legacy measure fields, governed
frame identifiers or accepted calibration are produced.

Junction method `shared-channel-junction-v2` uses the tributary's unique most-
upstream shared-channel exit as its branch control. Earlier overlap parts belong
to disposable downstream context and are counted separately; they need not form
one continuous reference within the parent footprint. The parent still needs one
continuous shared interval. Source geometries are retained and all three native
incident paths must remain contained with exact nodes and nonduplicated ownership.
This implements parent-tail removal without reconciling Hydro sources.

## Channel reference transition candidates

`reconcile_channel_references()` reads two directed simple projected XY reference
lines, their independently selected channel footprints and one saved Reach
ownership boundary point. It creates transient `original`, `reconciled`,
`overlap`, `transition`, `boundary`, `source_boundary` sf evidence plus diagnostics.
`reconciled` has downstream/upstream roles, physical `length_m`,
`from_distance_m` and `to_distance_m`; intervals partition the path once.
Diagnostics identify `shared-channel-skeleton-v2`, `REVIEW_CANDIDATE`,
`UNQUALIFIED` computational support, boundary spacing, original gap/length,
replacement/transition/reconciled lengths, projection distance and overlap area.
`transition_source` distinguishes retained continuous linework from a shared
Voronoi reconstruction; `containment_tolerance_m` records numerical boundary tolerance.
Equally nearest contained attachments are tested as complete paths. Competing
equal-cost geometries fail by default; explicit `review_equal_cost=TRUE` retains
all alternatives, their geometry IDs and a review flag, displaying one candidate
in reproducible geometry-hash order. That order declares no scientific preference.
These are local candidates, not legacy Flowline replacements, calibrated measures
or governed FGDB seam/frame identities. No original fields or geometry are changed.
Floodplain/XS spacing are not inputs. The owning target is
`FGDB/dev/schemas/cross-section-reference-binding.md`.
The optional `owned_flowlines` profile identifies
`supported-shared-channel-skeleton-v2`: two exact adjacent construction intervals
share the supplied boundary. Unique endpoint projections and continuous overlap
entry/exit remove processing context before reconciliation. Complete original
references remain in `original`; `discarded_context_length_m` is included in
replaced-tail accounting. Fully shared context is allowed. Exact connected GEOS
pieces are merged without bridging real gaps. Existing callers keep their profile.

`channel_reference_candidate()` reads a fixed-context REM, context/owned
construction Flowlines and channel level. The unique threshold component containing
both owned endpoints is selected with a one-micrometre numerical tolerance;
other components retain `PROCESSING_FRINGE` dispositions. Raw/prepared channel,
raw/smoothed reference, context/core geometry and review diagnostics remain
separate, including guide excursions. Missing complete reference span, endpoint
membership or a partial skeleton fallback fails. The
existing reference recipe is reused; no stable frame, legacy centerline export
or changed cross-section stationing is claimed.
RAS local reference content keys likewise exclude floodplain geometry and XS
spacing while retaining channel/Flowline preparation inputs, exact reference
WKB/CRS and family. Complete layout provenance still includes floodplain inputs.

## RAS-style local reference profile

`cross_section_layout(..., station_reference="channel_centerline")` is explicit
method `polygon-centerline-v12`. Existing calls default to Flowline-based v11;
neither `cross_section()` enrichment nor existing client units change. V12
selects the single smoothed channel centerline from matched prepared artifacts,
rejects missing/multiple/partial-skeleton references and samples physical metre
spacing beginning at half-spacing. Construction Flowline and accepted v10
pruning/v11 routing remain separate from the station reference.

The result adds `station_reference` (sf LINESTRING) and `reference_positions`
(sf POINTs keyed by candidate_id). Sections add `cross_section_type=RAS_STYLE`,
`reference_family=BANKFULL_CENTERLINE`, exact content-qualified local reference
identity, Reach-local scope, metre distance units and original anchor coordinates.
`cross_section_layout_review()` flags `REVIEW_REQUIRED` when an edit detaches its
channel segment from its anchor rather than silently changing stationing.
`check_cross_section_reference()` validates these fields, pairings, identities,
units, chainages, point geometry and actual anchor status. `check_cross_section_layout()`
retains all established geometry/field checks. Empty or unsupported references
must not silently fall back to Flowline.

These are local physical distances, not calibrated `km_to_mouth` or FGDB frame
identities. The [FGDB binding](../../../FGDB/dev/schemas/cross-section-reference-binding.md)
owns the normalized target and local subset. FG Studio persists this profile as
schema 10 without changing older schema-9 draft bytes. The historical method
profiles below retain their own station references and meanings.

Open-source replacements for legacy ArcPy-derived vector products follow
[FGDB's legacy-derived-feature compatibility profile](../../../FGDB/dev/schemas/legacy-derived-feature-compatibility.md)
and the package's
[replacement workflow](../workflows/legacy-derived-feature-compatibility.md).
The legacy output contract remains mandatory for replacement producers even
when future normalized enterprise storage differs.

Static horizontal raster processing uses the additive
[qualified warp contract](horizontal-terrain-warp.md). It retains source vertical
evidence and blocks unqualified datum/epoch and elevation-unit operations.

Hierarchical Event mask products use the additive [mask family contract](event-masks.md).
It preserves original data and records verified One/NoData products separately from DEMs.

Read-only Stream/Event grid and receipt-backed source screening uses the
[preflight report contract](stream-dem-preflight.md); it authorizes no processing.

Local reviewed acquisition groups and required Event spacing use the additive
[acquisition group contract](survey-acquisition-groups.md), separate from
Reach-owned Survey Events and context revisions.

Study Area context schema 7 adds a structured vertical target; see
[study-vertical-reference.md](study-vertical-reference.md). Earlier schemas remain
readable. The target is metadata only and does not certify source conformity or
execute a coordinate operation.

Last updated: 2026-09-21

## Purpose
This document records important structural contracts used by the repository, including data objects, files, tables, configuration structures, and other interfaces whose shape must remain explicit.

## How to use
- Add schemas for any durable data structures that other code depends on.
- Record required fields, types, constraints, and invariants where relevant.
- Update this file when new structured artifacts are introduced or existing ones change.

Source DEM transfer receipts and study-local original files use the additive
[download contract](stream-dem-downloads.md); hierarchy and Event schemas remain unchanged.

Receipt-bound read-only metadata inspection is defined in
[source DEM inspection](stream-dem-inspection.md), including the additive grid
fields in vertical-reference observations. It does not create accepted terrain.

## Paired inundation footprints

`water_surface_extents()` accepts a single-layer REM, a same-CRS flowline, and
finite channel and floodplain elevations in the REM's vertical units, with the
channel strictly lower. It returns unsimplified flowline-connected `channel`
and `floodplain` polygons and hole-filled `channel_outer` and
`floodplain_outer` polygons. The outer variants fill interior rings without
connecting disconnected components. These are transient bathtub inundation
footprints, not established bank lines, modeled flow paths, or a replacement
for a legacy cross-section feature class. The existing `water_surface_poly()`
API and its simplification remain unchanged for existing consumers.

## Cross-section watershed contract

Validated Study Area CRS choices use the existing analysis_reference table;
see [analysis CRS contract](study-analysis-crs.md). GeoPackage character fields
are marked UTF-8 on read to preserve non-ASCII WKT across Windows C-locale revisions.

For the separate, review-only drainage discovery result (query/snap points,
COMID, four candidate layers, per-layer status, sources and explicit network
limits), see [drainage exploration](../features/drainage-exploration.md).
It does not alter the persisted Study Area schema or imply exact pour-point area.

`cross_section()` always returns a numeric `Watershed_Area_SqMile` field.
Its `watershed` argument defines how that field is populated:

- `"required"` is the default. The remote watershed lookup must return one
  finite, positive drainage-basin area or processing stops.
- `"optional"` attempts the lookup. A service or response failure emits a
  warning and returns `NA_real_` for the affected cross section.
- `"skip"` performs no watershed request and returns `NA_real_`.

The geometry, reach position, sequence, and stationing fields remain available
in every mode. Consumers must not substitute a fabricated drainage area when
the field is missing. Operations that scientifically require drainage area
must retain strict validation; consumers that require only DEM-derived geometry
may continue without it.

## Logical-link and preparation contracts

`build_logical_stream_links()` returns:

- `links`: XY LINESTRING sf with integer `link_row` plus requested boundary
  attributes, in the input projected CRS.
- `membership`: integer `link_row`/`input_row` pairs. Every input row appears
  exactly once; `link_row` refers to the returned links, not a persistent ID.

Output links are ordered by first contributing input row; membership is ordered
by link and input row. Singleton coordinate order is preserved; merged order is
arbitrary until direction assessment. Geometry coverage and total length are
preserved; no snapping or geometric simplification is performed.

The optional consolidation mode of `prepare_stream_network_from_features()`
consumes this mapping and returns the existing seven tables. Source relationships
are now many-to-one with resulting segments. Whole-link source FKs and scalar
source keys are null when multiple sources contribute. The authoritative
cross-repository contract is `FGDB/dev/schemas/stream-network-geodatabase-schema.md`,
including `CONSOLIDATE_SEGMENTS`, ordered DEM operations, and review semantics.

## Candidate node and connectivity contracts

`connect_stream_network()` returns the candidate `stream_network` with populated
node FKs, `stream_network_node` (POINT sf), and `stream_network_connection`
(tibble). Preparation appends these last two tables only with `connect = TRUE`;
the default seven-table return is unchanged. Deferred and VALIDATE_ONLY calls
return typed empty tables. The FGDB schema above defines fields and codes.

Node UUIDs represent exact endpoint locations within one Observation; known
consistent IDs are reused. Endpoint coincidence is exact, not tolerance-based
clustering. Connection pairs preserve every diversion, and outlets use a null
downstream-segment FK. Do not join this repeated-ID relationship table as a
unique-feature table. Node assignment is recorded in `ASSIGN_NETWORK_NODES`
operations; storage geometry and source lineage are unchanged. Topological
boundary labels and confirmed direction do not substitute for acceptance review.

## Explicit roles and acceptance checks

`classify_stream_network_segments(prepared, classifications, actor)` consumes
unique candidate segment UUIDs with `segment_role` and `decision_notes` columns.
It updates only role/modification fields and appends ordered
CLASSIFY_SEGMENT_ROLE operations. The operation table now has nullable
`segment_role`; nonclassification operations leave it null. Repeated unchanged
decisions do not append operations. Inspection decisions and historical
validation tables are preserved.

`validate_stream_network()` returns only new validation run/issue tibbles. It
accepts the existing Configuration, memberships, Observation, candidates,
sources and operations, plus current nodes/connections, optional Reach mappings,
review features, and validator actor. Its WORKING/ACCEPTANCE result is PASS or
REVIEW_REQUIRED, not an acceptance state change. The detailed retained-network
scope and human-review requirements are in the shared FGDB schema referenced
above. Actual acceptance and enterprise loading remain separate operations.

## Local acceptance and persistence

`accept_stream_network()` takes a complete named relation list, supplied reviewer,
optional qualification notes/Reach mappings, and acceptance time. It returns an
accepted copy only after current acceptance validation passes, preserving earlier
runs/issues and inspection decisions. A structured failure exposes findings and
a bundle with appended failed history. It never implicitly writes to disk.

`write_stream_network_geodatabase()` / `read_stream_network_geodatabase()` implement
the new-file GeoPackage binding `FLUVGEO_NETWORK_GPKG_1`. All relation tables and a
field-type manifest are stored together; timestamps use exact UTC text and are
restored as POSIXct. New writes undergo round-trip verification and non-replacing
publication. Read validation is attached separately from saved history. Scientific
readiness is not required to save drafts; accepted state must revalidate. See the
shared FGDB schema for manifest, field types, acceptance provenance, and filesystem
limitations. File-geodatabase and UPDATE bindings are reserved, not implemented.

## Other contracts

### Current Study Area Purpose

The [schema-6 context extension](study-context.md#current-study-area-purpose-development-9020)
separates editable current Purpose from retained analyst/provenance notes.
Existing schema 1-5 clients remain unchanged unless they opt into the new field.

### Executed terrain clipping

The [function-specific clipping receipt](terrain-clipping-run.md) records an
actual crop/mask run and its output fingerprints in a new delivery folder. It
does not add or reinterpret retrospective Study Area preparation accounts.

### Terrain preparation accounts

The [schema-5 account binding](terrain-processing-accounts.md) retains ordered,
attributed operations, input/output descriptions, literal parameters and known
software/execution details. Unknowns remain explicit. This is archive recovery,
not verified execution, an executable recipe or normalized product lineage.

### Terrain source-use evidence

The [source-use binding](terrain-source-use.md) records attributed candidates,
use accounts and rejections against inventoried GeoTIFF fingerprints. It uses
Study Area context schema 3 without changing terrain manifests, event identities
or scientific assessment. Source assets/recipes and enterprise lineage remain
separate; references are not automatically fetched or matched.

### Legacy staging inventory and report

The [legacy staging inspection contract](legacy-staging-inspection.md) defines
the read-only directory/vector-layer inventory and its optional integration with
the shared report summary. The focused Staging Report separates reconstruction
from terrain assessment; no catalog-value validation or conversion is implied.

### Planned folder delivery boundary

Under [ADR-0002](../decisions/ADR-0002-folder-deliverables-and-geotiff-terrain.md),
Reach–Survey–Event deliveries combine vector/table GeoPackages and external
GeoTIFF terrain in a folder with explicit metadata links. Follow
[FGDB's requirements](../../../FGDB/dev/schemas/local-project-folder-requirements.md)
for identity, relative paths, integrity, embedded/sidecar CRS consistency,
vertical references, grid/NoData and provenance. The full event binding remains
unimplemented. A bounded [terrain intake manifest](terrain-intake-manifest.md)
now snapshots selected files and supplies fresh integrity/metadata findings to
the report. Opt-in intake schema 2 records explicit artifact/event associations
and report-grid selection; see the intake contract for validation and failure
semantics. It does not govern hierarchy, complete deliveries or shared external assets.
Existing network and report schema tags are unchanged.

### Terrain Development report input contract

Reach corridor increment (9029): context table/schema versions are unchanged.
`read_study_stream_segments` resolves the exact filename and SHA256 in existing
Stream evidence notes and checks retained segment identities/buffer settings.
It is a bounded compatibility reader, not a generalized provenance schema.
`preview_study_reach_corridor` and `add_study_reach_corridor` inherit distance,
units, GEOS parameters and the retained processing CRS. One source segment
becomes one Reach in 9029; 9030 permits several selected segments in that same
new Reach. Areas clip to the Stream; adjacent buffer overlaps remain.
The writer retains `reach-selection-<uuid>.gpkg` with `retained_line` and
`reach_area` layers, and a note mapping Reach UUID, Stream UUID and source COMID
to that file/checksum and parent evidence checksum. No extra Reach table fields
or terrain bindings are introduced. Duplicate assignment within a Stream fails.
9030 stores multiple source IDs as a comma-separated list inside the existing
note mapping's source brackets; single-ID mappings remain compatible. Every
retained segment stays a separate evidence row linked to the same Reach UUID.
Saved-Reach merging retains an explicitly selected UUID and removes other selected
UUIDs only from the new inventory. Survey Event UUIDs/attributes are unchanged;
their retired Reach parents redirect to the retained UUID. Prior files remain.
An appended `Reach merge` mapping supersedes the retained identity's previous
mapping. Source evidence/current-area agreement is required. Network and terrain
manifest references block merging pending separate reconciliation.
See [the client workflow](../../../fgstudio/dev/features/reach-selection.md).

`TERRAIN_DEVELOPMENT_REPORT_2` is a read-only presentation contract, not an FGDB
entity schema or an extension to the network GeoPackage binding. Its optional
inputs use canonical UUID identities:

- `study_area`: one data-frame row, `study_area_id`, `study_area_name`, optionally
  polygon sf. A named identity need not have a supplied AOI to be described;
- `streams`: selected rows with `stream_id`, `study_area_id`, `stream_name`;
- `reaches`: rows with `reach_id`, `stream_id`, `reach_name`;
- `survey_events`: `survey_event_id`, `reach_id`, required `survey_year`, nullable
  `survey_month`/`survey_day`. Optional `source_dataset`/`availability_notes` are
  caller-supplied inventory descriptions, not verified file checks by the API;
- existing network relations or a fluvgeo GeoPackage, and an optional projected
  single-band SpatRaster; optional terrain/analyst narrative notes.
- `survey_dems`: optional list of single-band projected SpatRasters uniquely
  named by supplied Survey Event UUIDs. A supplied association is not inferred
  from a year/name and does not establish valid-cell coverage or comparability.
- `reconstruction`: optional nonspatial, character-column table with unique local
  `case_id`, required `source_ref`, `evidence`, `status`, nullable
  `proposed_structure`, `analyst`, `decision_notes`. Status is `PROPOSED`,
  `CONFIRMED`, `REJECTED`, or `UNKNOWN`. Proposed/confirmed cases need a proposed
  structure; confirmed/rejected cases require analyst and decision notes. Cases
  require no governed UUIDs and never populate or alter hierarchy automatically.

Each context identity is unique, parentage is checked by IDs rather than spatial
containment or name parsing, and partial dates are not padded with invented
components. Optional Stream/Reach sf geometry must be polygon AOIs. Geometry may
arrive in its defined local CRS; the report transforms only its display. This
does not alter FGDB's governed geometry CRS. Missing inputs remain explicit.
The summary's fresh validation is separate from persisted history; rendering
does not change either. See `dev/features/terrain-development-report.md`.

Version 2 adds `hierarchy` (entity type/ID, parent ID, label/depth and typed node
keys), `event_evidence` (one row per event, Reach identity/label, date precision,
source label, `INVENTORY_ONLY` or `GRID_SUPPLIED`, native grid/CRS metadata),
`survey_dem_extents` (display-only sf rectangles), `reconstruction`, and
`assessment` (code, entity ID/label, stage, status, requires_input, next_action).
Assessment currently covers missing Study Area AOI, unassessed event terrain and
archive interpretations; existing network validation/gaps remain separate. It is
not comprehensive FGDB compliance. Parentage conflicts still fail strict context
validation; use independent reconstruction cases to discuss unresolved artifacts.
Typed keys prevent cross-entity UUID collisions from conflating diagram nodes.
Survey Events are not collapsed by matching labels or years. Configuration and
Observation form a separate Study-Area-owned branch.

The optional, additive `review_actions` and `review_action_members` fields provide
a presentation queue from `assessment`, not a new validator or workflow engine:

- `review_actions`: integer local `action_id`, character `code`, `stage`, `status`,
  logical `requires_input`, integer `finding_count`, `entity_count`, and character
  `next_action`. Group only exact matches of code/stage/status/input flag/action.
  Entity counts use distinct IDs, not labels; an unknown ID is one unknown
  reference, not an invented entity. IDs are local to the snapshot, not durable
  tasks or scientific identities.
- `review_action_members`: integer `action_id` and 1-based `assessment_row`.
  Each pending source row occurs exactly once. The original assessment, including
  verified checks and supplied decisions, is unchanged.
- Pending means human input is requested or status is not VERIFIED, CONFIRMED or
  REJECTED. BLOCKED groups appear first even when `requires_input` is false, then
  human-input groups, then remaining assessment work; ties retain source order.
  This ordering is presentation triage, not a scientific dependency schedule.

Grouping never establishes common cause or permission to apply a bulk decision.
Existing network validation and context gaps remain separate and visible in the
report. An empty queue is not readiness or comprehensive compliance. The HTML
keeps maps and a grouped overview visible, with full tables in expandable sections;
older summaries without the new fields retain access to their detailed evidence.

The renderer accepts retained version-1 summaries; new summaries return version
2. Existing arguments remain compatible, with new arguments appended. Clients
that explicitly inspect the schema tag must recognize the new version. These
additions do not change `FLUVGEO_NETWORK_GPKG_1` or define a project-context
GeoPackage binding. The accepted local-storage direction is
[FGDB ADR-0024](../../../FGDB/dev/decisions/adr-0024-geopackage-local-standard-and-archive-reconstruction.md).

These are supplemental project-wide schemas. Other function-level contracts remain in generated package
documentation and their tests.

When schema-2 intake links are supplied, report schema 2 additionally returns
`event_artifacts` with association evidence, context resolution and grid-load
status. `folder_manifest` may supply selected event grids, but rejects conflicting
`survey_dems` entries. The report retains unresolved links and does not infer any
parent hierarchy or registry reconciliation. See [the intake binding](terrain-intake-manifest.md).

Add an explicit schema here when a data object, spatial layer, file, table, or
cross-repository interface has a durable shape that is not adequately governed
by one function's documentation. Do not use illustrative placeholder fields as
if they were implemented contracts.
## Stream/Reach display names and custom pieces (2026-09-17)

`rename_study_feature` changes one display-name value in a new context revision,
retaining identity, geometry, relationships and all linked artifacts. Names are
unique ignoring case within the Study Area (Streams) or Stream (Reaches).
Historical source-evidence names are not rewritten to match current labels.

Reference candidate order is downstream-to-upstream when requested without a
navigation origin, based on sfnetworks/igraph topology, never COMID magnitude.
The retained Stream reader uses original linework before clipping to establish
that order. This is not stationing or mainstem selection.

The [approved custom-segment design](../../../fgstudio/dev/decisions/adr-0005-custom-segment-editing.md)
requires separate piece identities and source lineage to support splitting before
or after assembly. The [9032 piece evidence contract](reach-pieces.md) implements
saved-Reach splitting first. Whole-COMID contexts remain compatible; explicit
piece-enabled editing requires 9032 or newer. No production clients are upgraded.
## Cross-section layout MVP interface

`cross_section_layout()` consumes one downstream-to-upstream simple XY
LINESTRING and nested hole-filled channel/floodplain polygons in the same known
projected CRS. Metre spacing/tangent parameters are converted to that CRS unit.
It returns sections, centerlines, direction samples, failures and parameters plus three multipart region polygons, component polygons, Voronoi skeletons, raw centerlines and component diagnostics.
This interface does not replace an existing `cross_section()` data structure.

Sections have at least two XY vertices in downstream left-to-right order, mutable integer
`Seq`, `ReachName`, a session `candidate_id`, local `distance_m`, channel rotation,
downstream tangent components, side inferred/supported flags and an edited flag.
Endpoint banks are permitted: channel-only cross sections have two vertices and
one straight overbank yields three. Absent/unconstructed legs contribute no
duplicate coordinates. Explicit side status distinguishes no_floodplain from
failed construction; boundary gaps still expose incomplete coverage. Complete
legs require positive geometry, no_floodplain forbids positive legs and the current method
rejects adjacent duplicate vertices. Review's section_parts field describes
constructed parts (channel_only, channel_left_overbank, channel_right_overbank,
channel_both_overbanks), independently of acceptance or coverage.
Per-side diagnostics retain leg status, signed rotation in degrees, shortened-tangent,
raw-centerline and polygon-visibility-adjusted flags. Channel direction absence
is distinct from raw-source/short-window information. `no_floodplain` denotes a
bank on the outer boundary without adjacent mapped overbank; this has no leg but
is not missing direction evidence. A failed bank-to-centerline visibility test
selects the nearest tested visible segment projection, preserving source paths.
The current method starts with perpendicular channel-centerline-normal segments through
each saved Flowline station. Contact/bank-order windows, including sections with
mapped overbanks, receive joint bounded angular search before overbank construction
with hard bank-rank and all-pair separation constraints, a 2.5-degree grid and
30-degree default search bound. Smaller tested maximum departures are tried
first; there is no width/length objective. Windows include up to two eligible
neighbors per side, at most 64 sections and 50,000 search nodes. Actual bank arcs
and GEOS contacts audit the selected geometry independently of search pruning.
Failure/budget exhaustion leaves original flagged geometry. Selected banks
remain fixed during floodplain routing. channel_deconfliction_status records
the outcome; actual rotation, channel_rotated, channel_skewed and
channel_limit_exceeded refresh on review. A provisional 15-degree review bound
is separate from the search bound; neither is hydraulic acceptance. Per-row
channel_angle_limit_deg/channel_rotation_review_deg and candidate-table
layout_channel_angle_limit_deg/layout_channel_rotation_review_deg retain policy.
Full-coverage alternatives stay within the same component. Additional floodplain
vertices are enabled by default (`allow_overbank_bends = TRUE`). Additional
vertices may occur throughout that polygon without a one-bend or centerline-only
restriction. GEOS constrained triangulation, graph routing and visibility
shortcuts route around other sections. Integer left_bank_vertex/right_bank_vertex
indices identify adjacent channel banks; per-side bend counts and routed flags
describe added geometry. Directed shared boundary chains and whole-channel bank
arcs check station rank, including across floodplain components. Outer targets
are assigned to increasing Seq, refined within ordered neighbor intervals when
needed, then frozen. Straight contained connections or optional constrained
polygon routes avoid accepted legs and other channel XS segments. A routed endpoint
cannot slide along its boundary. Residual contacts and unavailable complete
routes remain explicit; no_ordered_route leaves a flagged bank-only leg. The initial
overbank bound is 30 degrees, adjustable through 60; it is an explicit parameter,
not hydraulic acceptance. Neither leg is shortened to hide a collision.
`cross_section_layout_review()` refreshes exact legacy-named double endpoint
fields (`x_start`, `y_start`, `x_end`, `y_end`) in coordinate units, all-pair
conflict/contact labels, separate channel/left/right conflict flags, self-crossing and orientation flags, and separate
left/right boundary gaps and outside-floodplain length in metres. It retains
geometry unchanged. A zero endpoint gap is not sufficient coverage evidence.
With optional boundary_chains supplied, review also refreshes actual bank/outer
order status/conflicts and departure from perpendicular. boundary_chains
LINESTRINGs and boundary_anchors POINTs retain local chain identity/role,
orientation, candidate/Seq/side links, proposed/assigned chainage and explicit
feature-CRS measure units. Generated targets remain separate from manual edits.
Missing channel crossings remain failures; missing side support retains a
flagged candidate with an unavailable endpoint at its bank. Side paths and
sample observed/inferred flags are direction proxies, not hydraulic results. `cross_section_regions()` owns independent channel/left/right polygon partition and centerline extraction. Centerlines are Voronoi routes with separate Douglas-Peucker/Chaikin proposals; containment failures retain the raw route and an explicit flag. Gaps remain disconnected. A matching geometry/settings fingerprint permits reuse independently of cross-section spacing.

`check_cross_section_layout()` enforces finite XY geometry, exact endpoint
fields, integer contiguous `Seq`, upstream local distances and unique candidate
keys. Its `candidate_table` profile additionally validates explicit typed
layout/REM metadata for the standard `cross_section` table. Polygon-centerline
methods use distinct tangent-distance, boundary-spacing and Chaikin-pass fields.
The current profile also validates declared overbank rotation bounds, leg status,
rotation angles, bend permission and explicit bank indices. It requires
explicit typed boundary-order diagnostics and supports
multiple bends without a vertex cap; optional polygon routing requires sf >=
1.1-2 and GEOS >= 3.10. Historical four-node
profiles remain readable without silently accepting added vertices. The retired loess support field is typed missing, never
repurposed. FG Studio assigns
opaque local keys and owns immutable GeoPackage draft persistence; this backend
does not create governed identities or accepted calibrated stationing. The
standard name and metadata contract live in
`../../../FGDB/dev/schemas/cross-section-feature-contract.md`. Existing
`cross_section()`, `check_cross_section()` and downstream consumers are unchanged.

The owner accepts polygon-centerline-v11 as a sufficiently performant "80%
solution" and good for now (2026-11-19). This closes the active geometry
increment; residual shape optimization is parked. Acceptance does not make
flagged failures valid, confer hydraulic acceptance or change Flowline stationing.

Current layout method polygon-centerline-v11 retains the accepted method-v10
preparation of the mainstem channel before
LOB/ROB partitioning. The polygon's raw channel medial route supplies geometry
and local width; the saved Flowline selects the longitudinal route. Eligible
off-route lobes are pruned along the disc envelope while preserving the reference
route, source component count and other banks. A native 1 m depth screen precedes
single-attachment testing; defaults use 0.5 m padding and attachment depth at
least half the attachment endpoint chord width. Padding/depth are independent
of boundary sampling. Tangent extent is diagnostic, so hooked arms can qualify.
One final overlay replaces repeated full-channel mouth splits; no recursive
pruning is performed. The owner accepts this method-v10 pruning recipe and its
defaults as the cross-section channel-preparation baseline. This does not confer
hydraulic acceptance or redefine station/field meanings.
source_channel, channel_footprint, channel_reference and channel_branches retain
raw/prepared/reference/lobe evidence. Branch dimensions declare native
measure_units. Existing depth remains distance from the attachment endpoint
chord; additive attachment_depth uses the full attachment curve. cleanup_status
records removal or retention by shape/reference/topology checks. Region artifacts
declare prepare_channel explicitly; matching constructor reuse honors and records
that choice. The normal FG Studio path enables cleanup.
Region diagnostics add route_fragment_fallback and route_span_fraction. Failed
global-anchor extraction retries within the connected skeleton component with
the greatest Flowline-measure span, with clearance/coordinate tie breaks.
Existing successful routes remain unchanged and disconnected fragments are not
joined. The fraction is measured for fallback routes only; original successful
and unavailable routes have a missing fraction.
Removed channel area remains in the total floodplain partition.

Hidden centerlines can be associated through contained geodesic paths, with
explicit left/right_geodesic_direction flags and geodesic_centerline support
status. Shared component meshes support local group repair. Four priorities,
64-section windows and 16 exact-route fallbacks bound each group; complete-route
count precedes an interior-crowding score. Weighted mesh routes prefer room away
from boundaries with contained simplification/smoothing. Banks and ordered outer
targets remain fixed. left/right_group_routed records generated group selection.
Candidate-table validation requires these logical flags without changing any
legacy field names, types or coordinate units. Local draft schema 9 persists
these additions; prior methods remain separate compatibility profiles.

Method v11 additionally plans outer targets and routes jointly in difficult
families of at most 32 sections. Five target allocations and three route orders
are bounded alternatives; shared component meshes are reused. Completion,
adaptive endpoint spacing and turn quality govern selection, in that order.
Every replacement completes the family without losing an existing complete leg,
moving channel banks or changing saved Flowline station measures. Unsuccessful
searches retain the incumbent. Generated outer measures and existing group flags
record the selected family. No field names, units, schema-9 representation,
accepted pruning recipe or existing consumer defaults change.
Valid incumbent paths can guide contained deformation before mesh reconstruction.
Static mesh geometry/clearance/point attachments are cached independently of
obstacle checks, which are refreshed for each route proposal.
