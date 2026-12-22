# Local context adoption

Status: owner-authorized project-wide adoption, 2026-12-22. Accepted requirements and actual implementation/verification remain distinct.

`fluvgeo` uses the native reproducibleai Standard 0.1 scaffold, reviewed against reproducibleai 2026.12.11.9000 source `abeb5fd`. The supported planner/applier reconciled instructions and missing workflows while retaining project customizations. Unknown historical baselines were explicitly retained rather than invented.

The native `dev/agentic-context.yml` owns generation/provenance metadata. Repository-owned-content notices are expected for deliberate customization; do not edit hashes to silence them. Current alignment does not establish scientific or runtime conformance.

[Local purpose/roles](../architecture/fg-project-role.md) route cross-repository work to the shared agreements and actual owners. Prefer standard ecosystem facilities and reconcile affected requirements/references during normal work; installing an R package alone does not update these instructions.

The specification book belongs in the standard pkgdown `docs/spec/` subtree, with a package-site return link. Build instructions remain in `spec-book/README.md`. Local generation does not authorize publishing working-tree snapshots.

Preserved local boundaries include the repository's existing scientific/data contracts, production and release procedures, and explicit unfinished work. This adoption creates no analyst runtime dependency on reproducibleai, changes no Linux Shiny deployment recipe, and authorizes no customer synchronization, release, commit or push.
