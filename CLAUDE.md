# CLAUDE.md — arpillar

The pure engine (no Shiny) behind **arframe**, the clinical report builder.
Inherits the global `~/.claude/CLAUDE.md` and the R package rules in
`~/.claude/rules/`. Records only arpillar-specific, user-decided constraints.
The UI-side decisions live in `arframe/CLAUDE.md`.

## Binding decisions (2026-07-02) — do NOT re-litigate

1. **Generators + presets model** (the Outputs abstraction; full rationale in
   `arframe/CLAUDE.md`). `generators()` = the 6 engine macros keyed by `type`
   (`summary`/`crosstab`/`occurrence`/`km`/`line`/`box`); `presets()` = the named
   starter configs over them; `option_schema(type)` is per generator. `build_ard()`
   / `render_*` dispatch on `object@type`. Adding a generator = a new render leg +
   registry entry; it auto-surfaces in the UI.
2. **The occurrence / AE (SOC▸PT) generator is two-dataset.** `object@dataset` is
   the event frame (e.g. ADAE, many rows per subject); `object@options$population`
   names a SECOND, subject-level dataset (e.g. ADSL) pulled INDEPENDENTLY as the
   incidence denominator; `object@options$subject_id` (default `"USUBJID"`).
   **Event-level `object@filters` MUST NOT shrink the denominator** (an SAE-subset
   filter changes the numerator, not the %-base). Subject-level incidence via
   `cards::ard_stack_hierarchical(id=, denominator=, ...)`. v1 supports 1–2
   hierarchy levels; >2 aborts with a clear message.
3. **`output_status()` / `validate_output()` is the single is-configured oracle** —
   STATIC (role-completeness + dataset-bound), NOT column-existence (that is a
   render-time `.require_present` check). Its property: `"ready"` ⟺ the render leg
   does not throw `arpillar_error_input` for role/dataset reasons.
   `validate_output()` must NOT call `.check_object` (which aborts on an empty
   dataset — the very `needs_data` state it must report); use the type-only
   `.check_is_object`.
4. **TLF numbering lives in `options`** — `options$number` + `options$number_label`;
   presets seed canonical values. The engine stores/round-trips them; it does not
   invent numbers from type.

## Golden gates (inviolable)

- RTF **byte-goldens** are deterministic — no timestamp (tabular's footnoted RTF
  embeds none; a footnote is always forced). Current byte-goldens: demographics,
  occurrence. Never let a refactor change a golden's bytes.
- Figure vdiffr SVG goldens (mean-CI line, grouped box, KM).
- Every `emit_code()` script reproduces byte-identical output in a FRESH process
  (incl. the occurrence two-dataset registration).

## Conventions

- Exports are bare snake_case verbs/nouns (no prefix), never shadow base R.
  Internals dot-prefixed + `@noRd`. Classed cli errors only:
  `arpillar_error_input` / `arpillar_error_serialize`; ASCII in message strings;
  `call = rlang::caller_env()`. S7 classes in `aaa_class.R` (immutable props;
  edit via `S7::set_props`). roxygen house standard on every export (2 runnable
  `@examples`, no `\dontrun`). ≥95% line coverage per file.
- Serialize the document model to JSON with `schema_version`; never `saveRDS` the
  live S7 tree. The named-vector codec preserves names across `format`/`options`/
  `filters`/`theme`.
- No `Co-Authored-By: Claude` / AI attribution. Never push without explicit
  per-session approval.

## Dev loop (0/0/0 before commit)

```
Rscript -e 'devtools::document()'
Rscript -e 'devtools::test()'
Rscript -e 'devtools::check(args = "--no-manual")'   # 1 known spurious time NOTE is OK
air format R/ tests/
```
