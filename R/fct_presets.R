# The declarative preset registry.
#
# A preset is a named STARTING config built on top of one generator: a
# generator id plus a prefilled `roles` map (slot -> CDISC-canonical variable
# names), typed `options` (always including a TLF `number` + `number_label`),
# `filters`, a `title`, and `footnotes`. Presets are what the Outputs catalog
# actually lists for a user to pick -- "Demographics (Table 14.1.1)", "AE by
# SOC/PT (Table 14.3.2)" -- each one just a starting point for a generator; a
# preset only fills slots its generator actually exposes (checked in
# `test-presets.R`). No render leg reads a preset directly; committing one
# copies its `roles`/`options`/`filters`/`title`/`footnotes` onto a real
# `object()`.

.PRESET <- function(
  id,
  label,
  domain,
  generator,
  roles = list(),
  options = list(),
  filters = list(),
  title = "",
  footnotes = character(0)
) {
  # Estimand seed: occurrence outputs (AE tables and co.) are as-treated;
  # every other generator seeds planned (ITT convention for demographics,
  # efficacy, and figures). Explicit `options$arm_mode` in a preset always
  # wins.
  if (is.null(options$arm_mode)) {
    options$arm_mode <- if (identical(generator, "occurrence")) {
      "actual"
    } else {
      "planned"
    }
  }
  list(
    id = id,
    label = label,
    domain = domain,
    generator = generator,
    roles = roles,
    options = options,
    filters = filters,
    title = title,
    footnotes = footnotes
  )
}

.PRESETS <- list(
  demographics = .PRESET(
    id = "demographics",
    label = "Demographics and Baseline Characteristics",
    domain = "Safety",
    generator = "summary",
    roles = list(
      treatment = "TRT01P",
      summarize = c("AGE", "SEX", "RACE")
    ),
    options = list(number = "14.1.1", number_label = "Table", decimals = 1L),
    title = "Demographics and Baseline Characteristics",
    footnotes = "Safety Population."
  ),
  disposition = .PRESET(
    id = "disposition",
    label = "Subject Disposition",
    domain = "Safety",
    generator = "crosstab",
    roles = list(
      treatment = "TRT01P",
      summarize = c("DISCFL", "DCDECOD")
    ),
    options = list(number = "14.1.2", number_label = "Table", decimals = 1L),
    title = "Subject Disposition",
    footnotes = "All Randomized Subjects."
  ),
  exposure = .PRESET(
    id = "exposure",
    label = "Extent of Exposure",
    domain = "Safety",
    generator = "summary",
    roles = list(
      treatment = "TRT01P",
      summarize = c("EXDOSE")
    ),
    options = list(number = "14.1.3", number_label = "Table", decimals = 1L),
    title = "Extent of Exposure to Study Drug",
    footnotes = "Safety Population."
  ),
  ae_overall = .PRESET(
    id = "ae_overall",
    label = "Overall Summary of Adverse Events",
    domain = "Safety",
    generator = "occurrence",
    roles = list(
      treatment = "TRT01P",
      hierarchy = "AEDECOD"
    ),
    options = list(
      number = "14.3.1",
      number_label = "Table",
      population = "safety",
      hier_sort = "freq"
    ),
    filters = list(list(column = "TRTEMFL", op = "==", value = "Y")),
    title = "Overall Summary of Treatment-Emergent Adverse Events",
    footnotes = "Safety Population. A subject is counted once per preferred term."
  ),
  ae_soc_pt = .PRESET(
    id = "ae_soc_pt",
    label = "Adverse Events by System Organ Class and Preferred Term",
    domain = "Safety",
    generator = "occurrence",
    roles = list(
      treatment = "TRT01P",
      hierarchy = c("AEBODSYS", "AEDECOD")
    ),
    options = list(
      number = "14.3.2",
      number_label = "Table",
      population = "safety",
      hier_sort = "freq"
    ),
    filters = list(list(column = "TRTEMFL", op = "==", value = "Y")),
    title = "Adverse Events by System Organ Class and Preferred Term",
    footnotes = "Safety Population."
  ),
  ae_related = .PRESET(
    id = "ae_related",
    label = "Drug-Related Adverse Events by SOC and PT",
    domain = "Safety",
    generator = "occurrence",
    roles = list(
      treatment = "TRT01P",
      hierarchy = c("AEBODSYS", "AEDECOD")
    ),
    options = list(
      number = "14.3.3",
      number_label = "Table",
      population = "safety",
      hier_sort = "freq"
    ),
    filters = list(
      list(column = "TRTEMFL", op = "==", value = "Y"),
      list(column = "AEREL", op = "==", value = "RELATED")
    ),
    title = "Drug-Related Adverse Events by System Organ Class and Preferred Term",
    footnotes = "Safety Population. Investigator-assessed causality."
  ),
  sae = .PRESET(
    id = "sae",
    label = "Serious Adverse Events by SOC and PT",
    domain = "Safety",
    generator = "occurrence",
    roles = list(
      treatment = "TRT01P",
      hierarchy = c("AEBODSYS", "AEDECOD")
    ),
    options = list(
      number = "14.3.4",
      number_label = "Table",
      population = "safety",
      hier_sort = "freq"
    ),
    filters = list(list(column = "AESER", op = "==", value = "Y")),
    title = "Serious Adverse Events by System Organ Class and Preferred Term",
    footnotes = "Safety Population."
  ),
  ae_severity = .PRESET(
    id = "ae_severity",
    label = "Adverse Events by Maximum Severity",
    domain = "Safety",
    generator = "crosstab",
    roles = list(
      treatment = "TRT01P",
      summarize = "AESEV"
    ),
    options = list(number = "14.3.5", number_label = "Table", decimals = 1L),
    filters = list(list(column = "TRTEMFL", op = "==", value = "Y")),
    title = "Adverse Events by Maximum Severity",
    footnotes = "Safety Population. Worst-case severity per subject."
  ),
  deaths = .PRESET(
    id = "deaths",
    label = "Deaths by System Organ Class and Preferred Term",
    domain = "Safety",
    generator = "occurrence",
    roles = list(
      treatment = "TRT01P",
      hierarchy = c("AEBODSYS", "AEDECOD")
    ),
    options = list(
      number = "14.3.6",
      number_label = "Table",
      population = "safety",
      hier_sort = "freq"
    ),
    filters = list(list(column = "AESDTH", op = "==", value = "Y")),
    title = "Deaths by System Organ Class and Preferred Term",
    footnotes = "Safety Population."
  ),
  disc_due_to_ae = .PRESET(
    id = "disc_due_to_ae",
    label = "Discontinuations Due to Adverse Events by SOC and PT",
    domain = "Safety",
    generator = "occurrence",
    roles = list(
      treatment = "TRT01P",
      hierarchy = c("AEBODSYS", "AEDECOD")
    ),
    options = list(
      number = "14.3.7",
      number_label = "Table",
      population = "safety",
      hier_sort = "freq"
    ),
    filters = list(list(
      column = "AEOUT",
      op = "==",
      value = "STUDY DRUG WITHDRAWN"
    )),
    title = "Adverse Events Leading to Study Drug Discontinuation",
    footnotes = "Safety Population."
  ),
  vitals_by_visit = .PRESET(
    id = "vitals_by_visit",
    label = "Vital Signs Mean Over Time",
    domain = "Safety",
    generator = "line",
    roles = list(
      x = "AVISIT",
      y = "AVAL",
      group = "TRT01P"
    ),
    options = list(
      number = "14.3.8",
      number_label = "Figure",
      error_type = "ci",
      ci_level = 0.95
    ),
    title = "Mean Vital Sign Value Over Time by Treatment Arm",
    footnotes = "Safety Population."
  ),
  labs_by_visit = .PRESET(
    id = "labs_by_visit",
    label = "Laboratory Test Results Mean Over Time",
    domain = "Safety",
    generator = "line",
    roles = list(
      x = "AVISIT",
      y = "AVAL",
      group = "TRT01P"
    ),
    options = list(
      number = "14.3.9",
      number_label = "Figure",
      error_type = "ci",
      ci_level = 0.95
    ),
    title = "Mean Laboratory Value Over Time by Treatment Arm",
    footnotes = "Safety Population."
  ),
  labs_shift = .PRESET(
    id = "labs_shift",
    label = "Laboratory Shift Table (Baseline to Worst)",
    domain = "Safety",
    generator = "crosstab",
    roles = list(
      treatment = "TRT01P",
      summarize = "LBNRIND"
    ),
    options = list(number = "14.3.10", number_label = "Table", decimals = 1L),
    title = "Laboratory Test Shift from Baseline to Worst On-Treatment Value",
    footnotes = "Safety Population."
  ),
  km_os = .PRESET(
    id = "km_os",
    label = "Kaplan-Meier: Overall Survival",
    domain = "Efficacy",
    generator = "km",
    roles = list(
      time = "AVAL",
      censor = "CNSR",
      group = "TRT01P"
    ),
    options = list(
      number = "14.2.1",
      number_label = "Figure",
      event_value = 0,
      risk_table = TRUE,
      censor_marks = TRUE
    ),
    title = "Kaplan-Meier Plot of Overall Survival",
    footnotes = "Intent-to-Treat Population."
  ),
  km_pfs = .PRESET(
    id = "km_pfs",
    label = "Kaplan-Meier: Progression-Free Survival",
    domain = "Efficacy",
    generator = "km",
    roles = list(
      time = "AVAL",
      censor = "CNSR",
      group = "TRT01P"
    ),
    options = list(
      number = "14.2.2",
      number_label = "Figure",
      event_value = 0,
      risk_table = TRUE,
      censor_marks = TRUE
    ),
    title = "Kaplan-Meier Plot of Progression-Free Survival",
    footnotes = "Intent-to-Treat Population."
  ),
  mean_over_time = .PRESET(
    id = "mean_over_time",
    label = "Mean Change from Baseline Over Time",
    domain = "Efficacy",
    generator = "line",
    roles = list(
      x = "AVISIT",
      y = "CHG",
      group = "TRT01P"
    ),
    options = list(
      number = "14.2.3",
      number_label = "Figure",
      error_type = "ci",
      ci_level = 0.95
    ),
    title = "Mean Change from Baseline in Primary Endpoint Over Time",
    footnotes = "Intent-to-Treat Population."
  ),
  box_by_visit = .PRESET(
    id = "box_by_visit",
    label = "Distribution of Response by Visit",
    domain = "Efficacy",
    generator = "box",
    roles = list(
      x = "AVISIT",
      y = "AVAL",
      group = "TRT01P"
    ),
    options = list(
      number = "14.2.4",
      number_label = "Figure",
      mean_diamond = TRUE
    ),
    title = "Distribution of Analysis Value by Visit and Treatment Arm",
    footnotes = "Intent-to-Treat Population."
  ),
  response_summary = .PRESET(
    id = "response_summary",
    label = "Overall Response Rate",
    domain = "Efficacy",
    generator = "crosstab",
    roles = list(
      treatment = "TRT01P",
      summarize = "AVALC"
    ),
    options = list(number = "14.2.5", number_label = "Table", decimals = 1L),
    title = "Summary of Overall Response",
    footnotes = "Intent-to-Treat Population."
  ),
  pk_conc_by_time = .PRESET(
    id = "pk_conc_by_time",
    label = "Mean Plasma Concentration Over Time",
    domain = "PK",
    generator = "line",
    roles = list(
      x = "AVISIT",
      y = "AVAL",
      group = "TRT01P"
    ),
    options = list(
      number = "14.2.6",
      number_label = "Figure",
      error_type = "sd",
      y_label = "Concentration (ng/mL)"
    ),
    title = "Mean Plasma Concentration-Time Profile by Treatment Arm",
    footnotes = "Pharmacokinetic Population."
  ),
  concomitant_meds = .PRESET(
    id = "concomitant_meds",
    label = "Concomitant Medications by Class and Preferred Term",
    domain = "General",
    generator = "occurrence",
    roles = list(
      treatment = "TRT01P",
      hierarchy = c("AEBODSYS", "AEDECOD")
    ),
    options = list(
      number = "14.1.4",
      number_label = "Table",
      population = "safety",
      hier_sort = "alpha"
    ),
    title = "Concomitant Medications by Anatomical Class and Preferred Term",
    footnotes = "Safety Population."
  )
)

# ---- presets / preset -------------------------------------------------------

#' List every registered output preset
#'
#' Returns the v1 starter library: one entry per named starting config an
#' Outputs catalog can offer, keyed by its `id`. Each entry names a
#' [generators()] id and prefills that generator's `roles` with
#' CDISC-canonical variable names, typed `options` (always including a TLF
#' `number` and `number_label`), population `filters`, a default `title`, and
#' `footnotes`. Static and side-effect free -- no catalog, no database. A
#' preset only fills the slots its own generator actually exposes; it never
#' invents a slot.
#'
#' @return *`<list>`.* Named by preset `id`, in registry order. Each element
#'   has the shape documented at [preset()].
#'
#' @examples
#' # ---- Example 1: list every preset's id, domain, and TLF number ----
#' #
#' # The Outputs catalog groups presets by `domain` ("Safety" / "Efficacy" /
#' # "PK" / "General") and sorts within a domain by `options$number`.
#' ps <- presets()
#' data.frame(
#'   id = vapply(ps, `[[`, "", "id"),
#'   domain = vapply(ps, `[[`, "", "domain"),
#'   number = vapply(ps, function(p) p$options$number, "")
#' )
#'
#' # ---- Example 2: which generator each preset builds on ----
#' #
#' # Multiple presets can share one generator (both `ae_soc_pt` and `sae`
#' # build on the `"occurrence"` generator with different `filters`).
#' table(vapply(ps, `[[`, "", "generator"))
#'
#' @seealso
#' **Single lookup:** [preset()] to fetch one preset by id.
#'
#' **Underlying macro:** [generators()], [generator()] for the engine type a
#' preset's `roles` and `options` are validated against.
#' @export
presets <- function() {
  .PRESETS
}

#' Look up one output preset by id
#'
#' Fetches a single entry from the [presets()] registry: the preset's display
#' metadata (`label`, `domain`), the [generators()] id it builds on, and its
#' prefilled `roles` (a named list mapping a generator slot to a character
#' vector of CDISC-canonical variable names), `options` (always including
#' `number` / `number_label`), `filters`, `title`, and `footnotes`. An
#' Outputs catalog uses a preset to seed a new `object()` in one step, rather
#' than making the user fill every role by hand.
#'
#' @param id *Preset identifier.* `<character(1)>: required`. One of
#'   `names(presets())`, e.g. `"demographics"` or `"km_os"`.
#'
#'   **Restriction:** an unknown `id` aborts with class
#'   `arpillar_error_input`; it never returns `NULL`.
#'
#' @return *`<list>`.* One preset: `id`, `label`, `domain`
#'   (`"Safety"`/`"Efficacy"`/`"PK"`/`"General"`), `generator` (a
#'   [generators()] id), `roles` (`<list>`: slot name -> `<character>`
#'   variable names), `options` (`<list>`, includes `number <chr>` and
#'   `number_label <chr>`), `filters` (`<list>`), `title` (`<character(1)>`),
#'   `footnotes` (`<character>`).
#'
#' @examples
#' # ---- Example 1: the prefilled roles for an AE-by-SOC/PT preset ----
#' #
#' # `roles` maps directly onto the `"occurrence"` generator's `hierarchy` /
#' # `treatment` slots -- an Outputs catalog copies this straight onto a new
#' # `object()`'s `roles` without asking the user to re-pick variables.
#' ae <- preset("ae_soc_pt")
#' ae$roles
#' ae$options[c("number", "number_label", "population")]
#'
#' # ---- Example 2: an unknown id aborts instead of returning NULL ----
#' #
#' # A typo'd id is a caller bug, not a "not found -> NULL" case, so an
#' # Outputs catalog never silently seeds an empty output.
#' tryCatch(
#'   preset("waterfall"),
#'   arpillar_error_input = function(e) conditionMessage(e)
#' )
#'
#' @seealso
#' **Registry:** [presets()] for the full starter library.
#'
#' **Underlying macro:** [generator()] for the slots this preset's `roles`
#' must stay a subset of.
#' @export
preset <- function(id) {
  .check_scalar_chr(id, "id")
  p <- .PRESETS[[id]]
  if (is.null(p)) {
    cli::cli_abort(
      c(
        "Unknown output preset.",
        "x" = "No preset is named {.val {id}}.",
        "i" = "Available: {.val {names(.PRESETS)}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  p
}
