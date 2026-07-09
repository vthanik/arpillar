# Resolvers -- three-tier option lookup + arm-column rule table.

#' Resolve an option through the object -> theme -> engine-default chain
#'
#' Every render-site option now flows through this resolver so a study-level
#' theme value (Setup) can act as the default for many outputs, while any
#' output's `options[[key]]` still wins locally.
#'
#' `object@options[[key]]` is preferred when non-empty; else the theme is
#' descended at `theme_path` (dot-separated, e.g. `"page.margins"`); else
#' `engine_default` is returned. An empty theme + an empty `options` slot
#' therefore renders byte-identically to the pre-resolver render leg -- the
#' load-bearing invariant proven by `test-golden_strip.R`.
#'
#' @param object A configured S7 output (`arpillar::object`).
#' @param theme A theme list (typically `report@theme`); may be empty.
#' @param key The option key on `object@options`.
#' @param theme_path Dot-separated path into `theme`.
#' @param engine_default The value to return when both slots are empty.
#'
#' @return The resolved value.
#'
#' @export
resolve_option <- function(object, theme, key, theme_path, engine_default) {
  v <- object@options[[key]]
  if (.usable(v)) {
    return(v)
  }
  v <- .theme_at(theme, theme_path)
  if (.usable(v)) {
    return(v)
  }
  engine_default
}

#' Resolve the arm column for an output through the per-object estimand
#'
#' Estimand is a property of the ANALYSIS, not the study or the population --
#' safety tables are typically actual-treatment (`TRT{01}A`), efficacy tables
#' planned (`TRT{01}P`), and demographics-on-safety-population is often
#' planned. So the estimand rides on `object@options$arm_mode`, seeded per
#' generator (`occurrence` -> `"actual"`; every other generator ->
#' `"planned"`) and overridable per output. There is no study-level mode.
#'
#' Rule table -- structure x mode:
#'
#'   subject     + actual   -> TRT01A
#'   subject     + planned  -> TRT01P
#'   bds         + actual   -> TRTA
#'   bds         + planned  -> TRTP
#'   occurrence  + actual   -> TRTA
#'   occurrence  + planned  -> TRTP
#'   generic     + actual   -> TRTA
#'   generic     + planned  -> TRTP
#'
#' `object@options$arm` (analysis) or `object@options$pop_arm` (denominator)
#' is a raw-string override that wins over the rule.
#'
#' `role = "pop"` probes the subject-level denominator frame for an occurrence
#' output: the dataset of the bound analysis set (`resolve_population()`),
#' instead of `object@dataset`. A `theme` (typically `report@theme`) supplies
#' the set register; without it, a legacy `options$population = "ADSL"` still
#' resolves to that dataset directly.
#'
#' @param object A configured S7 output.
#' @param catalog A catalog connection (`engine_open()`). May be NULL when
#'   the output already carries `options$arm` -- the override skips the
#'   structure probe.
#' @param role One of `"analysis"` (default) or `"pop"`.
#' @param theme A theme list (typically `report@theme`); used only by
#'   `role = "pop"` to resolve the bound analysis set to its dataset. Empty by
#'   default -- a legacy literal population then resolves to itself.
#' @param pop_dataset An explicit denominator dataset to probe for
#'   `role = "pop"`, overriding the analysis-set lookup. `build_ard()` passes
#'   the ALREADY-resolved dataset (after the orphan fallback) so the pop-arm
#'   structure probe matches the frame the denominator actually pulls from --
#'   otherwise an orphan set id probes a different (unregistered) name and the
#'   two diverge. NULL falls back to the analysis-set lookup.
#' @param mode *Pre-resolved estimand.* `<character(1)> | NULL: default NULL`.
#'   One of `"actual"` / `"planned"`. When supplied it wins over
#'   `options$arm_mode`, so a caller that resolved the estimand from a
#'   population `basis` (see `.estimand_mode()`) can drive the rule table
#'   directly. NULL keeps the legacy `options$arm_mode %||% "planned"` read.
#'
#' @return *`<character(1)>` or NULL.* The resolved arm column; NULL when no
#'   dataset is registered and no override is set.
#'
#' @export
resolve_arm <- function(
  object,
  catalog = NULL,
  role = c("analysis", "pop"),
  theme = list(),
  pop_dataset = NULL,
  mode = NULL
) {
  role <- match.arg(role)
  override_key <- if (role == "pop") "pop_arm" else "arm"
  v <- object@options[[override_key]]
  if (.usable(v)) {
    return(as.character(v)[[1L]])
  }
  # `mode` lets the caller pass an already-resolved estimand (from a population
  # basis or generator fallback -- see `.estimand_mode()`); NULL preserves the
  # legacy read of `options$arm_mode` (planned default) for direct callers.
  if (is.null(mode)) {
    mode <- object@options$arm_mode %||% "planned"
  }
  suffix <- if (identical(mode, "actual")) "A" else "P"
  ds <- if (role == "pop") {
    if (.usable(pop_dataset)) {
      pop_dataset
    } else {
      resolve_population(object, theme)$dataset
    }
  } else {
    object@dataset
  }
  if (!.usable(ds) || is.null(catalog)) {
    return(NULL)
  }
  kind <- tryCatch(
    detect_structure(catalog, as.character(ds)[[1L]]),
    error = function(e) "generic"
  )
  switch(
    kind,
    subject = paste0("TRT01", suffix),
    paste0("TRT", suffix)
  )
}

#' Resolve an output's bound analysis set (population)
#'
#' Resolves `object@options$population` to the analysis set it names: the
#' per-output binding wins, else the study default `theme$default_population`;
#' the id is then looked up in `theme$populations` for its label, subject-level
#' dataset, and row filter. This is the single precedence mechanism the render
#' seam uses to scope a population -- [build_ard()] ANDs the resolved `filter`
#' into its pulls, and (for an `"occurrence"` output) takes the incidence
#' denominator from `dataset`.
#'
#' @details
#' **Legacy literal fallback.** An id that is NOT a key of `theme$populations`
#' is read as a bare dataset name -- the pre-analysis-set convention, where
#' `options$population` held the occurrence denominator dataset directly (e.g.
#' `"ADSL"`). It resolves to `dataset = <that value>`, `filter = list()`, so an
#' older report renders exactly as it did before analysis sets existed. An
#' empty `theme` therefore leaves every legacy binding byte-identical -- the
#' load-bearing invariant proven by `test-golden_strip.R`.
#'
#' @param object *A configured output.* `<object>: required`. Read only for
#'   `options$population`, the per-output binding.
#' @param theme *A theme list.* `<list>: default list()`. Typically
#'   `report@theme`; supplies `default_population` and the `populations`
#'   register. An empty theme resolves only a legacy-literal binding.
#'
#' @return *`<list>`.* Five fields: `id` (the resolved set id, or `NA` when no
#'   population is bound), `label` (the set's display label, or `NA`), `dataset`
#'   (the set's subject-level dataset, the legacy literal, or `NULL`), `filter`
#'   (the compiled `list(column, op, value)` predicates, or `list()`), and
#'   `basis` (the estimand the set implies -- `"actual"` / `"planned"` -- or
#'   `NA` when the set declares none).
#'
#' @examples
#' # ---- Example 1: a per-output binding resolves to its set record ----
#' #
#' # `options$population = "safety"` is looked up in `theme$populations`; the
#' # set's filter string is compiled to the structured predicates build_ard
#' # ANDs into its pulls.
#' obj <- object(
#'   id = "t1", type = "summary", dataset = "ADSL",
#'   options = list(population = "safety")
#' )
#' theme <- list(populations = list(
#'   safety = list(
#'     label = "Safety Analysis Set", dataset = "ADSL", filter = 'SAFFL == "Y"'
#'   )
#' ))
#' resolve_population(obj, theme)
#'
#' # ---- Example 2: an unknown id is a legacy literal dataset name ----
#' #
#' # Old occurrence reports set `population = "ADSL"` (the denominator dataset).
#' # With no matching set it resolves to that dataset and no filter, so an empty
#' # theme reproduces the pre-analysis-set render.
#' legacy <- object(
#'   id = "t2", type = "occurrence", dataset = "ADAE",
#'   options = list(population = "ADSL")
#' )
#' resolve_population(legacy, list())
#'
#' @seealso
#' **Sibling resolvers:** [resolve_option()] for a single option,
#' [resolve_arm()] for the treatment column.
#'
#' **Consumer:** [build_ard()], which applies the resolved filter and
#' denominator dataset.
#' @export
resolve_population <- function(object, theme = list()) {
  # `[[` (exact) not `$` -- guard the partial-match trap `.arm_var()` documents.
  id <- object@options[["population"]]
  if (!.usable(id)) {
    id <- .theme_at(theme, "default_population")
  }
  if (!.usable(id)) {
    return(list(
      id = NA_character_,
      label = NA_character_,
      dataset = NULL,
      filter = list(),
      basis = NA_character_
    ))
  }
  id <- as.character(id)[[1L]]
  pops <- .theme_at(theme, "populations")
  set <- if (is.list(pops)) pops[[id]] else NULL
  if (is.null(set)) {
    # Legacy literal: `options$population` was a bare dataset name.
    return(list(
      id = id,
      label = NA_character_,
      dataset = id,
      filter = list(),
      basis = NA_character_
    ))
  }
  list(
    id = id,
    label = set$label %||% NA_character_,
    dataset = set$dataset,
    filter = .compile_filter(set$filter %||% ""),
    # Estimand basis the analysis set implies ("actual"/"planned"); consumed by
    # `.estimand_mode()`. Absent -> NA -> the generator fallback decides.
    basis = set$basis %||% NA_character_
  )
}

# ---- internal helpers ------------------------------------------------------

#' Is a resolved value usable (non-null, non-NA, non-empty)?
#' @noRd
.usable <- function(v) {
  if (is.null(v)) {
    return(FALSE)
  }
  if (length(v) == 0L) {
    return(FALSE)
  }
  if (is.atomic(v) && all(is.na(v))) {
    return(FALSE)
  }
  if (is.character(v) && !any(nzchar(v))) {
    return(FALSE)
  }
  TRUE
}

#' Descend `theme` at a dot-separated path; NULL on any miss.
#' @noRd
.theme_at <- function(theme, path) {
  if (is.null(theme) || !is.list(theme)) {
    return(NULL)
  }
  if (is.null(path) || !nzchar(path)) {
    return(NULL)
  }
  parts <- strsplit(path, ".", fixed = TRUE)[[1L]]
  x <- theme
  for (p in parts) {
    if (!is.list(x)) {
      return(NULL)
    }
    x <- x[[p]]
    if (is.null(x)) {
      return(NULL)
    }
  }
  x
}
