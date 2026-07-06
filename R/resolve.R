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
#' `role = "pop"` uses `object@options$population` (the subject-level
#' denominator frame for occurrence outputs) instead of `object@dataset`.
#'
#' @param object A configured S7 output.
#' @param catalog A catalog connection (`engine_open()`). May be NULL when
#'   the output already carries `options$arm` -- the override skips the
#'   structure probe.
#' @param role One of `"analysis"` (default) or `"pop"`.
#'
#' @return *`<character(1)>` or NULL.* The resolved arm column; NULL when no
#'   dataset is registered and no override is set.
#'
#' @export
resolve_arm <- function(
  object,
  catalog = NULL,
  role = c("analysis", "pop")
) {
  role <- match.arg(role)
  override_key <- if (role == "pop") "pop_arm" else "arm"
  v <- object@options[[override_key]]
  if (.usable(v)) {
    return(as.character(v)[[1L]])
  }
  mode <- object@options$arm_mode %||% "planned"
  suffix <- if (identical(mode, "actual")) "A" else "P"
  ds <- if (role == "pop") object@options$population else object@dataset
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
