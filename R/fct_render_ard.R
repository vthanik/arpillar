# Stage 1 of the two-stage render seam: the ARD (Analysis Results Data) stage.
#
# `build_ard(con, object)` turns a configured S7 `object` into a 'cards' ARD --
# a `card` tibble -- and NOTHING downstream (no wide pivot, no display shaping).
# The display stage (decimals, cutoffs, level relabels, Total synthesis, the
# tabular/ggplot render) is a SEPARATE later slice keyed on display options, so
# a display-only edit never re-runs this collect + ARD composition.
#
# The seam is roles-only: an `object` carries an ordered list of `role`s, each a
# named `slot` with ordered `data_item`s. This stage reads three slots:
#   * "treatment" (a.k.a. "group") -- the single by-arm split variable.
#   * "summarize" -- an ORDERED mix of measure + category items; measures get
#     ard_summary stats, categories get ard_tabulate n/percent.
#   * "hierarchy" (type = "occurrence" only) -- an ORDERED list of 1 or 2
#     classification items (e.g. AEBODSYS, AEDECOD); the first item is the top
#     level (SOC), the second the leaf (PT). Feeds ard_stack_hierarchical.
#   * "population" is expressed as `object@filters` (a structured filter list),
#     scoping which rows enter the ARD; the categorical percent BASE is the
#     population N per arm, so the (N=) header and the % denominator agree under
#     missingness. An "occurrence" object additionally names a SECOND, subject-
#     level dataset via the bound analysis set (`object@options$population`) --
#     the event-level dataset (`object@dataset`) cannot supply its own
#     denominator (a subject with 3 AE rows would inflate N); see
#     `.resolve_pop_dataset()`.
#
# Column visibility (hardening report section 5.2): only the columns the roles
# and filters name are pulled from DuckDB -- never the whole dataset.
#
# Cache key (documented here; the cache itself lands with the display stage):
# the ARD is a pure function of
#   dataset + filters + roles(slots + item order + item names) + group(arm var).
# Two objects with the same tuple produce byte-identical ARDs, so a memoizer
# keyed on that tuple is sound.

# ---- build_ard ------------------------------------------------------------

#' Compose an Analysis Results Data frame for an output
#'
#' The first stage of the render seam: given a catalog and a configured
#' [object], pull only the needed columns of the filtered population from DuckDB
#' and compose a 'cards' ARD keyed to the object's `type`. The result is a
#' `card` tibble -- the stable, display-agnostic input to the later display /
#' render stage.
#'
#' @details
#' **Roles-only.** The object's configuration lives entirely in its ordered
#' `roles`. A `"treatment"` (or `"group"`) role names the single by-arm split; a
#' `"summarize"` role holds an ordered mix of measure and category `data_item`s;
#' `object@filters` scopes the population.
#'
#' **Population-N percent base.** Categorical percentages use the population N
#' per arm as the denominator (via cards' `denominator = <data frame>`), so a
#' subject with a missing category value still counts in the arm N. The `(N=)`
#' header and the `%` denominator therefore agree under missingness.
#'
#' **Order preserved.** The stacked ARD lists variables in the exact order the
#' `"summarize"` role gives them (measures and categories interleaved as
#' configured).
#'
#' **Cache key.** The ARD is a pure function of dataset + filters + roles + group
#' arm. A caller may memoize on that tuple; the ARD does not depend on any
#' display option.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param object *A configured output.* `<object>: required`. Must bind a
#'   `dataset`, expose a single-item `"treatment"`/`"group"` role, and (for
#'   `type = "summary"`) a `"summarize"` role, (for `type = "crosstab"`) a
#'   `"row"`/`"summarize"` category role, or (for `type = "occurrence"`) a
#'   `"hierarchy"` role of 1-2 ordered classification items plus
#'   `options$population` naming a second, subject-level registered dataset.
#' @param theme *A theme list.* `<list>: default list()`. Typically
#'   `report@theme`. Its `populations` register resolves the output's bound
#'   analysis set (`options$population`) to a row filter -- ANDed into the pull
#'   -- and, for an occurrence output, the incidence denominator dataset
#'   (see [resolve_population()]). An empty theme scopes by `object@filters`
#'   alone, so a legacy render is byte-identical.
#'
#' @return *`<card>`.* A 'cards' ARD tibble (class `card`): one row per
#'   variable x arm x statistic, ready for the display stage.
#'
#' @examples
#' # ---- Example 1: a demographics-style summary ARD ----
#' #
#' # AGE (a measure) contributes mean/sd/median/...; SEX (a category) contributes
#' # n and percent, both split by the treatment arm. The percent base is the
#' # arm's population N.
#' df <- data.frame(
#'   USUBJID = sprintf("S%02d", 1:6),
#'   TRT01P = c("A", "B", "A", "B", "A", "B"),
#'   AGE = c(30, 40, 50, 60, 55, 33),
#'   SEX = c("M", "F", "M", "F", "F", "M"),
#'   stringsAsFactors = FALSE
#' )
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' obj <- object(
#'   id = "t1", type = "summary", dataset = "ADSL",
#'   roles = list(
#'     role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
#'     role(slot = "summarize", items = list(
#'       data_item(name = "AGE", role_type = "measure"),
#'       data_item(name = "SEX", role_type = "category")
#'     ))
#'   )
#' )
#' ard <- build_ard(con, obj)
#' unique(ard$variable)
#' engine_close(con)
#'
#' @seealso [collect_data()] for the pushed-down pull this stage builds on;
#'   [object] for the configuration it reads.
#' @export
build_ard <- function(con, object, theme = list()) {
  .check_catalog(con)
  .check_object(object)

  if (object@type == "occurrence") {
    return(.build_ard_occurrence(con, object, theme))
  }

  arm <- .arm_var(object, catalog = con, theme = theme)
  items <- .summarize_items(object)
  page_by <- .page_by_opt(object)
  by_vars <- vapply(.by_items(object), function(it) it@name, character(1))
  if (length(by_vars) > 0L && !is.null(page_by)) {
    cli::cli_abort(
      c(
        "Cannot combine a page split with nested {.val by} grouping.",
        "x" = "Both {.arg page_by} and a {.val by} role are set on this output.",
        "i" = "Use one or the other; nested {.val by} within pages is not supported yet."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  # A variable cannot be a page split / `by` split AND a summarized row block at
  # once (cards rejects the duplicated column); splitting by it removes its
  # rows, the standard submission convention.
  items <- .drop_page_by_item(items, page_by)
  items <- .drop_by_items(items, by_vars)
  vars <- vapply(items, function(it) it@name, character(1))

  # The bound analysis set's row filter is ANDed on top of the output's own
  # filters (empty theme -> no set filter -> byte-identical to the legacy pull).
  pop <- resolve_population(object, theme)

  # Column visibility: pull only the arm + summarize (+ page-by + by) columns,
  # scoped by the output + population filters. Nothing else leaves DuckDB.
  needed <- unique(c(arm, vars, page_by, by_vars))
  data <- .collect_filtered(
    con,
    object@dataset,
    needed,
    c(object@filters, pop$filter)
  )
  .require_present(needed, names(data), object@dataset)

  build <- function(dat) {
    switch(
      object@type,
      summary = .ard_summary(dat, items, arm, page_by, by_vars),
      crosstab = .ard_crosstab(dat, items, arm, page_by, by_vars),
      cli::cli_abort(
        c(
          "Cannot build an ARD for this output.",
          "x" = "Unsupported {.arg type} {.val {object@type}}.",
          "i" = "This stage handles {.val summary}, {.val crosstab}, and {.val occurrence}."
        ),
        class = "arpillar_error_input",
        call = rlang::caller_env()
      )
    )
  }
  ard <- build(data)
  if (isTRUE(object@options$total)) {
    # The pooled Total arm: the SAME stack over all rows, with the arm
    # column overwritten to the literal "Total" -- so the Total rows carry
    # group1_level "Total" and every downstream consumer (cells, header N)
    # treats it as one more arm. The display leg pins it last.
    data[[arm]] <- "Total"
    ard <- cards::bind_ard(ard, build(data), .quiet = TRUE)
  }
  # Stamp the resolved arm-column name so render_display sees the same
  # value without needing catalog access.
  attr(ard, "arm_var") <- arm
  # Stamp each summarized variable's observed (significant) decimal precision so
  # render_display can round each stat per T-103 (base + per-stat offset)
  # without catalog access. A non-numeric column returns 0L (harmless).
  attr(ard, "obs_precision") <- stats::setNames(
    as.list(vapply(
      vars,
      function(v) column_precision(con, object@dataset, v),
      integer(1)
    )),
    vars
  )
  ard
}

#' Build an occurrence ARD: two datasets, a hierarchy, subject-level incidence.
#'
#' An "occurrence" object has a DIFFERENT shape from summary/crosstab: its
#' `@dataset` is the EVENT-level frame (e.g. ADAE, several rows per subject),
#' and it needs a SECOND, subject-level frame (`options$population`, e.g.
#' ADSL) as the incidence denominator -- reusing the event frame as its own
#' denominator would count a multi-event subject's arm N once per event row,
#' not once per subject. This helper is dispatched from `build_ard()` BEFORE
#' the generic `.summarize_items()` pull, which would otherwise abort (an
#' occurrence object has no `"summarize"` role at all).
#' @noRd
.build_ard_occurrence <- function(con, object, theme = list()) {
  pop <- resolve_population(object, theme)
  # Resolve the denominator dataset FIRST (it may fall back off an orphan set
  # id), then probe the pop arm against THAT dataset -- otherwise the arm probe
  # would resolve against the unregistered set id and diverge from the frame the
  # denominator actually pulls from.
  pop_dataset <- .resolve_pop_dataset(con, pop, theme)
  arm <- .arm_var(object, catalog = con, theme = theme)
  pop_arm <- .pop_arm_var(
    object,
    catalog = con,
    fallback = arm,
    theme = theme,
    pop_dataset = pop_dataset
  )
  hier_items <- .hierarchy_items(object)
  hier_vars <- vapply(hier_items, function(it) it@name, character(1))
  id <- .subject_id_var(object)

  # `id` is required on BOTH pulls: ard_stack_hierarchical's `id =` selects a
  # column of `data` (the event frame) to dedup subjects within each
  # hierarchy node; `denominator`'s own `id` (below) gates the by-var
  # univariate N.
  #
  # The analysis-set filter scopes BOTH the event numerator and the subject
  # denominator (numerator and denominator share one population). The output's
  # own `@filters` scope ONLY the event pull -- an event-level predicate
  # (e.g. TRTEMFL) must shrink incidence without moving the population N.
  needed <- unique(c(arm, hier_vars, id))
  data <- .collect_filtered(
    con,
    object@dataset,
    needed,
    c(object@filters, pop$filter)
  )
  .require_present(needed, names(data), object@dataset)

  pop_data <- .collect_filtered(con, pop_dataset, c(id, pop_arm), pop$filter)
  .require_present(c(id, pop_arm), names(pop_data), pop_dataset)
  # Event and pop can name arm differently (e.g. ADAE.TRTA + ADSL.TRT01A
  # under estimand = actual). cards needs one arm column name; rename the
  # pop column to match the analysis arm.
  if (!identical(arm, pop_arm)) {
    pop_data[[arm]] <- pop_data[[pop_arm]]
    pop_data[[pop_arm]] <- NULL
  }

  over <- .occ_overall_opt(object)
  ard <- .ard_occurrence(data, hier_vars, arm, pop_data, id, over)
  if (isTRUE(object@options$total)) {
    # Pooled Total arm: both the event frame and the subject-level
    # denominator collapse to the "Total" literal (see build_ard()).
    data[[arm]] <- "Total"
    pop_data[[arm]] <- "Total"
    ard <- cards::bind_ard(
      ard,
      .ard_occurrence(data, hier_vars, arm, pop_data, id, over),
      .quiet = TRUE
    )
  }
  attr(ard, "arm_var") <- arm
  ard
}

#' The subject-level denominator arm column: `options$pop_arm` override, else
#' the estimand's subject-family column (`resolve_arm(role = "pop")`) when the
#' role is a standard family AND that column EXISTS in the denominator frame,
#' else `fallback` (the analysis arm -- historic behavior). `pop_dataset` is the
#' already-resolved denominator frame the arm probe + existence check must
#' match. A custom arm var (DOSGRP) or a missing counterpart keeps `fallback`.
#' @noRd
.pop_arm_var <- function(
  object,
  catalog = NULL,
  fallback = NULL,
  theme = list(),
  pop_dataset = NULL
) {
  # `[[` for exact match -- see `.arm_var()` above for the partial-match trap.
  ovr <- object@options[["pop_arm"]]
  if (.usable(ovr)) {
    return(as.character(ovr)[[1L]])
  }
  r <- .find_role(object, c("treatment", "group"))
  role <- if (!is.null(r) && length(r@items) == 1L) r@items[[1L]]@name else NULL
  if (is.null(catalog) || is.null(role) || !.is_std_arm(role)) {
    return(fallback)
  }
  mode <- .estimand_mode(object, theme)
  v <- resolve_arm(
    object,
    catalog,
    role = "pop",
    theme = theme,
    pop_dataset = pop_dataset,
    mode = mode
  )
  if (.usable(v) && .column_present(catalog, pop_dataset, v)) {
    return(as.character(v)[[1L]])
  }
  fallback
}

# ---- type legs ------------------------------------------------------------

#' Stack per-item ARDs for a summary output, preserving item order.
#'
#' Each summarize item becomes one inner cards call: a measure -> `ard_summary`
#' (default continuous stat set), a category -> `ard_tabulate` with the
#' population data frame as the denominator (so the percent base is the arm's
#' population N, not the non-missing count). `ard_stack(.by = arm)` splits every
#' call by the treatment arm AND preserves the calls' appearance order.
#' @noRd
.ard_summary <- function(data, items, arm, page_by = NULL, by_vars = NULL) {
  quos <- lapply(items, function(it) .item_call(it, data))
  .stack_by_arm(data, quos, arm, page_by, by_vars)
}

#' A 2-way categorical crosstab: the row category x the treatment arm.
#'
#' Same population-N percent base as the summary categorical leg. The row
#' variable is the first (and here only) summarize category item.
#' @noRd
.ard_crosstab <- function(data, items, arm, page_by = NULL, by_vars = NULL) {
  cats <- Filter(function(it) it@role_type == "category", items)
  if (length(cats) == 0L) {
    cli::cli_abort(
      c(
        "Cannot build a crosstab ARD.",
        "x" = "A crosstab needs at least one category variable to tabulate.",
        "i" = "Add a {.val category} item to the summarize role."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  quos <- lapply(cats, function(it) .tabulate_call(it, data))
  .stack_by_arm(data, quos, arm, page_by, by_vars)
}

#' A SOC>PT (or PT-only) subject-level AE incidence ARD.
#'
#' Unlike `.ard_summary()`/`.ard_crosstab()`, this calls
#' `cards::ard_stack_hierarchical()` directly rather than going through
#' `ard_stack()` -- hierarchical stacking is already one self-contained call,
#' not several inner calls to splice together. `hier_vars[1]` is the top level
#' (SOC); a subject with multiple event rows under one hierarchy node is
#' counted once there (cards' own last-row-per-group dedup, keyed on `id`).
#' `pop_data` (a SEPARATE, subject-level frame) supplies the arm N denominator
#' -- see `.build_ard_occurrence()` for why it cannot be `data` itself.
#' @noRd
.ard_occurrence <- function(data, hier_vars, arm, pop_data, id, over = FALSE) {
  cards::ard_stack_hierarchical(
    data,
    variables = cards::all_of(hier_vars),
    by = cards::all_of(arm),
    denominator = pop_data,
    id = cards::all_of(id),
    # `over_variables` adds the "..ard_hierarchical_overall.." bucket: distinct
    # subjects with >=1 event per arm (the "any adverse event" row). It does NOT
    # touch the SOC/PT rows -- they stay byte-identical when `over = FALSE`.
    over_variables = over
  )
}

# ---- cards call builders --------------------------------------------------
#
# cards' `ard_stack` captures its `...` UNEVALUATED (`enquos`), requires each to
# be a simple call, extracts the call args, and re-runs the call itself with
# `data`/`by` injected. So each inner call must be handed over as an unevaluated
# quosure -- NOT a pre-evaluated ARD (evaluating `ard_summary()` here would
# error: no `data`). We inline the variable name and (for tabulate) the
# population frame into the quosure so `ard_stack` re-invokes the call with them.

#' Build the inner cards quosure for one summarize item (measure or category).
#' @noRd
.item_call <- function(it, data) {
  if (it@role_type == "measure") {
    return(.summary_call(it))
  }
  .tabulate_call(it, data)
}

#' An `ard_summary` inner quosure over one measure variable.
#'
#' Computes cards' default continuous set (N, mean, sd, median, p25, p75, min,
#' max) PLUS arframe's extended vocabulary (`.cont_extra_fns()`: se/cv/var/iqr/
#' sum/p1..p99/lclm/uclm and the geometric PK family); the display stage selects
#' which to show. The default eight come from `continuous_summary_fns()`
#' verbatim, so an unchanged output's ARD -- hence its render -- is byte-
#' identical to the pre-extension leg (test-golden_strip.R). The extras are
#' inlined as closure OBJECTS via `!!` (not a name reference), so they survive
#' `ard_stack()`'s capture-and-rerun without needing to resolve a symbol in
#' cards' evaluation frame. The variable name is inlined too, so the quosure
#' carries no free symbol.
#' @noRd
.summary_call <- function(it) {
  fns <- c(cards::continuous_summary_fns(), .cont_extra_fns())
  rlang::quo(cards::ard_summary(
    variables = !!it@name,
    statistic = cards::everything() ~ !!fns
  ))
}

#' An `ard_tabulate` inner quosure over one category variable, POPULATION-N based.
#'
#' `denominator = !!data` inlines the whole (already filtered) population frame
#' as the base; under `ard_stack(.by = arm)` cards splits that frame by the same
#' arm, so N is the arm's population count and the percent rebases to n / arm_N
#' -- correct under missingness (a subject with a missing level still counts in
#' the arm N).
#' @noRd
.tabulate_call <- function(it, data) {
  rlang::quo(cards::ard_tabulate(variables = !!it@name, denominator = !!data))
}

#' Stack a list of inner cards quosures, split by the treatment arm.
#'
#' `ard_stack` preserves the quosures' appearance order and grafts the `.by`
#' grouping onto each; the returned object is a `card` tibble.
#' @noRd
.stack_by_arm <- function(data, quos, arm, page_by = NULL, by_vars = NULL) {
  # `.by` order fixes cards' group numbering by position: arm -> group1,
  # page_by -> group2, then each nested `by` var -> group3, group4, ...
  # NULL entries collapse out (`c(arm, NULL, NULL)` == `arm`), so an output
  # with neither page_by nor `by` stacks `.by = c(arm)` -- byte-identical.
  by_syms <- rlang::syms(c(arm, page_by, by_vars))
  rlang::inject(cards::ard_stack(data, !!!quos, .by = c(!!!by_syms)))
}

#' Drop the page-by variable from the summarize items (its rows are the
#' page split now). Aborts when that would leave nothing to summarize.
#' @noRd
.drop_page_by_item <- function(items, page_by) {
  if (is.null(page_by)) {
    return(items)
  }
  kept <- Filter(function(it) !identical(it@name, page_by), items)
  if (length(kept) == 0L) {
    cli::cli_abort(
      c(
        "Cannot page by the only summarize variable.",
        "x" = "{.val {page_by}} is the single summarize item AND the page split.",
        "i" = "Add another summarize variable, or clear the page-by option."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  kept
}

#' The `page_by` layout option: a single column name, or NULL. Only the
#' summary/crosstab legs honor it (occurrence ignores it, documented on
#' `layout_schema()`).
#' @noRd
.page_by_opt <- function(object) {
  v <- object@options$page_by
  if (is.null(v) || length(v) != 1L || is.na(v) || !nzchar(v)) {
    return(NULL)
  }
  as.character(v)
}

# ---- role extraction ------------------------------------------------------

#' Is a name a standard CDISC actual/planned arm family member?
#'
#' TRUE only for the four columns the `resolve_arm()` rule table derives across
#' dataset kinds: `TRT01A`/`TRT01P` (subject) and `TRTA`/`TRTP` (event). Any
#' other name (ARM, ACTARM, DOSGRP, TRT02A, a numeric `*N` code) has no
#' actual/planned counterpart the engine can invent, so `.arm_var()` keeps the
#' Roles pick verbatim -- a custom treatment variable is never rewritten.
#' @noRd
.is_std_arm <- function(v) {
  is.character(v) && length(v) == 1L && !is.na(v) && grepl("^TRT(01)?[AP]$", v)
}

#' The per-output estimand: `"actual"` or `"planned"`, never NA.
#'
#' Precedence: an explicit `options$arm_mode` toggle ("actual"/"planned") wins;
#' else the bound population's `basis` (Setup > Analysis sets); else the
#' generator convention (occurrence -> actual, every other -> planned). An
#' `arm_mode` of `"auto"` (or any non-actual/planned value) is treated as unset,
#' so the toggle's default state defers to the population. The generator
#' fallback reproduces the historical per-generator preset seed, so an output
#' that binds no basis renders byte-identically to before this resolver.
#' @noRd
.estimand_mode <- function(object, theme = list()) {
  m <- object@options[["arm_mode"]]
  if (.usable(m) && as.character(m)[[1L]] %in% c("actual", "planned")) {
    return(as.character(m)[[1L]])
  }
  b <- resolve_population(object, theme)$basis
  if (.usable(b) && as.character(b)[[1L]] %in% c("actual", "planned")) {
    return(as.character(b)[[1L]])
  }
  if (identical(object@type, "occurrence")) "actual" else "planned"
}

#' Does `column` exist in `dataset`? FALSE without a catalog (render_display
#' path) or on any probe error -- the caller then keeps the role var, never
#' resolving to a column the pull would fail on.
#' @noRd
.column_present <- function(catalog, dataset, column) {
  if (is.null(catalog) || !.usable(dataset) || !.usable(column)) {
    return(FALSE)
  }
  cols <- tryCatch(
    data_items(catalog, as.character(dataset)[[1L]])$name,
    error = function(e) character(0)
  )
  as.character(column)[[1L]] %in% cols
}

#' The single treatment/group arm variable, or abort.
#'
#' Precedence:
#'   1. `options$arm` -- an explicit raw column override wins.
#'   2. The Roles pick verbatim when there is no catalog to verify against, or
#'      the pick is NOT a standard actual/planned family (`.is_std_arm()`) --
#'      a custom arm var (DOSGRP) is never rewritten.
#'   3. Otherwise the estimand (`.estimand_mode()`) drives the `resolve_arm()`
#'      rule table; its column is adopted only when it DIFFERS from the role var
#'      AND EXISTS in the dataset. This is what lets a role of `TRT01P` render as
#'      `TRTA` on an event frame that carries only `TRTA`, while never inventing
#'      a column the pull would then fail on.
#'
#' `catalog = NULL` (render_display) always yields the role var; `build_ard`
#' passes `con` + `theme` and stamps the resolved name on the ARD
#' (`attr(ard, "arm_var")`) so render_display sees the same column.
#' @noRd
.arm_var <- function(object, catalog = NULL, theme = list()) {
  # `[[` (exact match) not `$` (partial match): `options$arm` silently
  # matches `options$arm_mode`, so a preset that only sets `arm_mode`
  # would be read as if it had set `arm` too -- and take the literal
  # `arm_mode` value ("actual"/"planned") as a column name.
  ovr <- object@options[["arm"]]
  if (.usable(ovr)) {
    return(as.character(ovr)[[1L]])
  }
  r <- .find_role(object, c("treatment", "group"))
  if (is.null(r)) {
    cli::cli_abort(
      c(
        "Cannot build an ARD.",
        "x" = "The output has no {.val treatment} (or {.val group}) role.",
        "i" = "Add a role naming the by-arm split variable."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  if (length(r@items) != 1L) {
    cli::cli_abort(
      c(
        "Cannot build an ARD.",
        "x" = "The {.val treatment} role must hold exactly one variable.",
        "i" = "It currently holds {length(r@items)}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  role <- r@items[[1L]]@name
  # A custom arm var, or no catalog to verify against: the Roles pick stands.
  if (is.null(catalog) || !.is_std_arm(role)) {
    return(role)
  }
  # Standard family: let the estimand steer the rule table, but adopt its
  # column only when it both differs from the role var and actually exists.
  mode <- .estimand_mode(object, theme)
  cand <- resolve_arm(object, catalog, mode = mode)
  if (
    .usable(cand) &&
      !identical(as.character(cand)[[1L]], role) &&
      .column_present(catalog, object@dataset, cand)
  ) {
    return(as.character(cand)[[1L]])
  }
  role
}

#' The ordered summarize items, or abort when the role is empty/absent.
#' @noRd
.summarize_items <- function(object) {
  r <- .find_role(object, c("summarize", "row"))
  if (is.null(r) || length(r@items) == 0L) {
    cli::cli_abort(
      c(
        "Cannot build an ARD.",
        "x" = "The output has no {.val summarize} role with any variable.",
        "i" = "Add the measure / category variables to summarize."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  r@items
}

#' The ordered hierarchy items for an occurrence output (1-2 levels, v1).
#'
#' Reads a dedicated `"hierarchy"` role slot -- NOT role_type-gated (a
#' hierarchy item is any classification variable, e.g. AEBODSYS/AEDECOD, so it
#' does not need a new `data_item@role_type` value). Order is the nesting
#' order: item 1 is the top level (SOC), item 2 (if present) the leaf (PT). v1
#' supports 1 or 2 levels only; 3+ aborts with a clear "not supported yet"
#' message (the underlying cards call is N-capable, but the display walk in
#' `render_display()` is built for <=2 levels).
#' @noRd
.hierarchy_items <- function(object) {
  r <- .find_role(object, "hierarchy")
  if (is.null(r) || length(r@items) == 0L) {
    cli::cli_abort(
      c(
        "Cannot build an ARD.",
        "x" = "The output has no {.val hierarchy} role with any variable.",
        "i" = "Add 1 or 2 ordered classification variables (e.g. SOC, PT)."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  if (length(r@items) > 2L) {
    cli::cli_abort(
      c(
        "Cannot build an ARD.",
        "x" = "The {.val hierarchy} role holds {length(r@items)} levels.",
        "i" = "3 or more hierarchy levels are not supported yet; use 1 or 2."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  r@items
}

#' The ordered `by` items for a summary/crosstab output: nested row-grouping
#' variables (Parameter, Visit, ...), or an empty list when the optional `by`
#' role is absent. Order is the nesting order (item 1 = outermost band). Capped
#' at 3 levels in v1 (the display walk + sort key are the only depth-bound
#' code); >3 aborts, mirroring the occurrence hierarchy cap.
#' @noRd
.by_items <- function(object) {
  r <- .find_role(object, "by")
  if (is.null(r) || length(r@items) == 0L) {
    return(list())
  }
  if (length(r@items) > 3L) {
    cli::cli_abort(
      c(
        "Cannot build an ARD.",
        "x" = "The {.val by} role holds {length(r@items)} levels.",
        "i" = "1 to 3 nested {.val by} levels are supported; use fewer."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  r@items
}

#' Drop any summarize item that is ALSO a `by` grouping variable -- it becomes a
#' `.by` split, and cards rejects a variable that is both a split and a
#' summarized column (the same reason `.drop_page_by_item` exists). Aborts if it
#' would leave no summarize block at all.
#' @noRd
.drop_by_items <- function(items, by_vars) {
  if (length(by_vars) == 0L) {
    return(items)
  }
  kept <- Filter(function(it) !(it@name %in% by_vars), items)
  if (length(kept) == 0L) {
    cli::cli_abort(
      c(
        "Cannot group by the only summarize variable.",
        "x" = "Every summarize item is also a {.val by} grouping variable.",
        "i" = "Add a summarize variable, or remove it from the {.val by} role."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  kept
}

#' The subject-level denominator dataset for an occurrence output.
#'
#' The occurrence incidence denominator is a SECOND, subject-level frame pulled
#' independently of `object@dataset` (the event-level frame). Resolution:
#'
#'   1. The bound analysis set's `dataset` (`resolve_population()`) when it
#'      names a REGISTERED dataset -- a defined set, or the legacy literal
#'      `options$population = "ADSL"`.
#'   2. When a population is bound but its dataset is not registered (an orphan
#'      set id -- e.g. a preset bound to "safety" on a project that never
#'      defined it), the study's subject-level dataset `theme$data$pop_dataset`,
#'      else the CDISC convention `ADSL`, whichever is registered first. This is
#'      the plan's "orphan -> fall back at render" hardening: a bound output
#'      degrades to an unfiltered denominator rather than aborting.
#'   3. Otherwise (nothing bound at all -- `pop$id` is `NA`) abort: an
#'      occurrence ARD has no valid incidence base.
#' @noRd
.resolve_pop_dataset <- function(con, pop, theme, call = rlang::caller_env()) {
  if (.usable(pop$dataset) && .entry_registered(con, pop$dataset)) {
    return(pop$dataset)
  }
  if (.usable(pop$id)) {
    for (cand in c(.theme_at(theme, "data.pop_dataset"), "ADSL")) {
      if (.usable(cand) && .entry_registered(con, cand)) {
        return(cand)
      }
    }
  }
  cli::cli_abort(
    c(
      "Cannot build an ARD.",
      "x" = "The output names no usable {.val population} dataset.",
      "i" = "Bind an analysis set, or set {.code options$population} to a registered subject-level dataset."
    ),
    class = "arpillar_error_input",
    call = call
  )
}

#' Is `name` a registered dataset in `library`? Non-aborting counterpart to
#' `.require_entry()`, for the population-dataset fallback probe.
#' @noRd
.entry_registered <- function(con, name, library = "WORK") {
  key <- .registry_key(library, as.character(name)[[1L]])
  !is.null(con@registry[[key]])
}

#' The subject-id column for an occurrence output; per-output override,
#' else the hardcoded CDISC default (`USUBJID` via `.cdisc()`).
#' @noRd
.subject_id_var <- function(object) {
  id <- object@options$subject_id
  if (is.null(id) || length(id) != 1L || is.na(id) || !nzchar(id)) {
    return(.cdisc("subject_id"))
  }
  id
}

#' First role whose slot matches any of `slots`, or NULL.
#' @noRd
.find_role <- function(object, slots) {
  for (r in object@roles) {
    if (r@slot %in% slots) {
      return(r)
    }
  }
  NULL
}

# ---- filtered pull --------------------------------------------------------

#' Pull only `columns` of `dataset`, scoped by a structured filter list.
#'
#' Reuses the slice-1b projection + the slice-1b `.filter_sql` compiler so the
#' population filter is pushed into DuckDB (no client-side subset). An empty or
#' all-dropped filter set pulls every row of the projection.
#' @noRd
.collect_filtered <- function(
  con,
  dataset,
  columns,
  filters,
  library = "WORK"
) {
  entry <- .require_entry(con, dataset, library)
  dbcon <- con@con
  qview <- DBI::dbQuoteIdentifier(dbcon, entry$view_name)
  select <- .projection_sql(
    dbcon,
    entry$view_name,
    columns,
    rlang::caller_env()
  )
  known <- DBI::dbGetQuery(
    dbcon,
    paste0("DESCRIBE SELECT * FROM ", qview)
  )$column_name
  where <- .filter_sql(filters %||% list(), known, dbcon)
  sql <- paste0("SELECT ", select, " FROM ", qview)
  if (nzchar(where)) {
    sql <- paste0(sql, " WHERE ", where)
  }
  DBI::dbGetQuery(dbcon, sql)
}

# `%||%` is imported package-wide from rlang (see arpillar-package.R).

# ---- guards ---------------------------------------------------------------

#' Abort unless `x` is an `object` with a bound dataset.
#' @noRd
.check_object <- function(x) {
  if (!S7::S7_inherits(x, object)) {
    cli::cli_abort(
      c(
        "{.arg object} must be an {.cls object}.",
        "x" = "You supplied {.obj_type_friendly {x}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  if (!nzchar(x@dataset)) {
    cli::cli_abort(
      c(
        "Cannot build an ARD.",
        "x" = "The {.cls object} names no {.arg dataset}.",
        "i" = "Bind the output to a registered dataset first."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  invisible(x)
}

#' Abort when a role names a column absent from the collected frame.
#'
#' The projection pull already rejects an unknown column, but a filter or role
#' item can name a column the projection did not request; this is the belt-and-
#' suspenders check that every role variable actually arrived.
#' @noRd
.require_present <- function(needed, present, dataset) {
  missing <- setdiff(needed, present)
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Cannot build an ARD.",
        "x" = "{cli::qty(missing)}Variable{?s} {.val {missing}} {?is/are} not in {.val {dataset}}.",
        "i" = "Check the role variable names against the dataset."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  invisible(needed)
}
