# The declarative generator + option-schema registry.
#
# A generator is a reusable engine macro: one row per `object@type` a render
# leg dispatches on. Generators are the single contract three UI surfaces
# share: the Outputs rail (what render types exist), the Roles pane (which
# slots exist and what they accept), and the Options pane (which knobs exist,
# their kinds and defaults). The slot names and option keys are pinned to
# what the render legs actually extract -- they are the render contract, not
# a UI convenience. Named starting configs built ON TOP of a generator live
# in `presets()` (see fct_presets.R); generators alone never carry variable
# names, filters, or a TLF number.

.SLOT <- function(slot, label, accepts, min = 1L, max = 1L) {
  list(slot = slot, label = label, accepts = accepts, min = min, max = max)
}

.GENERATORS <- list(
  summary = list(
    id = "summary",
    label = "Summary Statistics",
    kind = "table",
    description = "Descriptive statistics and counts by treatment arm.",
    slots = list(
      .SLOT("treatment", "Treatment arms", "category"),
      .SLOT("summarize", "Summarize", c("measure", "category"), 1L, Inf),
      .SLOT("by", "Group rows by (nested)", c("category", "date"), 0L, 3L)
    )
  ),
  crosstab = list(
    id = "crosstab",
    label = "Categorical Crosstab",
    kind = "table",
    description = "Counts and percentages of categories by treatment arm.",
    slots = list(
      .SLOT("treatment", "Treatment arms", "category"),
      .SLOT("summarize", "Tabulate", "category", 1L, Inf),
      .SLOT("by", "Group rows by (nested)", c("category", "date"), 0L, 3L)
    )
  ),
  occurrence = list(
    id = "occurrence",
    label = "Adverse Event Incidence",
    kind = "table",
    description = "Subject-level AE incidence by SOC/PT hierarchy and treatment arm.",
    slots = list(
      .SLOT("treatment", "Treatment arms", "category"),
      .SLOT("hierarchy", "Hierarchy (SOC > PT)", "category", 1L, Inf)
    )
  ),
  km = list(
    id = "km",
    label = "Kaplan-Meier",
    kind = "figure",
    description = "Survival curve with at-risk table by treatment arm.",
    slots = list(
      .SLOT("time", "Time to event", "measure"),
      .SLOT("censor", "Censor flag", c("measure", "category")),
      .SLOT("group", "Treatment arms", "category")
    )
  ),
  line = list(
    id = "line",
    label = "Mean Over Time",
    kind = "figure",
    description = "Mean with interval by visit and treatment arm.",
    slots = list(
      .SLOT("x", "X axis (visit)", c("category", "date")),
      .SLOT("y", "Analysis value", "measure"),
      .SLOT("group", "Treatment arms", "category")
    )
  ),
  box = list(
    id = "box",
    label = "Box Plot",
    kind = "figure",
    description = "Distribution of a measure by group and treatment arm.",
    slots = list(
      .SLOT("x", "X axis", c("category", "date")),
      .SLOT("y", "Analysis value", "measure"),
      .SLOT("group", "Treatment arms", "category")
    )
  )
)

.OPT <- function(key, label, kind, default, choices = NULL) {
  list(
    key = key,
    label = label,
    kind = kind,
    default = default,
    choices = choices
  )
}

# The per-output estimand toggle (⑩). "auto" defers to the bound analysis set's
# basis, then the generator convention (see `.estimand_mode()` in
# fct_render_ard.R); "actual"/"planned" force the estimand for this one output.
# Shared by every arm-based TABLE generator; figures resolve arms separately.
.ARM_MODE_OPT <- .OPT(
  "arm_mode",
  "Treatment",
  "choice",
  "auto",
  c("auto", "actual", "planned")
)

# Statistics layout (⑥): "rows" (default) stacks each measure's stats as row
# blocks (today's shape -> byte-identical when unset). "columns" pivots each
# measure into a spanned column GROUP (Value | Percent Change ...) with its
# stats as columns and treatment arms as the outer spanner tier.
.STAT_LAYOUT_OPT <- .OPT(
  "stat_layout",
  "Statistics layout",
  "choice",
  "rows",
  c("rows", "columns")
)

.OPTION_SCHEMA <- list(
  summary = list(
    .OPT("decimals", "Decimal places", "int", 1L),
    .OPT(
      "stats",
      "Statistics",
      "levels",
      c("n", "Mean (SD)", "Median", "Q1, Q3", "Min, Max"),
      c("n", "Mean (SD)", "Median", "Q1, Q3", "Min, Max")
    ),
    .STAT_LAYOUT_OPT,
    .ARM_MODE_OPT
  ),
  crosstab = list(
    .OPT("decimals", "Decimal places", "int", 1L),
    .ARM_MODE_OPT
  ),
  line = list(
    .OPT("error_type", "Interval", "choice", "ci", c("ci", "se", "sd")),
    .OPT("ci_level", "Confidence level", "choice", 0.95, c(0.9, 0.95)),
    .OPT(
      "legend_position",
      "Legend",
      "choice",
      "bottom",
      c("bottom", "right", "top", "left", "none")
    ),
    .OPT(
      "palette",
      "Palette",
      "choice",
      "Set2",
      c("Set2", "Set1", "Dark2", "Paired")
    ),
    .OPT("x_order", "X level order", "levels", NULL),
    .OPT("x_label", "X axis label", "text", NULL),
    .OPT("y_label", "Y axis label", "text", NULL)
  ),
  box = list(
    .OPT("mean_diamond", "Mark means", "flag", FALSE),
    .OPT(
      "legend_position",
      "Legend",
      "choice",
      "bottom",
      c("bottom", "right", "top", "left", "none")
    ),
    .OPT(
      "palette",
      "Palette",
      "choice",
      "Set2",
      c("Set2", "Set1", "Dark2", "Paired")
    ),
    .OPT("x_order", "X level order", "levels", NULL),
    .OPT("x_label", "X axis label", "text", NULL),
    .OPT("y_label", "Y axis label", "text", NULL)
  ),
  km = list(
    .OPT("event_value", "Event value of censor", "int", 0),
    .OPT("ci", "Confidence band", "flag", FALSE),
    .OPT("risk_table", "At-risk table", "flag", TRUE),
    .OPT("censor_marks", "Censor marks", "flag", TRUE),
    .OPT(
      "legend_position",
      "Legend",
      "choice",
      "bottom",
      c("bottom", "right", "top", "left", "none")
    ),
    .OPT(
      "palette",
      "Palette",
      "choice",
      "Set2",
      c("Set2", "Set1", "Dark2", "Paired")
    ),
    .OPT("x_label", "X axis label", "text", NULL),
    .OPT("y_label", "Y axis label", "text", NULL),
    .OPT("time_breaks", "At-risk timepoints", "numvec", NULL)
  ),
  occurrence = list(
    .OPT("population", "Population dataset", "text", NULL),
    .OPT("hier_sort", "Sort order", "choice", "freq", c("freq", "alpha")),
    # The "Subjects with any adverse event" overall row (distinct subjects with
    # >=1 event per arm), ON by default -- a standard AE-table row. The wording
    # varies by sponsor, so the label is editable.
    .OPT("overall_row", "Any-event row", "flag", TRUE),
    .OPT(
      "overall_label",
      "Any-event label",
      "text",
      "Subjects with any adverse event"
    ),
    .ARM_MODE_OPT
  )
)

# Universal layout / page-chrome option keys, valid for every TABLE type (the
# figure legs ignore them). Distinct from `.OPTION_SCHEMA`: those are
# per-generator statistical knobs; these are object-level presentation knobs
# `render_spec()` consumes directly. Every default mirrors the 'tabular'
# factory preset (letter landscape, 1in margins, 10pt mono, content width),
# so an object with none of these set renders byte-identically to the
# pre-layout engine -- the golden gate for the whole schema.
.LAYOUT_SCHEMA <- list(
  .OPT("titles", "Additional title lines", "lines", NULL),
  .OPT("header_n", "Header N template", "text", NULL),
  # HEAVY: the pooled Total arm changes the ARD, not just the display --
  # the app's cache key includes it (conditionally) and Run re-collects.
  .OPT("total", "Total column", "flag", FALSE),
  .OPT(
    "orientation",
    "Orientation",
    "choice",
    "landscape",
    c("landscape", "portrait")
  ),
  .OPT("paper", "Paper", "choice", "letter", c("letter", "a4")),
  .OPT("margins", "Margins (in)", "numvec", NULL),
  .OPT("font_family", "Font", "choice", "mono", c("mono", "sans", "serif")),
  .OPT("font_size", "Font size", "int", 10L),
  .OPT(
    "width_mode",
    "Width mode",
    "choice",
    "content",
    c("content", "window", "fixed")
  ),
  .OPT("pagehead", "Running header", "band", NULL),
  .OPT("pagefoot", "Running footer", "band", NULL),
  # list of list(label =, cols =) records; unset = NO band (2026-07-04:
  # a spanning header exists only when the spec asks for one).
  .OPT("spans", "Spanning header", "spans", NULL),
  # Blank spacer row between variable/SOC blocks -- the canonical TLF
  # look, ON by default (2026-07-04).
  .OPT("group_skip", "Blank row between blocks", "flag", TRUE),
  # Header text over the stub (row-label) column; blank = none.
  .OPT("stub_label", "Stub column header", "text", NULL),
  # HEAVY: page_by re-groups the ARD (one table page per level). page_n
  # "headers" recomputes each arm's (N=) per page; "banner" is deferred.
  .OPT("page_by", "Page by", "text", NULL),
  .OPT("page_n", "Per-page N", "choice", "off", c("off", "headers")),
  .OPT("page_banner", "Banner label", "text", NULL),
  .OPT("panels", "Panels (column groups)", "int", 1L)
)

# ---- generators / generator -------------------------------------------------

#' List every registered output generator
#'
#' Returns the full v1 generator registry: one entry per engine macro an
#' "Add output" rail can offer, keyed by the exact `type` string its render
#' leg dispatches on (`object@type`). Each entry is a plain list describing
#' the output's `kind` (table or figure) and the ordered `slots` a Roles pane
#' must collect before the output can build. Static and side-effect free --
#' no catalog, no database. A generator never carries variable names, a
#' title, or a TLF number; those live in a [presets()] entry built on top of
#' a generator.
#'
#' @return *`<list>`.* Named by generator `id` (= `type`), in registry order
#'   (`"summary"`, `"crosstab"`, `"occurrence"`, `"km"`, `"line"`, `"box"`).
#'   Each element has the shape documented at [generator()].
#'
#' @examples
#' # ---- Example 1: list every generator's id and kind ----
#' #
#' # The Outputs rail groups on `kind` ("table" vs "figure") and labels each
#' # entry with `label`.
#' gs <- generators()
#' data.frame(
#'   id = vapply(gs, `[[`, "", "id"),
#'   kind = vapply(gs, `[[`, "", "kind"),
#'   label = vapply(gs, `[[`, "", "label")
#' )
#'
#' # ---- Example 2: how many role slots each generator needs ----
#' #
#' # A table generator (summary) and a figure generator (km) both surface a
#' # `slots` list; counting them sizes the Roles pane before any single
#' # generator is opened.
#' vapply(gs, function(g) length(g$slots), integer(1))
#'
#' @seealso
#' **Single lookup:** [generator()] to fetch one generator by id.
#'
#' **Starting configs:** [presets()], [preset()] for named configs built on
#' top of a generator (variable prefill, title, TLF number).
#'
#' **Downstream:** [option_schema()] for a generator's option knobs;
#' [build_ard()] for the render leg the `summarize`/`treatment` slots feed.
#' @export
generators <- function() {
  .GENERATORS
}

#' Look up one output generator by id
#'
#' Fetches a single entry from the [generators()] registry: the generator's
#' display metadata (`label`, `description`) and its ordered `slots`, each
#' naming the exact role-slot string the render leg extracts (e.g.
#' `"treatment"`, `"summarize"`, `"hierarchy"`, `"x"`, `"y"`, `"group"`,
#' `"time"`, `"censor"`). A Roles pane builds its inputs directly off
#' `slots` -- the slot names here ARE the contract, not a UI convenience.
#'
#' @param id *Generator identifier.* `<character(1)>: required`. One of
#'   `names(generators())`, e.g. `"summary"` or `"km"` -- the exact
#'   `object@type` string the render leg dispatches on.
#'
#'   **Restriction:** an unknown `id` aborts with class
#'   `arpillar_error_input`; it never returns `NULL`.
#'
#' @return *`<list>`.* One generator: `id`, `label`, `kind`
#'   (`"table"`/`"figure"`), `description`, `slots` (a list of
#'   `list(slot, label, accepts, min, max)`).
#'
#' @examples
#' # ---- Example 1: the slots a Summary Statistics table needs ----
#' #
#' # `slot` is the exact role-slot string `build_ard()` reads; `accepts`
#' # limits what kind of `data_item` a Roles pane may drop into that slot.
#' summ <- generator("summary")
#' data.frame(
#'   slot = vapply(summ$slots, `[[`, "", "slot"),
#'   min = vapply(summ$slots, `[[`, 0L, "min"),
#'   max = vapply(summ$slots, function(s) as.character(s$max), "")
#' )
#'
#' # ---- Example 2: an unknown id aborts instead of returning NULL ----
#' #
#' # A typo'd id is a caller bug, not a "not found -> NULL" case, so a Roles
#' # pane never silently renders zero slots.
#' tryCatch(
#'   generator("waterfall"),
#'   arpillar_error_input = function(e) conditionMessage(e)
#' )
#'
#' @seealso
#' **Registry:** [generators()] for the full registry.
#'
#' **Starting configs:** [preset()] for a named config built on this
#' generator.
#'
#' **Downstream:** [option_schema()] for the generator's option knobs;
#' [build_ard()] which consumes the `treatment` / `summarize` slots this
#' returns.
#' @export
generator <- function(id) {
  .check_scalar_chr(id, "id")
  g <- .GENERATORS[[id]]
  if (is.null(g)) {
    cli::cli_abort(
      c(
        "Unknown output generator.",
        "x" = "No generator is named {.val {id}}.",
        "i" = "Available: {.val {names(.GENERATORS)}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  g
}

# ---- option_schema ----------------------------------------------------------

#' The option knobs a renderable type exposes
#'
#' Returns the declarative option schema for one render `type` (e.g.
#' `"line"`, `"km"`): one row per option key the corresponding render leg
#' actually reads off `object@options`, its input `kind` for an Options pane
#' widget, and its engine-matching default. This is the single source an
#' Options pane builds its form from -- every key, kind, and default here is
#' pinned to the render leg's own default, never guessed.
#'
#' @param type *Render type.* `<character(1)>: required`. One of
#'   `"summary"`, `"crosstab"`, `"occurrence"`, `"line"`, `"box"`, `"km"` (a
#'   generator's `id`, see [generator()]).
#'
#'   **Restriction:** a type with no options schema (not renderable, or not
#'   yet wired) aborts with class `arpillar_error_input`.
#'
#' @return *`<data.frame>`.* One row per option: `key <chr>`, `label <chr>`,
#'   `kind <chr>` (one of `"int"`, `"choice"`, `"flag"`, `"text"`, `"levels"`,
#'   `"numvec"`), `default` (a list-column, so a `NULL` default survives),
#'   `choices` (a list-column; `NULL` when the option is not a fixed-choice
#'   kind).
#'
#' @examples
#' # ---- Example 1: the option form for a Kaplan-Meier figure ----
#' #
#' # `kind` tells an Options pane which widget to render; `default` (a
#' # list-column) carries each option's engine-matching starting value.
#' km <- option_schema("km")
#' data.frame(
#'   key = km$key,
#'   kind = km$kind,
#'   default = vapply(
#'     km$default,
#'     function(x) if (is.null(x)) NA_character_ else format(x),
#'     ""
#'   )
#' )
#'
#' # ---- Example 2: a fixed-choice option exposes its allowed values ----
#' #
#' # `choices` is `NULL` for most kinds; a `"choice"` kind lists the picker's
#' # allowed values in the `choices` list-column.
#' line <- option_schema("line")
#' line$choices[[match("palette", line$key)]]
#'
#' @seealso
#' **Output identity:** [generator()] for the output the options belong to.
#'
#' **Downstream:** [render_rtf()], [render_ggplot()] for the render legs
#' these keys feed.
#' @export
option_schema <- function(type) {
  .check_scalar_chr(type, "type")
  sch <- .OPTION_SCHEMA[[type]]
  if (is.null(sch)) {
    cli::cli_abort(
      c(
        "No option schema for this output type.",
        "x" = "Type {.val {type}} is not renderable.",
        "i" = "Renderable types: {.val {names(.OPTION_SCHEMA)}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  data.frame(
    key = vapply(sch, `[[`, "", "key"),
    label = vapply(sch, `[[`, "", "label"),
    kind = vapply(sch, `[[`, "", "kind"),
    default = I(lapply(sch, `[[`, "default")),
    choices = I(lapply(sch, `[[`, "choices")),
    stringsAsFactors = FALSE
  )
}

# ---- layout_schema ----------------------------------------------------------

#' The universal layout and page-chrome option knobs
#'
#' Returns the declarative schema for the layout options every TABLE render
#' leg reads off `object@options` -- extra title lines, the header N
#' template, page geometry (orientation, paper, margins, font, width mode),
#' and the running header/footer bands. These are object-level presentation
#' knobs shared by every table type, distinct from the per-generator
#' statistical knobs [option_schema()] declares. An Options pane renders its
#' layout sections directly off this schema, exactly as it renders the
#' generator section off [option_schema()].
#'
#' @details
#' **Defaults are the engine's own.** Every default here mirrors the
#' 'tabular' factory preset (letter landscape, 1 inch margins, 10 pt mono,
#' content-fit columns), so an object carrying none of these keys renders
#' byte-identically to one predating the schema.
#'
#' **Band shape.** The `"band"` kind (`pagehead` / `pagefoot`) stores
#' `list(left =, center =, right =)` character vectors -- one element per
#' band row. Strings may carry the backend-resolved `{page}` / `{npages}`
#' tokens; the render leg REJECTS the render-time `{datetime}` /
#' `{program}` tokens (they would break the byte-deterministic emit) -- a
#' caller stamps those as literals before rendering.
#'
#' @return *`<data.frame>`.* One row per option: `key <chr>`, `label <chr>`,
#'   `kind <chr>` (the [option_schema()] kinds plus `"lines"` -- a character
#'   vector -- and `"band"`), `default` (list-column), `choices`
#'   (list-column).
#'
#' @examples
#' # ---- Example 1: the layout form keys and kinds ----
#' #
#' # `kind` tells an Options pane which widget each layout knob needs; the
#' # geometry defaults mirror the 'tabular' factory preset.
#' ls <- layout_schema()
#' data.frame(key = ls$key, kind = ls$kind)
#'
#' # ---- Example 2: geometry defaults match the engine factory ----
#' #
#' # An object with no layout options renders under exactly these values, so
#' # a pane can show them as the resting state.
#' ls$default[[match("orientation", ls$key)]]
#'
#' @seealso
#' **Generator knobs:** [option_schema()] for the per-type statistical
#' options.
#'
#' **Consumer:** [render_spec()], which applies these to the 'tabular' spec.
#' @export
layout_schema <- function() {
  sch <- .LAYOUT_SCHEMA
  data.frame(
    key = vapply(sch, `[[`, "", "key"),
    label = vapply(sch, `[[`, "", "label"),
    kind = vapply(sch, `[[`, "", "kind"),
    default = I(lapply(sch, `[[`, "default")),
    choices = I(lapply(sch, `[[`, "choices")),
    stringsAsFactors = FALSE
  )
}
