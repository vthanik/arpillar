# The declarative output-template registry.
#
# Templates are the single contract three UI surfaces share: the Outputs rail
# (what can be added), the Roles pane (which slots exist and what they accept),
# and the Options pane (which knobs exist, their kinds and defaults). The slot
# names and option keys are pinned to what the render legs actually extract --
# they are the render contract, not a UI convenience.

.SLOT <- function(slot, label, accepts, min = 1L, max = 1L) {
  list(slot = slot, label = label, accepts = accepts, min = min, max = max)
}

.TEMPLATES <- list(
  demographics = list(
    id = "demographics",
    label = "Demographics Summary",
    kind = "table",
    type = "summary",
    description = "Descriptive statistics and counts by treatment arm.",
    slots = list(
      .SLOT("treatment", "Treatment arms", "category"),
      .SLOT("summarize", "Summarize", c("measure", "category"), 1L, Inf)
    ),
    title = "Demographics and Baseline Characteristics",
    footnotes = "Safety Population."
  ),
  crosstab = list(
    id = "crosstab",
    label = "Categorical Crosstab",
    kind = "table",
    type = "crosstab",
    description = "Counts and percentages of categories by treatment arm.",
    slots = list(
      .SLOT("treatment", "Treatment arms", "category"),
      .SLOT("summarize", "Tabulate", "category", 1L, Inf)
    ),
    title = "Summary of Categorical Variables",
    footnotes = "Safety Population."
  ),
  mean_line = list(
    id = "mean_line",
    label = "Mean Over Time",
    kind = "figure",
    type = "line",
    description = "Mean with interval by visit and treatment arm.",
    slots = list(
      .SLOT("x", "X axis (visit)", c("category", "date")),
      .SLOT("y", "Analysis value", "measure"),
      .SLOT("group", "Treatment arms", "category")
    ),
    title = "Mean Over Time",
    footnotes = character(0)
  ),
  box = list(
    id = "box",
    label = "Box Plot",
    kind = "figure",
    type = "box",
    description = "Distribution of a measure by group and treatment arm.",
    slots = list(
      .SLOT("x", "X axis", c("category", "date")),
      .SLOT("y", "Analysis value", "measure"),
      .SLOT("group", "Treatment arms", "category")
    ),
    title = "Distribution by Treatment",
    footnotes = character(0)
  ),
  km = list(
    id = "km",
    label = "Kaplan-Meier",
    kind = "figure",
    type = "km",
    description = "Survival curve with at-risk table by treatment arm.",
    slots = list(
      .SLOT("time", "Time to event", "measure"),
      .SLOT("censor", "Censor flag", c("measure", "category")),
      .SLOT("group", "Treatment arms", "category")
    ),
    title = "Kaplan-Meier Estimate",
    footnotes = character(0)
  ),
  occurrence = list(
    id = "occurrence",
    label = "Adverse Event Incidence",
    kind = "table",
    type = "occurrence",
    description = "Subject-level AE incidence by SOC/PT hierarchy and treatment arm.",
    slots = list(
      .SLOT("treatment", "Treatment arms", "category"),
      .SLOT("hierarchy", "Hierarchy (SOC > PT)", "category", 1L, 2L)
    ),
    title = "Adverse Events by System Organ Class and Preferred Term",
    footnotes = "Safety Population."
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

.OPTION_SCHEMA <- list(
  summary = list(.OPT("decimals", "Decimal places", "int", 1L)),
  crosstab = list(.OPT("decimals", "Decimal places", "int", 1L)),
  line = list(
    .OPT("error_type", "Interval", "choice", "ci", c("ci", "se", "sd")),
    .OPT("ci_level", "Confidence level", "choice", 0.95, c(0.9, 0.95, 0.99)),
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
    .OPT("hier_sort", "Sort order", "choice", "freq", c("freq", "alpha"))
  )
)

# ---- templates / template --------------------------------------------------

#' List every registered output template
#'
#' Returns the full v1 template registry: one entry per output an "Add output"
#' rail can offer, keyed by its `id`. Each entry is a plain list describing the
#' output's `kind` (table or figure), the `type` its render leg dispatches on,
#' and the ordered `slots` a Roles pane must collect before the output can
#' build. Static and side-effect free -- no catalog, no database.
#'
#' @return *`<list>`.* Named by template `id`, in registry order
#'   (`"demographics"`, `"crosstab"`, `"mean_line"`, `"box"`, `"km"`). Each
#'   element has the shape documented at [template()].
#'
#' @examples
#' # ---- Example 1: list every template's id and kind ----
#' #
#' # The Outputs rail groups on `kind` ("table" vs "figure") and labels each
#' # entry with `label`.
#' tp <- templates()
#' data.frame(
#'   id = vapply(tp, `[[`, "", "id"),
#'   kind = vapply(tp, `[[`, "", "kind"),
#'   label = vapply(tp, `[[`, "", "label")
#' )
#'
#' # ---- Example 2: how many role slots each template needs ----
#' #
#' # A table template (demographics) and a figure template (km) both surface a
#' # `slots` list; counting them sizes the Roles pane before any single
#' # template is opened.
#' vapply(tp, function(t) length(t$slots), integer(1))
#'
#' @seealso [template()] to fetch a single template by id; [option_schema()]
#'   for a template's option knobs; [build_ard()] for the render leg the
#'   `summarize`/`treatment` slots feed.
#' @export
templates <- function() {
  .TEMPLATES
}

#' Look up one output template by id
#'
#' Fetches a single entry from the [templates()] registry: the template's
#' display metadata (`label`, `description`, default `title`/`footnotes`) and
#' its ordered `slots`, each naming the exact role-slot string the render leg
#' extracts (e.g. `"treatment"`, `"summarize"`, `"x"`, `"y"`, `"group"`,
#' `"time"`, `"censor"`). A Roles pane builds its inputs directly off
#' `slots` -- the slot names here ARE the contract, not a UI convenience.
#'
#' @param id *Template identifier.* `<character(1)>: required`. One of
#'   `names(templates())`, e.g. `"demographics"` or `"km"`.
#'
#'   **Restriction:** an unknown `id` aborts with class
#'   `arpillar_error_input`; it never returns `NULL`.
#'
#' @return *`<list>`.* One template: `id`, `label`, `kind`
#'   (`"table"`/`"figure"`), `type`, `description`, `slots` (a list of
#'   `list(slot, label, accepts, min, max)`), `title`, `footnotes`.
#'
#' @examples
#' # ---- Example 1: the slots a Demographics table needs ----
#' #
#' # `slot` is the exact role-slot string `build_ard()` reads; `accepts` limits
#' # what kind of `data_item` a Roles pane may drop into that slot.
#' demo <- template("demographics")
#' data.frame(
#'   slot = vapply(demo$slots, `[[`, "", "slot"),
#'   min = vapply(demo$slots, `[[`, 0L, "min"),
#'   max = vapply(demo$slots, function(s) as.character(s$max), "")
#' )
#'
#' # ---- Example 2: an unknown id aborts instead of returning NULL ----
#' #
#' # A typo'd id is a caller bug, not a "not found -> NULL" case, so a Roles
#' # pane never silently renders zero slots.
#' tryCatch(
#'   template("waterfall"),
#'   arpillar_error_input = function(e) conditionMessage(e)
#' )
#'
#' @seealso [templates()] for the full registry; [option_schema()] for the
#'   template's option knobs; [build_ard()] which consumes the `treatment` /
#'   `summarize` slots this returns.
#' @export
template <- function(id) {
  .check_scalar_chr(id, "id")
  t <- .TEMPLATES[[id]]
  if (is.null(t)) {
    cli::cli_abort(
      c(
        "Unknown output template.",
        "x" = "No template is named {.val {id}}.",
        "i" = "Available: {.val {names(.TEMPLATES)}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  t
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
#'   `"summary"`, `"crosstab"`, `"line"`, `"box"`, `"km"` (a template's `type`
#'   field, see [template()]).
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
#' @seealso [template()] for the output the options belong to; [render_rtf()],
#'   [render_ggplot()] for the render legs these keys feed.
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
