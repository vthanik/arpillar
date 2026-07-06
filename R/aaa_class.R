#' @importFrom S7 new_class new_property class_character class_integer class_list
NULL

# S7 document model for a clinical report.
#
# Topology: report -> page -> object -> role -> data_item. Roles-only; there is
# NO block class and NO roles/blocks duality (the hardening report flagged the
# dual representation as tech debt -- arpillar starts clean with roles as the
# sole child of an object).
#
# Every object names its bound source `dataset` so a serialized report is
# self-contained and can reopen-and-re-render without threading a dataset id as
# a call argument (hardening report section 3.1).
#
# All properties are immutable in the S7 sense -- a transform returns a NEW
# object via `S7::set_props()`, never `x@prop <- value`. Validators throw a
# classed `arpillar_error_input` condition (via `cli::cli_abort`) rather than
# returning a plain string, so callers can match the class.

# ---- data_item ------------------------------------------------------------

#' A single variable in an output role
#'
#' The leaf of the document tree. A `data_item` binds one dataset variable
#' (`name`) to a display `label`, a `role_type` that gates which role slots the
#' variable is eligible for, and an optional `format` list carrying per-item
#' rendering hints (e.g. a named decimals vector).
#'
#' @param name *Source variable name.* `<character(1)>: required`. The column
#'   as it appears in the bound dataset (e.g. `"AGE"`, `"TRT01P"`).
#' @param label *Display label.* `<character(1)>: default ""`. Human-readable
#'   text shown in the rendered output; empty falls back to `name` downstream.
#' @param role_type *Eligibility type.* `<character(1)>: default "category"`.
#'   One of `"measure"`, `"category"`, `"date"`. Gates which role slots accept
#'   the item (a Treatment-arm slot will not offer a `"measure"`).
#' @param format *Rendering hints.* `<list>: default list()`. Free-form named
#'   list; may hold named atomic vectors (e.g. `c(mean = 1, sd = 2)`) whose
#'   names survive JSON round-trip via the shared value codec.
#' @param levels *Category level metadata.* `<list>: default list()`. Zero or
#'   more per-level records `list(value =, display =, include =, expected =)`;
#'   list order is the display order. `value` `<character(1)>` is required;
#'   `display` `<character(1) | NULL>` relabels the level on paper;
#'   `include = FALSE` drops the level from the display; `expected = TRUE`
#'   renders it as a zero row even when the data never observes it. An empty
#'   list means engine order, every observed level, verbatim labels -- the
#'   pre-levels behavior, byte-identical.
#'
#' @return *`data_item` S7 object.*
#' @export
data_item <- S7::new_class(
  "data_item",
  package = "arpillar",
  properties = list(
    name = S7::new_property(S7::class_character, default = NULL),
    label = S7::new_property(S7::class_character, default = ""),
    role_type = S7::new_property(S7::class_character, default = "category"),
    format = S7::new_property(S7::class_list, default = quote(list())),
    levels = S7::new_property(S7::class_list, default = quote(list()))
  ),
  validator = function(self) {
    .check_scalar_chr(self@name, "name")
    .check_scalar_chr(self@label, "label")
    .check_scalar_chr(self@role_type, "role_type")
    if (!self@role_type %in% c("measure", "category", "date")) {
      cli::cli_abort(
        c(
          "Invalid {.arg role_type} on a {.cls data_item}.",
          "x" = "Got {.val {self@role_type}}.",
          "i" = "Use one of {.val measure}, {.val category}, or {.val date}."
        ),
        class = "arpillar_error_input",
        call = rlang::caller_env()
      )
    }
    for (m in self@levels) {
      v <- if (is.list(m)) m$value else NULL
      ok <- is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)
      if (!ok) {
        cli::cli_abort(
          c(
            "Invalid {.arg levels} entry on a {.cls data_item}.",
            "x" = "Every entry must be a list carrying a non-empty {.field value} string.",
            "i" = "Shape: list(value =, display =, include =, expected =)."
          ),
          class = "arpillar_error_input",
          call = rlang::caller_env()
        )
      }
    }
    NULL
  }
)

# ---- role -----------------------------------------------------------------

#' An ordered group of variables filling one slot of an output
#'
#' A `role` binds a named `slot` (e.g. `"treatment"`, `"summarize"`,
#' `"population"`, `"hierarchy"`) to an ordered list of `data_item`s. The order
#' of `items` is meaningful -- it is the display / nesting order the renderer
#' honors.
#'
#' @param slot *Slot name.* `<character(1)>: required`. The template role slot
#'   this group fills.
#' @param items *Ordered variables.* `<list of data_item>: default list()`.
#'   Every element must be a `data_item`; order is preserved end to end.
#'
#' @return *`role` S7 object.*
#' @export
role <- S7::new_class(
  "role",
  package = "arpillar",
  properties = list(
    slot = S7::new_property(S7::class_character, default = NULL),
    items = S7::new_property(S7::class_list, default = quote(list()))
  ),
  validator = function(self) {
    .check_scalar_chr(self@slot, "slot")
    .check_list_of(self@items, data_item, "items", "data_item")
    NULL
  }
)

# ---- object ---------------------------------------------------------------

#' One TLF output on a page
#'
#' The unit a user fills: a table, listing, or figure. It names its `type` (the
#' output template id, e.g. `"demographics"`, `"ae_summary"`, `"listing"`,
#' `"km"`) and -- critically -- its bound source `dataset`, so the serialized
#' report re-renders without an external dataset id. Configuration is carried by
#' an ordered list of `roles` plus free-form `filters`, `options`, and
#' `footnotes`.
#'
#' @param id *Stable identifier.* `<character(1)>: required`. Unique within the
#'   report; the selection / outline pointer targets it.
#' @param type *Output template id.* `<character(1)>: required`. Selects the
#'   render leg and the role slots the output exposes.
#' @param title *Output title.* `<character(1)>: default ""`.
#' @param dataset *Bound source dataset id.* `<character(1)>: default ""`. The
#'   dataset the output reads. This is the key hardening fix -- every object
#'   names its dataset so a saved report is self-contained.
#' @param roles *Configured role slots.* `<list of role>: default list()`.
#' @param filters *Population / subset filters.* `<list>: default list()`.
#' @param options *Typed rendering options.* `<list>: default list()`. May hold
#'   named atomic vectors; names survive round-trip via the shared value codec.
#' @param footnotes *Footnote lines.* `<character>: default character(0)`.
#' @param meta *Audit-trail block.* `<list>: default list()`. Free-form named
#'   list stamped by the workspace layer (arframe) with `created_at`,
#'   `created_by`, `modified_at`, `modified_by`, and an optional
#'   `reviewed = list(by, at, notes)`. Timestamps are ISO 8601 strings.
#'   An empty list means "no audit trail yet" (the byte-identical
#'   pre-meta behavior). Round-trips through JSON via the shared value
#'   codec.
#'
#' @return *`object` S7 object.*
#' @export
object <- S7::new_class(
  "object",
  package = "arpillar",
  properties = list(
    id = S7::new_property(S7::class_character, default = NULL),
    type = S7::new_property(S7::class_character, default = NULL),
    title = S7::new_property(S7::class_character, default = ""),
    dataset = S7::new_property(S7::class_character, default = ""),
    roles = S7::new_property(S7::class_list, default = quote(list())),
    filters = S7::new_property(S7::class_list, default = quote(list())),
    options = S7::new_property(S7::class_list, default = quote(list())),
    footnotes = S7::new_property(
      S7::class_character,
      default = quote(character(0))
    ),
    meta = S7::new_property(S7::class_list, default = quote(list()))
  ),
  validator = function(self) {
    .check_scalar_chr(self@id, "id")
    .check_scalar_chr(self@type, "type")
    .check_scalar_chr(self@title, "title")
    .check_scalar_chr(self@dataset, "dataset")
    .check_list_of(self@roles, role, "roles", "role")
    NULL
  }
)

# ---- page -----------------------------------------------------------------

#' A page holding an ordered set of outputs
#'
#' The middle level inserted between `report` and `object` (the hardening report
#' called out that a page level did not exist in the predecessor model). A page
#' groups many `objects`; the order of `objects` is the display order.
#'
#' @param id *Stable identifier.* `<character(1)>: required`.
#' @param name *Page name.* `<character(1)>: default ""`.
#' @param objects *Ordered outputs.* `<list of object>: default list()`.
#'
#' @return *`page` S7 object.*
#' @export
page <- S7::new_class(
  "page",
  package = "arpillar",
  properties = list(
    id = S7::new_property(S7::class_character, default = NULL),
    name = S7::new_property(S7::class_character, default = ""),
    objects = S7::new_property(S7::class_list, default = quote(list()))
  ),
  validator = function(self) {
    .check_scalar_chr(self@id, "id")
    .check_scalar_chr(self@name, "name")
    .check_list_of(self@objects, object, "objects", "object")
    NULL
  }
)

# ---- report ---------------------------------------------------------------

#' The whole deliverable -- an ordered set of pages
#'
#' The root of the document tree. A report is a project holding many pages, each
#' holding many outputs; the whole set travels together as one JSON project. It
#' carries the `schema_version` used to gate deserialization and run migrators.
#'
#' @param id *Stable identifier.* `<character(1)>: required`.
#' @param name *Report name.* `<character(1)>: default ""`.
#' @param schema_version *Serialization schema version.* `<integer(1)>: default
#'   1L`. Stamped into the JSON; deserialization rejects an out-of-range value.
#' @param pages *Ordered pages.* `<list of page>: default list()`.
#' @param theme *Theme settings.* `<list>: default list()`.
#' @param meta *Audit-trail block.* `<list>: default list()`. Same shape as
#'   `object@meta`; see [object()] for the fields.
#'
#' @return *`report` S7 object.*
#' @export
report <- S7::new_class(
  "report",
  package = "arpillar",
  properties = list(
    id = S7::new_property(S7::class_character, default = NULL),
    name = S7::new_property(S7::class_character, default = ""),
    schema_version = S7::new_property(
      S7::class_integer,
      default = quote(.SCHEMA_VERSION)
    ),
    pages = S7::new_property(S7::class_list, default = quote(list())),
    theme = S7::new_property(S7::class_list, default = quote(list())),
    meta = S7::new_property(S7::class_list, default = quote(list()))
  ),
  validator = function(self) {
    .check_scalar_chr(self@id, "id")
    .check_scalar_chr(self@name, "name")
    if (length(self@schema_version) != 1L || anyNA(self@schema_version)) {
      cli::cli_abort(
        c(
          "Invalid {.arg schema_version} on a {.cls report}.",
          "x" = "It must be a single non-missing integer."
        ),
        class = "arpillar_error_input",
        call = rlang::caller_env()
      )
    }
    .check_list_of(self@pages, page, "pages", "page")
    # Theme conformance: unknown blocks / unknown per-block keys abort
    # loudly. See `theme.R` -> `.validate_theme()`. Wired here so every
    # `report()` construction AND every `S7::set_props(report, theme =)`
    # pass through the same gate -- the design fix for Stage 0's root
    # cause (validator existed but was never called).
    .validate_theme(self@theme, call = rlang::caller_env())
    NULL
  }
)

# ---- shared validator helpers ---------------------------------------------

#' Abort unless `x` is a length-1 non-NA character
#' @noRd
.check_scalar_chr <- function(x, arg) {
  if (!is.character(x) || length(x) != 1L || anyNA(x)) {
    cli::cli_abort(
      c(
        "Invalid {.arg {arg}}.",
        "x" = "It must be a single non-missing string."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  invisible(x)
}

#' Abort unless every element of `x` is an S7 object of `cls`
#'
#' `cls` is the S7 class generator; `cls_name` its printable name for the
#' message.
#' @noRd
.check_list_of <- function(x, cls, arg, cls_name) {
  ok <- vapply(x, function(el) S7::S7_inherits(el, cls), logical(1))
  if (!all(ok)) {
    bad <- which(!ok)
    cli::cli_abort(
      c(
        "Every element of {.arg {arg}} must be a {.cls {cls_name}}.",
        "x" = "{cli::qty(bad)}Element{?s} {.val {bad}} {?is/are} not."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  invisible(x)
}
