# The single is-configured oracle.
#
# output_status()/validate_output() are the ONE place completeness is decided:
# the Outline status dots, the canvas ghost-vs-render switch, the commit gates,
# and the Review rail all read this pair. The slot requirements MIRROR what the
# render legs extract (fct_render_ard.R .arm_var/.summarize_items,
# fct_render_ggplot.R .figure_roles, fct_render_km.R .km_roles) -- the oracle
# test pins that equivalence so the two can never drift.

.SLOT_REQS <- list(
  summary = list(
    list(
      id = "roles-treatment",
      slots = c("treatment", "group"),
      n = 1L,
      what = "a treatment variable"
    ),
    list(
      id = "roles-summarize",
      slots = c("summarize", "row"),
      n = NA_integer_,
      what = "at least one variable to summarize"
    )
  ),
  crosstab = list(
    list(
      id = "roles-treatment",
      slots = c("treatment", "group"),
      n = 1L,
      what = "a treatment variable"
    ),
    list(
      id = "roles-summarize",
      slots = c("summarize", "row"),
      n = NA_integer_,
      what = "at least one category variable to tabulate"
    )
  ),
  line = list(
    list(id = "roles-x", slots = "x", n = 1L, what = "an x-axis variable"),
    list(id = "roles-y", slots = "y", n = 1L, what = "an analysis variable"),
    list(
      id = "roles-group",
      slots = c("group", "treatment"),
      n = 1L,
      what = "a treatment variable"
    )
  ),
  box = list(
    list(id = "roles-x", slots = "x", n = 1L, what = "an x-axis variable"),
    list(id = "roles-y", slots = "y", n = 1L, what = "an analysis variable"),
    list(
      id = "roles-group",
      slots = c("group", "treatment"),
      n = 1L,
      what = "a treatment variable"
    )
  ),
  km = list(
    list(id = "roles-time", slots = "time", n = 1L, what = "a time variable"),
    list(
      id = "roles-censor",
      slots = "censor",
      n = 1L,
      what = "a censor variable"
    ),
    list(
      id = "roles-group",
      slots = c("group", "treatment", "strata"),
      n = 1L,
      what = "a treatment variable"
    )
  ),
  occurrence = list(
    list(
      id = "roles-treatment",
      slots = c("treatment", "group"),
      n = 1L,
      what = "a treatment variable"
    ),
    list(
      id = "roles-hierarchy",
      slots = "hierarchy",
      n = NA_integer_,
      what = "at least one hierarchy level (SOC first, then PT)"
    )
  )
)

# ---- validate_output / output_status ---------------------------------------

#' List every unmet requirement blocking an output from rendering
#'
#' The single completeness oracle for an [object]: walks the dataset binding
#' and the role-slot requirements for `object@type`, returning one row per
#' unmet requirement. An empty result (zero rows) means the output is fully
#' configured -- the render legs ([build_ard()], [render_ggplot()]) will not
#' throw for role or dataset reasons.
#'
#' @details
#' **Mirrors the render legs, not a separate spec.** The slot requirements
#' checked here are read off the exact aliases the render legs accept:
#' `"treatment"`/`"group"` (the arm), `"summarize"`/`"row"` (table content),
#' `"x"`/`"y"`/`"group"` (line/box figures), `"time"`/`"censor"`/`"group"`
#' (Kaplan-Meier). A crosstab additionally requires at least one `"category"`
#' item among its summarize/row variables.
#'
#' **Order is stable.** Rows are returned in the fixed slot-requirement order
#' for `object@type` (the dataset check always comes first when it fires); an
#' unfilled slot never bumps another out of position.
#'
#' **An unrenderable `type`.** A `type` outside the known set (e.g. a template
#' not yet wired to a render leg) reports a single `"type"` row rather than
#' silently claiming completeness.
#'
#' @param object *The output to check.* `<object>: required`. Any [object],
#'   configured or not; an unconfigured object simply yields more rows.
#'
#' @return *`<data.frame>`.* One row per unmet requirement: `control_id <chr>`
#'   (a stable token the UI namespaces, e.g. `"dataset"`, `"roles-treatment"`,
#'   `"type"`), `message <chr>` (a user-facing description), `order_index
#'   <int>` (1-based display order). Zero rows means the output is complete.
#'
#' @examples
#' # ---- Example 1: an empty summary output lists both missing slots ----
#' #
#' # No dataset problem here (dataset is bound); the treatment and summarize
#' # slots are both unfilled, so two rows come back in slot order.
#' draft <- object(id = "t1", type = "summary", dataset = "ADSL")
#' validate_output(draft)
#'
#' # ---- Example 2: filling every slot empties the result ----
#' #
#' # Binding a treatment arm and one measure to summarize satisfies both
#' # requirements; validate_output() returns zero rows.
#' ready <- object(
#'   id = "t2",
#'   type = "summary",
#'   dataset = "ADSL",
#'   roles = list(
#'     role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
#'     role(
#'       slot = "summarize",
#'       items = list(data_item(name = "AGE", role_type = "measure"))
#'     )
#'   )
#' )
#' nrow(validate_output(ready))
#'
#' @seealso [output_status()] for the coarse ready/draft/needs_data summary
#'   built from this result; [build_ard()], [render_ggplot()] for the render
#'   legs whose acceptance this predicts.
#' @export
validate_output <- function(object) {
  # NOT .check_object() -- that helper ALSO aborts on an empty dataset, which is
  # exactly the needs_data state this oracle must REPORT. Use a type-only guard
  # and let the empty-dataset case fall through to the add("dataset", ...) branch.
  .check_is_object(object)
  probs <- list()
  add <- function(id, msg) {
    probs[[length(probs) + 1L]] <<- list(control_id = id, message = msg)
  }

  if (!nzchar(object@dataset)) {
    add("dataset", "Choose a dataset for this output.")
  }
  reqs <- .SLOT_REQS[[object@type]]
  if (is.null(reqs)) {
    add(
      "type",
      paste0("Output type '", object@type, "' cannot be rendered yet.")
    )
  } else {
    for (r in reqs) {
      items <- .slot_items(object, r$slots)
      if (is.na(r$n)) {
        if (length(items) == 0L) {
          add(r$id, paste0("Assign ", r$what, "."))
        }
      } else if (length(items) == 0L) {
        add(r$id, paste0("Assign ", r$what, "."))
      } else if (length(items) != r$n) {
        add(
          r$id,
          paste0(
            "This role must hold exactly one variable; it holds ",
            length(items),
            "."
          )
        )
      }
    }
    if (object@type == "crosstab" && length(probs) == 0L) {
      cats <- Filter(
        function(it) identical(it@role_type, "category"),
        .slot_items(object, c("summarize", "row"))
      )
      if (length(cats) == 0L) {
        add(
          "roles-summarize",
          "A crosstab needs at least one category variable."
        )
      }
    }
    if (object@type == "occurrence") {
      hier <- .slot_items(object, "hierarchy")
      if (length(hier) > 2L) {
        add(
          "roles-hierarchy",
          "3 or more hierarchy levels are not supported yet; use 1 or 2."
        )
      }
      pop <- object@options$population
      if (is.null(pop) || length(pop) != 1L || is.na(pop) || !nzchar(pop)) {
        add("population", "Choose a population (denominator) dataset.")
      }
    }
  }

  data.frame(
    control_id = vapply(probs, `[[`, "", "control_id"),
    message = vapply(probs, `[[`, "", "message"),
    order_index = seq_along(probs),
    stringsAsFactors = FALSE
  )
}

#' The coarse ready/draft/needs_data status of an output
#'
#' Collapses [validate_output()] to a single token for the Outline status dots
#' and the canvas ghost-vs-render switch. `"broken"` is NOT a value this
#' function ever returns -- it is a runtime flag the app layers on after a
#' render actually throws; this is a static, pre-render check only.
#'
#' @details
#' **The oracle property.** For every renderable `type`, `output_status(obj)
#' == "ready"` if and only if the corresponding render leg ([build_ard()] or
#' [render_ggplot()]) does NOT throw `arpillar_error_input` for role or
#' dataset reasons. This is the load-bearing guarantee: a UI can trust
#' `"ready"` to mean "safe to render" without a duplicate completeness check.
#'
#' **Precedence.** `"needs_data"` wins over `"draft"` when both a missing
#' dataset and unfilled slots are present -- the UI leads with the dataset
#' picker rather than a wall of role errors that a bound dataset would not
#' even resolve.
#'
#' @param object *The output to check.* `<object>: required`. Any [object],
#'   configured or not.
#'
#' @return *`<character(1)>`.* One of `"ready"` (zero unmet requirements),
#'   `"draft"` (unmet role or type requirements, dataset is bound), or
#'   `"needs_data"` (no dataset bound at all).
#'
#' @examples
#' # ---- Example 1: no dataset bound is needs_data, not draft ----
#' #
#' # A dataset problem always reports needs_data, even when role slots are
#' # also unfilled -- the UI should not show role errors before a dataset is
#' # even chosen.
#' unbound <- object(id = "t1", type = "summary", dataset = "")
#' output_status(unbound)
#'
#' # ---- Example 2: ready predicts the render leg will not throw ----
#' #
#' # Every required slot is filled, so the status is ready; build_ard() on the
#' # same object (against a registered dataset) will not throw for role or
#' # dataset reasons.
#' ready <- object(
#'   id = "t2",
#'   type = "summary",
#'   dataset = "ADSL",
#'   roles = list(
#'     role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
#'     role(
#'       slot = "summarize",
#'       items = list(data_item(name = "AGE", role_type = "measure"))
#'     )
#'   )
#' )
#' output_status(ready)
#'
#' @seealso [validate_output()] for the full per-slot detail this summarizes;
#'   [build_ard()], [render_ggplot()] for the render legs whose acceptance
#'   `"ready"` predicts.
#' @export
output_status <- function(object) {
  v <- validate_output(object)
  if (nrow(v) == 0L) {
    return("ready")
  }
  if ("dataset" %in% v$control_id) {
    return("needs_data")
  }
  "draft"
}

#' All items across the first role whose slot matches one of `slots`.
#' @noRd
.slot_items <- function(object, slots) {
  for (r in object@roles) {
    if (r@slot %in% slots) {
      return(r@items)
    }
  }
  list()
}

#' The S7 type check from `.check_object`, WITHOUT its empty-dataset abort.
#'
#' `.check_object` (fct_render_ard.R) aborts when `@dataset` is empty; the status
#' oracle must instead REPORT that as `needs_data`, so it needs a type-only guard.
#' Arg is `x` (not `object`) so the bare `object` here resolves to the S7 class.
#' @noRd
.check_is_object <- function(x) {
  if (!S7::S7_inherits(x, object)) {
    cli::cli_abort(
      c(
        "{.arg object} must be an {.cls object}.",
        "x" = "You supplied {.obj_type_friendly {x}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
}
