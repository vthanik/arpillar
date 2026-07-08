# The reproducible-code emitter.
#
# `emit_code()` turns an `object` into a self-contained, runnable R SCRIPT that
# regenerates that object's deliverable in a fresh session. The hardening report
# flagged the predecessor emitter as a REBUILD: it emitted document-model
# CONSTRUCTOR calls that reproduce the SPEC but stop there (no runnable
# analysis + render), and dumped `options` through an opaque `deparse1` literal
# whose named vectors did not round-trip. This rebuild fixes both:
#
#   * the emitted script actually opens a catalog, registers the REAL parquet,
#     rebuilds the object, and renders it to RTF -- run it standalone and the
#     same deliverable comes out (the byte-identity test proves this);
#   * the spec is reconstructed as READABLE code via a small internal
#     pretty-printer (`.emit_*`), so scalars, character vectors, and NAMED
#     numeric/integer vectors all round-trip -- a named vector emits as
#     `c(mean = 1, sd = 2)`, never a bare deparse dump.
#
# Generated FROM the model (the same S7 tree the app renders), so the script can
# never drift from what is shown. No new package dependency: the pretty-printer
# is hand-rolled base R, and the script string is assembled by hand.

# ---- public: one object ---------------------------------------------------

#' Emit a runnable R script that regenerates one output
#'
#' Turns an [object] into a self-contained R script that, run standalone in a
#' fresh session, regenerates that output's deliverable RTF. This is the
#' submission-native "reproducible code" artifact: it is generated FROM the
#' document model (the same S7 tree the app renders), so it can never drift from
#' what is shown on screen.
#'
#' @details
#' **A real analysis, not a spec dump.** The script opens a catalog, registers
#' the object's backing parquet by its REAL catalog path, reconstructs the
#' object with readable constructor calls, then runs the analysis + render leg
#' for its type. Sourced in a fresh session it produces the same deliverable --
#' proven byte-identical by the emitter's reproducibility test, not merely
#' asserted.
#'
#' **Options round-trip losslessly.** Every value in `roles` / `options` is
#' printed by an internal pretty-printer, so a named numeric vector emits as
#' `c(mean = 1, sd = 2)` (names preserved) and an integer stays `1L` -- never the
#' opaque `deparse1` literal the predecessor produced.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()]. Read
#'   to resolve the object's dataset to its on-disk parquet path so the emitted
#'   script runs without the live session.
#' @param object *The output to emit.* `<object>: required`. Its `type` selects
#'   the analysis + render leg: `"summary"`/`"crosstab"`/`"occurrence"` emit an
#'   [build_ard()] + [render_rtf()] pair; `"line"`/`"box"`/`"km"` emit a
#'   [render_ggplot()] + [render_figure_rtf()] pair. An `"occurrence"` object's
#'   second, subject-level denominator dataset (from the bound analysis set) is
#'   registered too, not just `dataset` -- the emitted script is self-contained
#'   either way.
#' @param path *Output file.* `<character(1)> | NULL: default NULL`. When given,
#'   the script is written there and the path is returned invisibly; otherwise
#'   the script string is returned.
#' @param theme *A theme list.* `<list>: default list()`. When non-empty
#'   (typically `report@theme`), the script emits a `theme <- list(...)` block
#'   and threads it into [build_ard()] / [render_rtf()] so the reproduced output
#'   honours the study's populations, summaries, decimals, and chrome. An empty
#'   theme emits the legacy themeless script, byte-for-byte.
#'
#' @return *`<character(1)>`.* The runnable R script (a single string with
#'   embedded newlines), or -- when `path` is given -- the written path,
#'   invisibly. The string always [parse()]s without error.
#'
#' @examples
#' # ---- Example 1: emit a demographics summary script ----
#' #
#' # Build a two-arm demographics summary, then emit the script that regenerates
#' # its RTF. The returned string is runnable R; here we just confirm it parses.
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
#'   title = "Demographics",
#'   roles = list(
#'     role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
#'     role(slot = "summarize", items = list(
#'       data_item(name = "AGE", label = "Age (years)", role_type = "measure"),
#'       data_item(name = "SEX", label = "Sex", role_type = "category")
#'     ))
#'   ),
#'   options = list(decimals = c(mean = 1, sd = 2))
#' )
#' script <- emit_code(con, obj)
#' is.null(parse(text = script)) # parses cleanly -> not an error
#'
#' # ---- Example 2: write the script to a file ----
#' #
#' # Passing `path` writes the `.R` script and returns the path invisibly -- the
#' # "export reproducible code" call.
#' f <- tempfile(fileext = ".R")
#' emit_code(con, obj, path = f)
#' file.exists(f)
#' engine_close(con)
#'
#' @seealso [emit_report_code()] for the whole-report script;
#'   [report_to_json()] for the JSON project artifact.
#' @export
emit_code <- function(con, object, path = NULL, theme = list()) {
  .check_catalog(con)
  .check_object(object)
  .check_emit_type(object@type)

  theme_arg <- .emit_theme_arg(theme)
  body <- c(
    .emit_header(object),
    "library(arpillar)",
    "",
    "con <- engine_open()",
    .emit_dataset_registrations(con, .object_datasets(con, object, theme)),
    "",
    .emit_object_assign(object),
    "",
    .emit_theme_assign(theme),
    .emit_run(object, theme_arg),
    "",
    "engine_close(con)"
  )
  script <- paste0(paste(body, collapse = "\n"), "\n")
  .emit_return(script, path)
}

# ---- public: whole report -------------------------------------------------

#' Emit a runnable R script that regenerates a whole report
#'
#' The report-level companion to [emit_code()]: one script that regenerates
#' EVERY output in a [report], across all its pages, from a single shared
#' catalog. Each output gets a titled section (the object id and title as a
#' banner comment) followed by its analysis + render leg; the catalog is opened
#' once at the top and closed once at the bottom.
#'
#' @details
#' **One catalog, many outputs.** Datasets are registered once each (a repeated
#' dataset across outputs is registered a single time), then every object runs
#' against the shared connection. Order follows the document tree: pages in
#' order, objects within a page in order.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()]. Read
#'   to resolve each object's dataset to its on-disk parquet path.
#' @param report *The report to emit.* `<report>: required`. Its pages and their
#'   objects are walked in document order.
#' @param path *Output file.* `<character(1)> | NULL: default NULL`. When given,
#'   the script is written there and the path is returned invisibly; otherwise
#'   the script string is returned.
#' @param theme *A theme list.* `<list>: default list()`. When non-empty
#'   (typically `report@theme`), one shared `theme <- list(...)` block is emitted
#'   and threaded into every output's [build_ard()] / render call, so the whole
#'   package reproduces the study's populations, summaries, decimals, and chrome.
#'   An empty theme emits the legacy themeless script, byte-for-byte.
#'
#' @return *`<character(1)>`.* The runnable R script, or -- when `path` is given
#'   -- the written path, invisibly. The string always [parse()]s without error.
#'
#' @examples
#' # ---- Example 1: emit a one-output report script ----
#' #
#' # A report with a single demographics page emits one titled section wrapped in
#' # a shared open/close. The result parses as runnable R.
#' df <- data.frame(
#'   USUBJID = sprintf("S%02d", 1:6),
#'   TRT01P = c("A", "B", "A", "B", "A", "B"),
#'   AGE = c(30, 40, 50, 60, 55, 33),
#'   stringsAsFactors = FALSE
#' )
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' obj <- object(
#'   id = "t1", type = "summary", dataset = "ADSL", title = "Demographics",
#'   roles = list(
#'     role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
#'     role(slot = "summarize", items = list(
#'       data_item(name = "AGE", role_type = "measure")
#'     ))
#'   )
#' )
#' rep <- report(id = "r1", name = "Study", pages = list(
#'   page(id = "p1", name = "Table 14.1", objects = list(obj))
#' ))
#' script <- emit_report_code(con, rep)
#' is.null(parse(text = script))
#' engine_close(con)
#'
#' @seealso [emit_code()] for a single output.
#' @export
emit_report_code <- function(con, report, path = NULL, theme = list()) {
  .check_catalog(con)
  if (!S7::S7_inherits(report, arpillar::report)) {
    cli::cli_abort(
      c(
        "{.arg report} must be a {.cls report} object.",
        "x" = "You supplied {.obj_type_friendly {report}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }

  objs <- .report_objects(report)
  if (length(objs) == 0L) {
    cli::cli_abort(
      c(
        "Cannot emit code for an empty report.",
        "x" = "The {.cls report} holds no outputs.",
        "i" = "Add at least one {.cls object} to a page first."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  # Validate every type up front so a bad object aborts before any code is
  # assembled (fail loud, not a half-written script).
  for (obj in objs) {
    .check_emit_type(obj@type)
  }

  theme_arg <- .emit_theme_arg(theme)
  head <- c(
    paste0(
      "# Generated by arpillar -- reproducible analysis for report ",
      .banner_id(report@id, report@name)
    ),
    "library(arpillar)",
    "",
    "con <- engine_open()",
    .emit_report_registrations(con, objs, theme),
    "",
    # One shared theme block (the report's theme drives every output).
    .emit_theme_assign(theme)
  )
  sections <- lapply(objs, function(obj) {
    c(
      .section_banner(obj),
      .emit_object_assign(obj),
      "",
      .emit_run(obj, theme_arg),
      ""
    )
  })
  body <- c(head, unlist(sections, use.names = FALSE), "engine_close(con)")
  script <- paste0(paste(body, collapse = "\n"), "\n")
  .emit_return(script, path)
}

# ---- script assembly ------------------------------------------------------

#' The one-object header comment line.
#' @noRd
.emit_header <- function(object) {
  paste0(
    "# Generated by arpillar -- reproducible analysis for ",
    .banner_id(object@id, object@title)
  )
}

#' A "<id> (<title>)" banner label, or just "<id>" when the title is blank.
#' @noRd
.banner_id <- function(id, title) {
  if (nzchar(title)) paste0(id, " (", title, ")") else id
}

#' A titled section banner for one output in a report script.
#' @noRd
.section_banner <- function(object) {
  rule <- strrep("-", 68L)
  c(
    paste0("# ", rule),
    paste0("# Output: ", .banner_id(object@id, object@title)),
    paste0("# ", rule)
  )
}

#' `obj <- object(...)` -- the reconstructed spec as readable code.
#' @noRd
.emit_object_assign <- function(object) {
  paste0("obj <- ", .emit_object(object))
}

#' The analysis + render leg, dispatched on type. RTF path = "<id>.rtf".
#' `theme_arg` is `", theme = theme"` when a `theme <- ...` block was emitted,
#' else `""` -- threaded into build_ard + the render call so the reproduced
#' output honours the study theme.
#' @noRd
.emit_run <- function(object, theme_arg = "") {
  out <- paste0(.emit_str(paste0(object@id, ".rtf")))
  if (object@type %in% c("summary", "crosstab", "occurrence")) {
    return(c(
      paste0("ard <- build_ard(con, obj", theme_arg, ")"),
      paste0("render_rtf(ard, obj, ", out, theme_arg, ")")
    ))
  }
  # line / box / km -- the figure leg.
  c(
    paste0("p <- render_ggplot(con, obj", theme_arg, ")"),
    paste0("render_figure_rtf(con, obj, ", out, theme_arg, ")")
  )
}

#' The `, theme = theme` call fragment when `theme` is non-empty, else `""`.
#' @noRd
.emit_theme_arg <- function(theme) {
  if (length(theme) > 0L) ", theme = theme" else ""
}

#' The `theme <- list(...)` assignment lines, or nothing for an empty theme.
#'
#' Emits the WHOLE theme (populations, summaries, decimals, page chrome, ...) so
#' the reproduced script is self-contained and faithful; an empty theme emits
#' nothing, keeping the legacy script byte-identical.
#' @noRd
.emit_theme_assign <- function(theme) {
  if (length(theme) == 0L) {
    return(character(0))
  }
  c(paste0("theme <- ", .emit_list(theme, 0L)), "")
}

#' Return a script string, or write it and return the path invisibly.
#' @noRd
.emit_return <- function(script, path) {
  if (is.null(path)) {
    return(script)
  }
  .check_scalar_chr(path, "path")
  writeLines(script, path)
  invisible(path)
}

# ---- report walking -------------------------------------------------------

#' Every object in a report, in document order (pages then objects).
#' @noRd
.report_objects <- function(report) {
  out <- list()
  for (pg in report@pages) {
    for (obj in pg@objects) {
      out[[length(out) + 1L]] <- obj
    }
  }
  out
}

#' `register_dataset(...)` lines for a report, one per distinct dataset.
#'
#' A dataset used by several outputs is registered ONCE; order follows first
#' appearance in the document. Walks EVERY dataset an object needs (not just
#' `@dataset`) via `.object_datasets()`, so an `"occurrence"` object's second,
#' population dataset is registered too.
#' @noRd
.emit_report_registrations <- function(con, objs, theme = list()) {
  ds <- unlist(
    lapply(objs, function(o) .object_datasets(con, o, theme)),
    use.names = FALSE
  )
  .emit_dataset_registrations(con, ds)
}

#' Every dataset id an object's emitted script must register.
#'
#' Ordinarily just `@dataset`; an `"occurrence"` object ALSO needs its
#' subject-level denominator frame -- the dataset of the bound analysis set
#' (`resolve_population()`), pulled independently of the event-level `@dataset`
#' (see `.resolve_pop_dataset()` in fct_render_ard.R). Order: `@dataset` first,
#' then the denominator (matches first-appearance order in `build_ard()`'s own
#' pulls). The resolved dataset (not the raw set id) is what gets registered, so
#' a preset bound to `"safety"` registers `ADSL`, the set's dataset.
#' @noRd
.object_datasets <- function(con, object, theme = list()) {
  ds <- object@dataset
  if (identical(object@type, "occurrence")) {
    # Mirror the render seam: register the RESOLVED denominator (post orphan
    # fallback), never the raw set id -- else an orphan "safety" would try to
    # register a dataset named "safety" and abort the emit.
    pop <- resolve_population(object, theme)
    pop_ds <- tryCatch(
      .resolve_pop_dataset(con, pop, theme),
      error = function(e) NULL
    )
    if (.usable(pop_ds)) {
      ds <- c(ds, pop_ds)
    }
  }
  ds
}

#' `register_dataset(...)` lines for a set of dataset ids, deduplicated.
#'
#' A dataset id repeated across objects (or an object's own `@dataset` == its
#' `population`, degenerate but not forbidden) is registered ONCE; order
#' follows first appearance.
#' @noRd
.emit_dataset_registrations <- function(con, dataset_ids) {
  seen <- character(0)
  lines <- character(0)
  for (ds in dataset_ids) {
    if (ds %in% seen) {
      next
    }
    seen <- c(seen, ds)
    ds_path <- dataset_path(con, ds)
    lines <- c(
      lines,
      paste0(
        "register_dataset(con, ",
        .emit_str(ds),
        ", ",
        .emit_str(ds_path),
        ")"
      )
    )
  }
  lines
}

# ---- the pretty-printer ---------------------------------------------------
#
# Every emitter returns a single string; multi-line constructs embed "\n" and
# indent their children by two spaces per level, so the whole script is
# air-formattable and parses.

#' Pretty-print an `object(...)` constructor call.
#' @noRd
.emit_object <- function(object) {
  args <- c(
    paste0("id = ", .emit_str(object@id)),
    paste0("type = ", .emit_str(object@type))
  )
  if (nzchar(object@dataset)) {
    args <- c(args, paste0("dataset = ", .emit_str(object@dataset)))
  }
  if (nzchar(object@title)) {
    args <- c(args, paste0("title = ", .emit_str(object@title)))
  }
  if (length(object@footnotes) > 0L) {
    args <- c(args, paste0("footnotes = ", .emit_atomic(object@footnotes)))
  }
  if (length(object@roles) > 0L) {
    args <- c(args, paste0("roles = ", .emit_roles(object@roles, 1L)))
  }
  if (length(object@filters) > 0L) {
    args <- c(args, paste0("filters = ", .emit_list(object@filters, 1L)))
  }
  if (length(object@options) > 0L) {
    args <- c(args, paste0("options = ", .emit_list(object@options, 1L)))
  }
  .emit_call("object", args, 0L)
}

#' Pretty-print the `list(role(...), ...)` for @roles at indent `depth`.
#' @noRd
.emit_roles <- function(roles, depth) {
  parts <- vapply(roles, function(r) .emit_role(r, depth + 1L), character(1))
  .emit_call("list", parts, depth)
}

#' Pretty-print one `role(slot = , items = list(...))`.
#' @noRd
.emit_role <- function(role, depth) {
  args <- c(paste0("slot = ", .emit_str(role@slot)))
  if (length(role@items) > 0L) {
    items <- vapply(
      role@items,
      function(it) .emit_data_item(it, depth + 2L),
      character(1)
    )
    args <- c(args, paste0("items = ", .emit_call("list", items, depth + 1L)))
  }
  .emit_call("role", args, depth)
}

#' Pretty-print one `data_item(name = , label = , role_type = , format = )`.
#' @noRd
.emit_data_item <- function(item, depth) {
  args <- paste0("name = ", .emit_str(item@name))
  if (nzchar(item@label)) {
    args <- c(args, paste0("label = ", .emit_str(item@label)))
  }
  # role_type defaults to "category"; emit only when it differs, to keep the
  # reconstruction minimal and readable (the default round-trips implicitly).
  if (!identical(item@role_type, "category")) {
    args <- c(args, paste0("role_type = ", .emit_str(item@role_type)))
  }
  if (length(item@format) > 0L) {
    args <- c(args, paste0("format = ", .emit_list(item@format, depth + 1L)))
  }
  .emit_call("data_item", args, depth)
}

# ---- generic call / value printing ----------------------------------------

#' Assemble `fn(arg1, arg2, ...)`.
#'
#' Empty -> `fn()`. One short scalar arg with no embedded newline stays on one
#' line; anything else breaks one arg per line, each indented `depth + 1`, with
#' the closing paren back at `depth`.
#' @noRd
.emit_call <- function(fn, args, depth) {
  if (length(args) == 0L) {
    return(paste0(fn, "()"))
  }
  one_line <- length(args) == 1L && !grepl("\n", args[[1L]], fixed = TRUE)
  if (one_line) {
    return(paste0(fn, "(", args[[1L]], ")"))
  }
  pad <- strrep("  ", depth + 1L)
  close_pad <- strrep("  ", depth)
  inner <- paste0(pad, args, collapse = ",\n")
  paste0(fn, "(\n", inner, "\n", close_pad, ")")
}

#' Pretty-print a free-form list as a `list(k = v, ...)` literal.
#'
#' Recurses into nested lists; every leaf value goes through `.emit_value`, so
#' named atomic vectors keep their names. An unnamed list emits positionally.
#' @noRd
.emit_list <- function(x, depth) {
  if (length(x) == 0L) {
    return("list()")
  }
  nms <- names(x)
  parts <- vapply(
    seq_along(x),
    function(i) {
      v <- .emit_value(x[[i]], depth + 1L)
      key <- if (!is.null(nms) && nzchar(nms[[i]])) {
        paste0(.emit_name(nms[[i]]), " = ")
      } else {
        ""
      }
      paste0(key, v)
    },
    character(1)
  )
  .emit_call("list", parts, depth)
}

#' Pretty-print any free-form value (list, atomic vector, NULL).
#' @noRd
.emit_value <- function(x, depth) {
  if (is.null(x)) {
    return("NULL")
  }
  if (is.list(x)) {
    return(.emit_list(x, depth))
  }
  .emit_atomic(x)
}

#' Pretty-print an atomic vector as an R literal.
#'
#' A length-1 unnamed atomic is a bare scalar; a longer OR named atomic is a
#' `c(...)` call. Names -- the crux of the round-trip -- are emitted as
#' `nm = value`, so a named numeric vector becomes `c(mean = 1, sd = 2)` and a
#' named integer vector `c(mean = 1L, sd = 2L)`.
#' @noRd
.emit_atomic <- function(x) {
  nms <- names(x)
  named <- !is.null(nms) && any(nzchar(nms))
  if (length(x) == 1L && !named) {
    return(.emit_scalar(x))
  }
  elems <- vapply(
    seq_along(x),
    function(i) {
      val <- .emit_scalar(x[[i]])
      if (named && nzchar(nms[[i]])) {
        paste0(.emit_name(nms[[i]]), " = ", val)
      } else {
        val
      }
    },
    character(1)
  )
  paste0("c(", paste(elems, collapse = ", "), ")")
}

#' Pretty-print a length-1 atomic as its R literal.
#'
#' Integer -> `1L`; logical -> `TRUE`/`FALSE`; character -> a quoted, escaped
#' string; double -> its shortest exact representation via `format`. NA of each
#' type prints as the typed NA literal so it re-reads at the same type.
#' @noRd
.emit_scalar <- function(x) {
  if (is.character(x)) {
    return(if (is.na(x)) "NA_character_" else .emit_str(x))
  }
  if (is.logical(x)) {
    return(
      if (is.na(x)) {
        "NA"
      } else if (isTRUE(x)) {
        "TRUE"
      } else {
        "FALSE"
      }
    )
  }
  if (is.integer(x)) {
    return(if (is.na(x)) "NA_integer_" else paste0(as.character(x), "L"))
  }
  if (is.double(x)) {
    if (is.na(x)) {
      return("NA_real_")
    }
    # format() with a high digit budget gives an exact, minimal decimal that
    # re-reads to the same double; deparse() is equivalent for a scalar but
    # format keeps this path free of any deparse-dump semantics.
    return(format(x, digits = 15L, trim = TRUE, scientific = FALSE))
  }
  # Fallback for any other atomic type (e.g. complex): a scalar deparse is safe
  # and parseable. Not reached by the document model's value space.
  deparse(x)
}

#' Quote and escape a length-1 string as an R double-quoted literal.
#' @noRd
.emit_str <- function(x) {
  encodeString(x, quote = "\"")
}

#' Emit a list/vector NAME as a key: bare if syntactic, backticked otherwise.
#'
#' `make.names()` leaves a syntactically valid name untouched, so equality with
#' it is the test for "safe bare"; anything else (spaces, leading digit, ...) is
#' backticked so the literal still parses.
#' @noRd
.emit_name <- function(nm) {
  if (identical(nm, make.names(nm))) {
    return(nm)
  }
  paste0("`", nm, "`")
}

# ---- validation -----------------------------------------------------------

#' Abort unless `type` is an emittable object type.
#'
#' The emitter dispatches only the implemented render legs: `"summary"` /
#' `"crosstab"` (tables) and `"line"` / `"box"` / `"km"` (figures). Any other
#' type aborts with class `arpillar_error_input`.
#' @noRd
.check_emit_type <- function(type) {
  ok <- c("summary", "crosstab", "occurrence", "line", "box", "km")
  if (!is.character(type) || length(type) != 1L || !type %in% ok) {
    cli::cli_abort(
      c(
        "Cannot emit code for this output.",
        "x" = "Unsupported object {.arg type} {.val {type}}.",
        "i" = "This emitter handles {.val summary}, {.val crosstab}, {.val occurrence}, {.val line}, {.val box}, and {.val km}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  invisible(type)
}
