# Versioned JSON serialization of the S7 document model.
#
# The tree is walked with per-class encoders to a plain list, then rendered with
# jsonlite::toJSON(auto_unbox = TRUE). Decoding parses back to a list, gates the
# schema version, runs the migrator seam, then rebuilds the S7 tree with
# per-class decoders.
#
# Named-vector hazard: under `auto_unbox = TRUE` jsonlite drops the names of an
# atomic vector. Any property that can hold a named atomic vector (data_item
# @format, object @options -- and by contract any future one) routes through the
# ONE shared codec `.encode_value` / `.decode_value` so no property bypasses the
# name-preserving path (the predecessor's `data_item@format` bypass was the exact
# bug this guards against).

#' Current serialization schema version
#' @noRd
.SCHEMA_VERSION <- 1L

#' Oldest schema version this reader accepts
#' @noRd
.MIN_READABLE <- 1L

# ---- shared named-vector value codec --------------------------------------

# The codec operates on the VALUES held inside a free-form list (a @format or an
# @options list). A named atomic vector is encoded as a tagged object so its
# names survive; everything else passes through structurally, recursing into
# nested lists. Decode is the exact inverse.

#' Encode one free-form value, preserving names of atomic vectors
#'
#' A named atomic vector becomes `list(.arpillar_named = TRUE, names = ...,
#' values = as.list(...))`; an unnamed atomic passes through; a list recurses
#' element-wise (preserving its own names as JSON object keys).
#' @noRd
.encode_value <- function(x) {
  if (is.list(x)) {
    return(lapply(x, .encode_value))
  }
  if (is.atomic(x) && !is.null(names(x)) && length(x) > 0L) {
    return(list(
      .arpillar_named = TRUE,
      type = typeof(x),
      names = as.list(names(x)),
      values = as.list(unname(x))
    ))
  }
  x
}

#' Decode one free-form value, rebuilding named atomic vectors
#' @noRd
.decode_value <- function(x) {
  if (is.list(x) && isTRUE(x[[".arpillar_named"]])) {
    vals <- unlist(x[["values"]], use.names = FALSE)
    nms <- vapply(x[["names"]], as.character, character(1))
    storage.mode(vals) <- x[["type"]]
    names(vals) <- nms
    return(vals)
  }
  if (is.list(x)) {
    return(lapply(x, .decode_value))
  }
  x
}

# ---- per-class encoders ---------------------------------------------------

#' @noRd
.encode_data_item <- function(x) {
  list(
    name = x@name,
    label = x@label,
    role_type = x@role_type,
    format = .encode_value(x@format),
    levels = .encode_value(x@levels)
  )
}

#' @noRd
.encode_role <- function(x) {
  list(
    slot = x@slot,
    items = lapply(x@items, .encode_data_item)
  )
}

#' @noRd
.encode_object <- function(x) {
  list(
    id = x@id,
    type = x@type,
    title = x@title,
    dataset = x@dataset,
    roles = lapply(x@roles, .encode_role),
    filters = .encode_value(x@filters),
    options = .encode_value(x@options),
    footnotes = as.list(x@footnotes),
    meta = .encode_value(x@meta)
  )
}

#' @noRd
.encode_page <- function(x) {
  list(
    id = x@id,
    name = x@name,
    objects = lapply(x@objects, .encode_object)
  )
}

#' @noRd
.encode_report <- function(x) {
  list(
    id = x@id,
    name = x@name,
    schema_version = x@schema_version,
    pages = lapply(x@pages, .encode_page),
    theme = .encode_value(x@theme),
    meta = .encode_value(x@meta)
  )
}

# ---- per-class decoders ---------------------------------------------------

#' @noRd
.decode_data_item <- function(x) {
  data_item(
    name = x$name,
    label = x$label %||% "",
    role_type = x$role_type %||% "category",
    format = .as_list(.decode_value(x$format)),
    # Additive field: a v1 document without it decodes to the empty list
    # (the pre-levels behavior) -- no schema bump or migrator step needed.
    levels = .as_list(.decode_value(x$levels))
  )
}

#' @noRd
.decode_role <- function(x) {
  role(
    slot = x$slot,
    items = lapply(x$items %||% list(), .decode_data_item)
  )
}

#' @noRd
.decode_object <- function(x) {
  object(
    id = x$id,
    type = x$type,
    title = x$title %||% "",
    dataset = x$dataset %||% "",
    roles = lapply(x$roles %||% list(), .decode_role),
    filters = .as_list(.decode_value(x$filters)),
    options = .as_list(.decode_value(x$options)),
    footnotes = .as_chr(x$footnotes),
    # Additive: v1 documents without `meta` decode to the empty list (the
    # pre-audit-trail behavior). No schema bump required.
    meta = .as_list(.decode_value(x$meta))
  )
}

#' @noRd
.decode_page <- function(x) {
  page(
    id = x$id,
    name = x$name %||% "",
    objects = lapply(x$objects %||% list(), .decode_object)
  )
}

#' @noRd
.decode_report <- function(x) {
  report(
    id = x$id,
    name = x$name %||% "",
    schema_version = as.integer(x$schema_version),
    pages = lapply(x$pages %||% list(), .decode_page),
    theme = .as_list(.decode_value(x$theme)),
    # Additive; empty on v1 documents (see .decode_object).
    meta = .as_list(.decode_value(x$meta))
  )
}

# ---- migrator seam --------------------------------------------------------

#' Migrate a decoded document to the current schema version
#'
#' The forward-migration seam. For schema version 1 this is the identity
#' transform. Future non-additive schema changes register a per-version step
#' here (a v1 -> v2 transform on the plain decoded list, applied in sequence
#' before the S7 tree is rebuilt) and bump `.SCHEMA_VERSION`.
#' @noRd
.migrate_doc <- function(doc) {
  # No transforms yet: v1 is the only schema. Stub kept as the documented
  # extension point so a future writer edits ONE place.
  doc
}

# ---- public API -----------------------------------------------------------

#' Serialize a report to versioned JSON
#'
#' Walks the S7 document tree (`report -> page -> object -> role -> data_item`)
#' to a plain list, then renders it as pretty JSON stamped with the current
#' `schema_version`. Named atomic vectors inside any `format` / `options` /
#' `filters` / `theme` list survive the round-trip -- every such property routes
#' through the one shared value codec, so none can silently lose its names.
#'
#' @param report *The document to serialize.* `<report>: required`.
#' @param path *Output file.* `<character(1)> | NULL: default NULL`. When given,
#'   the JSON is written there and the path is returned invisibly; otherwise the
#'   JSON string is returned.
#'
#' @return *`<character(1)>`.* The JSON string, or (when `path` is given) the
#'   written path, invisibly. Read it back with [report_from_json()].
#'
#' @examples
#' # ---- Example 1: round-trip to a string ----
#' #
#' # Build a one-page report with a demographics output, serialize it to a JSON
#' # string, then read it straight back. The two reports are identical.
#' it <- data_item(name = "AGE", label = "Age (years)", role_type = "measure")
#' obj <- object(
#'   id = "o1", type = "demographics", dataset = "ADSL",
#'   roles = list(role(slot = "summarize", items = list(it)))
#' )
#' r <- report(id = "r1", name = "Demo", pages = list(
#'   page(id = "p1", name = "Table 14.1", objects = list(obj))
#' ))
#' js <- report_to_json(r)
#' identical(report_from_json(js), r)
#'
#' # ---- Example 2: write to a file ----
#' #
#' # Passing `path` writes the JSON and returns the path invisibly -- the usual
#' # "save this project" call.
#' f <- tempfile(fileext = ".json")
#' report_to_json(r, path = f)
#' file.exists(f)
#'
#' @seealso [report_from_json()] for the inverse.
#' @export
report_to_json <- function(report, path = NULL) {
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
  doc <- .encode_report(report)
  json <- jsonlite::toJSON(doc, auto_unbox = TRUE, null = "null", pretty = TRUE)
  json <- as.character(json)
  if (is.null(path)) {
    return(json)
  }
  writeLines(json, path)
  invisible(path)
}

#' Read a report from versioned JSON
#'
#' Parses JSON produced by [report_to_json()] -- from a file path or a JSON
#' string -- gates its `schema_version`, runs the migrator seam, and rebuilds the
#' S7 document tree. Named atomic vectors are restored with their names intact.
#'
#' @param x *Source JSON.* `<character(1)>: required`. Either a path to a `.json`
#'   file or a JSON string.
#'
#' @return *`<report>`.* The rebuilt document, ready to render or edit.
#'
#'   **Note:** a `schema_version` outside the readable range
#'   `[.MIN_READABLE, .SCHEMA_VERSION]` aborts with class
#'   `arpillar_error_serialize`.
#'
#' @examples
#' # ---- Example 1: round-trip ----
#' #
#' # Serialize then read back -- the reconstructed report equals the original.
#' r <- report(id = "r1", name = "Demo", pages = list(
#'   page(id = "p1", objects = list(
#'     object(id = "o1", type = "listing", dataset = "ADAE")
#'   ))
#' ))
#' back <- report_from_json(report_to_json(r))
#' identical(back, r)
#'
#' # ---- Example 2: from a file on disk ----
#' #
#' # The same call reads a saved project file.
#' f <- tempfile(fileext = ".json")
#' report_to_json(r, path = f)
#' report_from_json(f)
#'
#' @seealso [report_to_json()] for the inverse.
#' @export
report_from_json <- function(x) {
  if (!is.character(x) || length(x) != 1L || anyNA(x)) {
    cli::cli_abort(
      c(
        "{.arg x} must be a single JSON string or file path.",
        "x" = "You supplied {.obj_type_friendly {x}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  # jsonlite::fromJSON reads a file path or a JSON string directly (it must NOT
  # be a textConnection -- fromJSON wants a binary connection, not a text one).
  doc <- jsonlite::fromJSON(x, simplifyVector = FALSE)

  ver <- doc$schema_version
  if (
    !is.numeric(ver) ||
      length(ver) != 1L ||
      ver < .MIN_READABLE ||
      ver > .SCHEMA_VERSION
  ) {
    cli::cli_abort(
      c(
        "Cannot read this report: unsupported {.arg schema_version}.",
        "x" = "Got {.val {ver}}.",
        "i" = "This reader supports versions {.val {(.MIN_READABLE)}} to {.val {(.SCHEMA_VERSION)}}."
      ),
      class = "arpillar_error_serialize",
      call = rlang::caller_env()
    )
  }

  doc <- .migrate_doc(doc)
  .decode_report(doc)
}

# ---- small internal coercers ----------------------------------------------

#' Coerce a decoded value to a plain (possibly empty) list
#'
#' `jsonlite::fromJSON(simplifyVector = FALSE)` yields `NULL` for an absent key
#' and a list otherwise; a list-typed property needs a list, never `NULL`.
#' @noRd
.as_list <- function(x) {
  if (is.null(x)) list() else as.list(x)
}

#' Coerce a decoded footnotes value to a character vector
#' @noRd
.as_chr <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(character(0))
  }
  vapply(x, as.character, character(1))
}
