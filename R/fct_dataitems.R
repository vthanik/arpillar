# Lazy, pushed-down column introspection over a registered dataset's view.
#
# Every helper here is metadata-only or a pushed-down aggregate query -- none
# pulls a full column into R (the audit flagged the predecessor's
# `column_precision` as the one helper that did; here it pushes a
# MAX(length(split_part(...))) probe into DuckDB instead). All identifiers go
# through `DBI::dbQuoteIdentifier` and all literals through
# `DBI::dbQuoteLiteral`, so a malicious column name or filter value cannot
# inject SQL.

# ---- data_items -----------------------------------------------------------

#' Classify a dataset's columns (metadata only)
#'
#' Reads a registered dataset's column types from DuckDB's `DESCRIBE` -- no data
#' is scanned -- and classifies each column for the role surface: a numeric SQL
#' type becomes `"measure"`, a date/time type `"date"`, everything else
#' `"category"`. Distinct counts are deliberately NOT computed here (they stay
#' lazy, filled on demand by [distinct_values()] only for the columns a picker
#' opens).
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<data.frame>`.* One row per column: `name`, `type`
#'   (`"measure"`/`"category"`/`"date"`), `sql_type` (the raw DuckDB type), and
#'   `label` -- the column's display label from the 'artoo' Dataset-JSON
#'   sidecar riding the parquet file's key-value metadata, or `NA` for a
#'   foreign parquet with no sidecar (xpt/json mounts are converted through
#'   'artoo', so they always carry one).
#'
#' @examples
#' # ---- Example 1: classify a small clinical frame ----
#' #
#' # Numeric columns become measures, the date becomes a date, the rest
#' # categories.
#' df <- data.frame(
#'   USUBJID = c("S1", "S2"),
#'   TRT01P = c("A", "B"),
#'   AGE = c(34L, 56L),
#'   AVAL = c(1.5, 2.5),
#'   RFSTDTC = as.Date(c("2020-01-01", "2020-02-01"))
#' )
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' data_items(con, "ADSL")[, c("name", "type", "sql_type")]
#' engine_close(con)
#'
#' @seealso [distinct_values()] for the lazy value query; [detect_structure()]
#'   for the ADaM structure heuristic.
#' @export
data_items <- function(con, name, library = "WORK") {
  .check_catalog(con)
  entry <- .require_entry(con, name, library)
  qview <- DBI::dbQuoteIdentifier(con@con, entry$view_name)
  desc <- DBI::dbGetQuery(con@con, paste0("DESCRIBE SELECT * FROM ", qview))
  sql_type <- desc$column_type
  type <- vapply(sql_type, .classify_type, character(1))
  labels <- .sidecar_labels(entry$parquet_path)
  data.frame(
    name = desc$column_name,
    type = type,
    sql_type = sql_type,
    label = unname(labels[desc$column_name]),
    stringsAsFactors = FALSE
  )
}

#' Column labels from the 'artoo' Dataset-JSON sidecar embedded in a parquet
#' file's key-value metadata (key `"metadata_json"`, labels at
#' `columns[].label`), as a named character vector. Empty when the file is
#' foreign (no sidecar), unreadable, or malformed -- a label pass reads only
#' the file footer and can never fail a catalog operation.
#' @noRd
.sidecar_labels <- function(path) {
  none <- stats::setNames(character(0), character(0))
  tryCatch(
    {
      md <- nanoparquet::read_parquet_metadata(path)
      kv <- md$file_meta_data$key_value_metadata
      tbl <- if (is.null(kv) || length(kv) == 0L) NULL else kv[[1L]]
      if (is.null(tbl) || !"metadata_json" %in% tbl$key) {
        return(none)
      }
      raw <- tbl$value[tbl$key == "metadata_json"][[1L]]
      cols <- jsonlite::fromJSON(raw, simplifyVector = FALSE)$columns
      if (is.null(cols)) {
        return(none)
      }
      nms <- vapply(
        cols,
        function(cl) as.character(cl$name %||% NA_character_)[[1L]],
        character(1)
      )
      lbs <- vapply(
        cols,
        function(cl) as.character(cl$label %||% NA_character_)[[1L]],
        character(1)
      )
      keep <- !is.na(nms) & nzchar(nms) & !is.na(lbs) & nzchar(lbs)
      stats::setNames(lbs[keep], nms[keep])
    },
    error = function(e) none
  )
}

# ---- distinct_values ------------------------------------------------------

#' Distinct values of a column (pushed down)
#'
#' A pushed-down `SELECT DISTINCT ... LIMIT` over the dataset's view -- the whole
#' column is never read into R. Populates a value picker (e.g. `PARAMCD`
#' choices) lazily.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param column *Column to enumerate.* `<character(1)>: required`. Must exist.
#' @param limit *Value cap.* `<integer(1)>: default 100L`. At most this many
#'   distinct values come back.
#' @param include_missing *Offer missing as a value.* `<logical(1)>: default
#'   FALSE`. When `TRUE`, a `NA` is appended (sorted last) if the column has any
#'   `NULL`s, so a value picker can present "missing" as a selectable item. When
#'   `FALSE`, only non-missing values are returned.
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<character>`.* The sorted distinct values, as character; includes a
#'   trailing `NA` when `include_missing = TRUE` and the column has missings;
#'   `character(0)` when the column is empty (or all-missing with
#'   `include_missing = FALSE`).
#'
#' @examples
#' # ---- Example 1: enumerate a parameter column ----
#' #
#' # Duplicated values collapse; the result is sorted and capped by `limit`.
#' df <- data.frame(PARAMCD = c("SYSBP", "DIABP", "SYSBP", "PULSE"))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADVS", pq)
#' distinct_values(con, "ADVS", "PARAMCD")
#' engine_close(con)
#'
#' @seealso [value_counts()] for per-value counts.
#' @export
distinct_values <- function(
  con,
  name,
  column,
  limit = 100L,
  include_missing = FALSE,
  library = "WORK"
) {
  .check_catalog(con)
  entry <- .require_entry(con, name, library)
  .require_column(con@con, entry$view_name, column, rlang::caller_env())
  qview <- DBI::dbQuoteIdentifier(con@con, entry$view_name)
  qcol <- DBI::dbQuoteIdentifier(con@con, column)
  qlim <- DBI::dbQuoteLiteral(con@con, as.integer(limit))
  # Drop the NOT NULL guard when the caller wants missing offered; NULLS LAST
  # keeps the (Missing) token at the end of the list rather than crowding out
  # real values under the LIMIT.
  where <- if (include_missing) "" else paste0(" WHERE ", qcol, " IS NOT NULL")
  sql <- paste0(
    "SELECT DISTINCT ",
    qcol,
    " AS v FROM ",
    qview,
    where,
    " ORDER BY ",
    qcol,
    " NULLS LAST LIMIT ",
    qlim
  )
  as.character(DBI::dbGetQuery(con@con, sql)$v)
}

# ---- value_counts ---------------------------------------------------------

#' Per-value row counts of a column (pushed down)
#'
#' A pushed-down `COUNT(*) ... GROUP BY` over the dataset's view -- no rows are
#' materialized. Drives a "sort levels by frequency" order in the level editor.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param column *Column to count.* `<character(1)>: required`. Must exist.
#' @param include_missing *Count the missing bucket.* `<logical(1)>: default
#'   FALSE`. When `TRUE`, the `NULL` rows are counted too and surface as an entry
#'   whose name is `NA` (detect with `is.na(names(x))`).
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<integer>`.* A named integer vector `c(<value> = <count>)`, ordered
#'   by descending count then value; a trailing `NA`-named entry when
#'   `include_missing = TRUE` and the column has missings; `integer(0)` when the
#'   column is empty.
#'
#' @examples
#' # ---- Example 1: frequency of each level ----
#' #
#' # WHITE is most frequent, so it sorts first.
#' df <- data.frame(RACE = c("WHITE", "WHITE", "ASIAN", "WHITE", "BLACK"))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' value_counts(con, "ADSL", "RACE")
#' engine_close(con)
#'
#' @seealso [distinct_values()] for the unsorted value set.
#' @export
value_counts <- function(
  con,
  name,
  column,
  include_missing = FALSE,
  library = "WORK"
) {
  .check_catalog(con)
  entry <- .require_entry(con, name, library)
  .require_column(con@con, entry$view_name, column, rlang::caller_env())
  qview <- DBI::dbQuoteIdentifier(con@con, entry$view_name)
  qcol <- DBI::dbQuoteIdentifier(con@con, column)
  where <- if (include_missing) "" else paste0(" WHERE ", qcol, " IS NOT NULL")
  sql <- paste0(
    "SELECT ",
    qcol,
    " AS v, COUNT(*) AS n FROM ",
    qview,
    where,
    " GROUP BY ",
    qcol,
    " ORDER BY n DESC, ",
    qcol,
    " NULLS LAST"
  )
  res <- DBI::dbGetQuery(con@con, sql)
  stats::setNames(as.integer(res$n), as.character(res$v))
}

# ---- filter_count ---------------------------------------------------------

#' Row count after applying structured filters (pushed down)
#'
#' Compiles a structured filter list to an injection-safe `WHERE` fragment and
#' returns `SELECT count(*)` after applying it -- a single pushed-down aggregate,
#' no rows read. Drives the live "matches N of M rows" badge as a filter is
#' built. An unknown or empty predicate is dropped (not an error), so a
#' half-built filter counts as if that clause were absent.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param filters *Structured filters.* `<list>: required`. A list of predicates,
#'   each `list(column=, op=, value=)`. Supported `op`: `"=="`, `"!="`, `"%in%"`,
#'   `">"`, `"<"`, `">="`, `"<="`, `"is.na"`, `"not.na"`. Predicates are ANDed; a
#'   predicate with an unknown column or unknown op is dropped.
#'
#'   **Selecting missing.** SQL `IN`/`=` never match `NULL`, so to include missing
#'   rows *as well as* matched values, add `include_missing = TRUE` to the
#'   predicate (or put `NA` in its `value`); the clause becomes
#'   `(<match>) OR <col> IS NULL`. `"is.na"` selects only missing; `"not.na"`
#'   excludes it.
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<list>`.* `list(matched = <integer(1)>, total = <integer(1)>)`.
#'
#' @examples
#' # ---- Example 1: count how many rows a filter keeps ----
#' #
#' # Two of the five subjects are female.
#' df <- data.frame(USUBJID = sprintf("S%02d", 1:5), SEX = c("M", "F", "M", "F", "M"))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' filter_count(con, "ADSL", list(list(column = "SEX", op = "==", value = "F")))
#' engine_close(con)
#'
#' @seealso [value_counts()] for the categorical choices a filter offers.
#' @export
filter_count <- function(con, name, filters = list(), library = "WORK") {
  .check_catalog(con)
  entry <- .require_entry(con, name, library)
  qview <- DBI::dbQuoteIdentifier(con@con, entry$view_name)
  total <- DBI::dbGetQuery(
    con@con,
    paste0("SELECT count(*) AS n FROM ", qview)
  )$n
  known <- DBI::dbGetQuery(
    con@con,
    paste0("DESCRIBE SELECT * FROM ", qview)
  )$column_name
  where <- .filter_sql(filters, known, con@con)
  matched <- if (nzchar(where)) {
    DBI::dbGetQuery(
      con@con,
      paste0("SELECT count(*) AS n FROM ", qview, " WHERE ", where)
    )$n
  } else {
    total
  }
  list(matched = as.integer(matched), total = as.integer(total))
}

# ---- column_precision -----------------------------------------------------

#' Decimal precision of a numeric column (pushed down)
#'
#' The maximum number of decimal places the values of `column` actually use,
#' computed ENTIRELY in DuckDB -- `MAX(length(split_part(CAST(col AS VARCHAR),
#' '.', 2)))` over the view. The full column is never pulled into R (this is the
#' deliberate fix for the predecessor helper that did a `SELECT <col>` with no
#' aggregation and materialized the whole column). A non-numeric or absent column
#' returns `0L`.
#'
#' @details
#' **Pushed down, always.** Precision is an aggregate over the view; only the
#' single scalar result crosses back into R, regardless of the column's length.
#' This is what lets the decimals box seed instantly on wide or tall data.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param column *Column to inspect.* `<character(1)>: required`.
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<integer(1)>`.* Max SIGNIFICANT decimal places observed (trailing
#'   zeros ignored, so a whole-valued `DOUBLE` column rendering `"51.0"` returns
#'   `0L`); `0L` also when the column is absent or non-numeric.
#'
#' @examples
#' # ---- Example 1: precision of integer vs floating columns ----
#' #
#' # AGE is whole numbers (0 decimals); AVAL carries up to three.
#' df <- data.frame(AGE = c(70L, 72L, 68L), AVAL = c(1.5, 2.555, 3.0))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADVS", pq)
#' column_precision(con, "ADVS", "AGE")
#' column_precision(con, "ADVS", "AVAL")
#'
#' # ---- Example 2: a non-numeric or absent column returns 0 ----
#' #
#' # Total: a character column and a missing column both return 0L, so the
#' # caller needs no presence/type guard.
#' column_precision(con, "ADVS", "AGE")
#' column_precision(con, "ADVS", "NOPE")
#' engine_close(con)
#'
#' @seealso [data_items()] for the type classification that gates numeric use.
#' @export
column_precision <- function(con, name, column, library = "WORK") {
  .check_catalog(con)
  entry <- .require_entry(con, name, library)
  qview <- DBI::dbQuoteIdentifier(con@con, entry$view_name)
  desc <- DBI::dbGetQuery(con@con, paste0("DESCRIBE SELECT * FROM ", qview))
  i <- match(column, desc$column_name)
  if (is.na(i) || !.is_numeric_type(desc$column_type[[i]])) {
    return(0L)
  }
  qcol <- DBI::dbQuoteIdentifier(con@con, column)
  # Pushed-down significant-decimal probe: cast to text, take the fractional
  # part after the '.', strip trailing zeros (a whole-valued DOUBLE renders
  # "51.0" -- the ".0" is a storage artifact, not collected precision), measure
  # the remainder, keep the max. Only the scalar returns.
  sql <- paste0(
    "SELECT COALESCE(MAX(length(rtrim(split_part(CAST(",
    qcol,
    " AS VARCHAR), '.', 2), '0'))), 0) AS p FROM ",
    qview
  )
  as.integer(DBI::dbGetQuery(con@con, sql)$p)
}

# ---- column_range ----------------------------------------------------------

#' Min / median / max of a numeric column (pushed down)
#'
#' The three summary landmarks of a measure -- `MIN`, `MEDIAN`, `MAX` --
#' computed entirely in DuckDB over the dataset's view; only the three scalars
#' cross back into R. Drives a variable peek (a one-line distribution preview)
#' in a role editor without materializing the column.
#'
#' @details
#' **Forgiving by contract.** Like [column_precision()], an absent or
#' non-numeric column returns the all-`NA` shape rather than aborting, so a
#' caller needs no presence/type guard. Missing values are ignored by the
#' aggregates; an all-missing column also returns all-`NA`.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param column *Column to summarize.* `<character(1)>: required`.
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<list>`.* `list(min, median, max)`, each `<numeric(1)>`; all
#'   `NA_real_` when the column is absent, non-numeric, or all-missing.
#'
#' @examples
#' # ---- Example 1: landmarks of a measure ----
#' #
#' # Three scalars come back; the column itself never leaves DuckDB.
#' df <- data.frame(AGE = c(70, 82, 68, 75, NA), SEX = c("M", "F", "M", "F", "M"))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' column_range(con, "ADSL", "AGE")
#'
#' # ---- Example 2: a non-numeric or absent column returns the NA shape ----
#' #
#' # No guard needed at the call site -- the contract mirrors
#' # column_precision().
#' column_range(con, "ADSL", "SEX")
#' engine_close(con)
#'
#' @seealso [column_precision()] for the decimal-places probe;
#'   [value_counts()] for the categorical peek.
#' @export
column_range <- function(con, name, column, library = "WORK") {
  .check_catalog(con)
  entry <- .require_entry(con, name, library)
  qview <- DBI::dbQuoteIdentifier(con@con, entry$view_name)
  desc <- DBI::dbGetQuery(con@con, paste0("DESCRIBE SELECT * FROM ", qview))
  i <- match(column, desc$column_name)
  none <- list(min = NA_real_, median = NA_real_, max = NA_real_)
  if (is.na(i) || !.is_numeric_type(desc$column_type[[i]])) {
    return(none)
  }
  qcol <- DBI::dbQuoteIdentifier(con@con, column)
  sql <- paste0(
    "SELECT MIN(",
    qcol,
    ") AS lo, MEDIAN(",
    qcol,
    ") AS mid, MAX(",
    qcol,
    ") AS hi FROM ",
    qview
  )
  res <- DBI::dbGetQuery(con@con, sql)
  list(
    min = as.numeric(res$lo),
    median = as.numeric(res$mid),
    max = as.numeric(res$hi)
  )
}

# ---- structure heuristic --------------------------------------------------

#' Classify a dataset's ADaM structure (name-only heuristic)
#'
#' A deliberately lightweight classifier keyed on COLUMN NAMES (never data
#' values), sorting a dataset into one of four structures so the report builder
#' can adapt its role surface. `ADSL` (or a subject-key-only frame) is
#' `"subject"`; a `PARAMCD` column marks `"bds"`; a `*TERM` / `*DECOD` column
#' marks `"occurrence"`; everything else is `"generic"`.
#'
#' @details
#' **Heuristic, with an escape hatch.** This is a name-based guess and can be
#' wrong -- a non-ADaM frame carrying a stray `PARAMCD` reads as BDS. Pass
#' `override` (the builder's structure pill) to force any valid value; a valid
#' override always wins.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()]. Used both to read columns and as a weak tie-breaker
#'   (an `ADSL` name forces `"subject"`).
#' @param override *Forced structure.* `<character(1)> | NULL: default NULL`. One
#'   of `"subject"`, `"bds"`, `"occurrence"`, `"generic"`. **Wins** over the
#'   heuristic when valid; anything else is ignored.
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<character(1)>`.* One of `"subject"`, `"bds"`, `"occurrence"`,
#'   `"generic"`.
#'
#' @examples
#' # ---- Example 1: an ADSL is subject-level, a PARAMCD frame is BDS ----
#' #
#' # Classification is structural (named columns), never value-sniffed.
#' adsl <- data.frame(USUBJID = "S1", AGE = 40, SEX = "M")
#' advs <- data.frame(USUBJID = "S1", PARAMCD = "SYSBP", AVAL = 120)
#' p1 <- tempfile(fileext = ".parquet")
#' p2 <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(adsl, p1)
#' nanoparquet::write_parquet(advs, p2)
#' con <- engine_open()
#' register_dataset(con, "ADSL", p1)
#' register_dataset(con, "ADVS", p2)
#' detect_structure(con, "ADSL")
#' detect_structure(con, "ADVS")
#'
#' # ---- Example 2: the override pill wins ----
#' #
#' # A valid override forces the structure regardless of the heuristic.
#' detect_structure(con, "ADSL", override = "bds")
#' engine_close(con)
#'
#' @seealso [is_bds()] for the boolean shorthand.
#' @export
detect_structure <- function(con, name, override = NULL, library = "WORK") {
  .check_catalog(con)
  valid <- c("subject", "bds", "occurrence", "generic")
  if (!is.null(override) && length(override) == 1L && override %in% valid) {
    return(override)
  }
  items <- data_items(con, name, library)
  cols <- toupper(items$name)
  nm <- toupper(name)

  # ADSL is subject-level by CDISC definition -- it never reads as BDS or
  # occurrence even if a stray topic column rides along.
  if (nm == "ADSL") {
    return("subject")
  }
  if ("PARAMCD" %in% cols) {
    return("bds")
  }
  if (any(grepl("(TERM|DECOD)$", cols))) {
    return("occurrence")
  }
  if (any(c("USUBJID", "SUBJID") %in% cols)) {
    return("subject")
  }
  "generic"
}

#' Is a dataset BDS-shaped?
#'
#' Boolean shorthand over [detect_structure()]: `TRUE` when the dataset
#' classifies as `"bds"`. The builder uses it to decide whether to offer a
#' by-parameter summary.
#'
#' @inheritParams detect_structure
#'
#' @return *`<logical(1)>`.* `TRUE` when [detect_structure()] returns `"bds"`.
#'
#' @examples
#' # ---- Example 1: a PARAMCD frame is BDS, an ADSL is not ----
#' #
#' # Structural detection: the parameter spine marks BDS.
#' advs <- data.frame(USUBJID = "S1", PARAMCD = "SYSBP", AVAL = 120)
#' adsl <- data.frame(USUBJID = "S1", AGE = 40)
#' p1 <- tempfile(fileext = ".parquet")
#' p2 <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(advs, p1)
#' nanoparquet::write_parquet(adsl, p2)
#' con <- engine_open()
#' register_dataset(con, "ADVS", p1)
#' register_dataset(con, "ADSL", p2)
#' is_bds(con, "ADVS")
#' is_bds(con, "ADSL")
#' engine_close(con)
#'
#' @seealso [detect_structure()] for the full classifier and the override.
#' @export
is_bds <- function(con, name, override = NULL, library = "WORK") {
  identical(
    detect_structure(con, name, override = override, library = library),
    "bds"
  )
}

# ---- internals: filter compiler -------------------------------------------

#' Compile a structured filter list to an injection-safe WHERE fragment.
#'
#' Each predicate is `list(column=, op=, value=)`. Identifiers are quoted with
#' `dbQuoteIdentifier`, values with `dbQuoteLiteral`, so nothing user-supplied is
#' pasted raw into SQL. Drop-tolerant: a predicate with an unknown column, a
#' missing/unknown op, or (for value ops) no value is skipped rather than erroring
#' -- a half-built filter simply omits that clause. Returns "" when nothing
#' compiles.
#' @noRd
.filter_sql <- function(filters, known_cols, dbcon) {
  if (length(filters) == 0L) {
    return("")
  }
  clauses <- vapply(
    filters,
    function(f) .filter_one(f, known_cols, dbcon),
    character(1)
  )
  clauses <- clauses[nzchar(clauses)]
  if (length(clauses) == 0L) {
    return("")
  }
  paste(clauses, collapse = " AND ")
}

#' Compile one predicate; "" when it cannot (drop-tolerant).
#'
#' Missing handling: SQL `IN`/`=` never match `NULL`, so "select missing as well"
#' cannot be a value in the list. A predicate opts in with `include_missing =
#' TRUE`, or by carrying an `NA` in its `value`; the compiled clause is then
#' `(<match>) OR <col> IS NULL`. `is.na`/`not.na` are the pure missing/present ops.
#' @noRd
.filter_one <- function(f, known_cols, dbcon) {
  if (!is.list(f) || is.null(f$column) || is.null(f$op)) {
    return("")
  }
  col <- f$column
  op <- f$op
  if (!col %in% known_cols) {
    return("")
  }
  qcol <- DBI::dbQuoteIdentifier(dbcon, col)

  # Nullary ops: no value needed.
  if (identical(op, "is.na")) {
    return(paste0(qcol, " IS NULL"))
  }
  if (identical(op, "not.na")) {
    return(paste0(qcol, " IS NOT NULL"))
  }

  # "Select missing as well": an explicit include_missing flag OR an NA in the
  # value set adds `OR col IS NULL`. Real (non-NA) values drive the match clause.
  val <- f$value
  include_missing <- isTRUE(f$include_missing) || anyNA(val)
  reals <- val[!is.na(val)]
  if (length(reals) == 0L && !include_missing) {
    return("")
  }

  clause <- ""
  if (identical(op, "%in%")) {
    if (length(reals) > 0L) {
      lits <- vapply(
        reals,
        function(v) as.character(DBI::dbQuoteLiteral(dbcon, v)),
        character(1)
      )
      clause <- paste0(qcol, " IN (", paste(lits, collapse = ", "), ")")
    }
  } else {
    sqlop <- switch(
      op,
      "==" = "=",
      "!=" = "<>",
      ">" = ">",
      "<" = "<",
      ">=" = ">=",
      "<=" = "<=",
      NULL
    )
    if (is.null(sqlop)) {
      return("")
    }
    if (length(reals) > 0L) {
      qval <- DBI::dbQuoteLiteral(dbcon, reals[[1L]])
      clause <- paste0(qcol, " ", sqlop, " ", qval)
    }
  }

  if (include_missing) {
    null_clause <- paste0(qcol, " IS NULL")
    clause <- if (nzchar(clause)) {
      paste0("(", clause, " OR ", null_clause, ")")
    } else {
      null_clause
    }
  }
  clause
}

# ---- internals: filter-expression compiler --------------------------------

#' Compile a study-config filter STRING to structured predicates.
#'
#' Turns an analysis set's `filter` expression (e.g. `SAFFL == "Y" & AGE >=
#' 18`) into the `list(column, op, value)` predicates `.filter_one()` already
#' consumes. Parses with `str2lang()` and walks the AST -- nothing is `eval`'d,
#' so a study-supplied string can never smuggle a function call into SQL. An
#' empty / blank / NULL / NA input is "no filter" (`list()`). An unsupported
#' operator, a non-column left side, a non-literal right side, or a malformed
#' expression is a CLASSED ERROR, never a silent drop -- silent dropping is the
#' exact failure mode this guards (a typo'd set filter would look applied but
#' never scope the population), mirroring `test-presets.R`'s op-vocabulary pin.
#' @noRd
.compile_filter <- function(expr, call = rlang::caller_env()) {
  if (
    is.null(expr) ||
      !is.character(expr) ||
      length(expr) != 1L ||
      is.na(expr) ||
      !nzchar(trimws(expr))
  ) {
    return(list())
  }
  parsed <- tryCatch(str2lang(expr), error = function(e) NULL)
  if (is.null(parsed)) {
    .filter_compile_abort(expr, "it is not a parseable R expression", call)
  }
  .walk_filter_node(parsed, expr, call)
}

#' Walk one filter AST node to a list of predicates; recurse on `&`.
#' @noRd
.walk_filter_node <- function(node, expr, call) {
  if (!is.call(node)) {
    .filter_compile_abort(expr, "it is not a comparison", call)
  }
  head <- as.character(node[[1L]])
  if (identical(head, "(")) {
    return(.walk_filter_node(node[[2L]], expr, call))
  }
  if (head %in% c("&", "&&")) {
    return(c(
      .walk_filter_node(node[[2L]], expr, call),
      .walk_filter_node(node[[3L]], expr, call)
    ))
  }
  if (head %in% c("==", "!=", "<", ">", "<=", ">=", "%in%")) {
    return(list(list(
      column = .filter_lhs_col(node[[2L]], expr, call),
      op = head,
      value = .filter_rhs_val(node[[3L]], expr, call)
    )))
  }
  .filter_compile_abort(
    expr,
    sprintf("'%s' is not a supported operator", head),
    call
  )
}

#' The left side of a comparison: a bare column symbol, else abort.
#' @noRd
.filter_lhs_col <- function(node, expr, call) {
  if (!is.symbol(node)) {
    .filter_compile_abort(
      expr,
      "the left side of a comparison must be a column name",
      call
    )
  }
  as.character(node)
}

#' The right side of a comparison: an atomic literal, a `c(...)` of literals,
#' or a signed number. A symbol (column-to-column) or any other call aborts --
#' no eval, so only these literal shapes are accepted.
#' @noRd
.filter_rhs_val <- function(node, expr, call) {
  if (is.atomic(node) && length(node) == 1L) {
    return(node)
  }
  if (is.call(node)) {
    head <- as.character(node[[1L]])
    if (identical(head, "c")) {
      vals <- lapply(
        as.list(node)[-1L],
        .filter_rhs_val,
        expr = expr,
        call = call
      )
      return(unlist(vals, use.names = FALSE))
    }
    if (head %in% c("-", "+") && length(node) == 2L) {
      inner <- .filter_rhs_val(node[[2L]], expr, call)
      if (is.numeric(inner)) {
        return(if (identical(head, "-")) -inner else inner)
      }
    }
  }
  .filter_compile_abort(
    expr,
    "the right side of a comparison must be a literal value",
    call
  )
}

#' Classed abort for a filter that cannot be compiled.
#' @noRd
.filter_compile_abort <- function(expr, reason, call) {
  cli::cli_abort(
    c(
      "Cannot compile the population filter {.val {expr}}.",
      "x" = "{reason}.",
      "i" = "Use ==, !=, <, >, <=, >=, %in%, or & (to combine predicates)."
    ),
    class = "arpillar_error_input",
    call = call
  )
}

# ---- internals: type + column guards --------------------------------------

#' Classify a DuckDB SQL type to measure / date / category.
#' @noRd
.classify_type <- function(type) {
  if (.is_numeric_type(type)) {
    return("measure")
  }
  if (.is_temporal_type(type)) {
    return("date")
  }
  "category"
}

#' Is a DuckDB column type numeric (a measure)?
#' @noRd
.is_numeric_type <- function(type) {
  t <- toupper(type)
  numeric_types <- c(
    "TINYINT",
    "SMALLINT",
    "INTEGER",
    "BIGINT",
    "HUGEINT",
    "UTINYINT",
    "USMALLINT",
    "UINTEGER",
    "UBIGINT",
    "UHUGEINT",
    "FLOAT",
    "REAL",
    "DOUBLE"
  )
  t %in% numeric_types || grepl("^DECIMAL", t)
}

#' Is a DuckDB column type a date/time?
#' @noRd
.is_temporal_type <- function(type) {
  t <- toupper(type)
  grepl("^DATE|^TIME|^TIMESTAMP", t)
}

#' Abort unless `column` exists in the view.
#' @noRd
.require_column <- function(dbcon, view, column, call) {
  qview <- DBI::dbQuoteIdentifier(dbcon, view)
  known <- DBI::dbGetQuery(
    dbcon,
    paste0("DESCRIBE SELECT * FROM ", qview)
  )$column_name
  if (!column %in% known) {
    cli::cli_abort(
      c(
        "Unknown column.",
        "x" = "{.val {column}} is not in the dataset."
      ),
      class = "arpillar_error_input",
      call = call
    )
  }
  invisible(column)
}
