# The DuckDB-backed dataset catalog.
#
# A catalog owns ONE DuckDB connection plus a small mutable metadata registry
# (an R environment keyed by "<library>::<name>"). Registering a dataset creates
# a lazy DuckDB VIEW over its parquet source -- no rows are materialized into R
# or into memory. Only `load_table()` promotes a view to an in-memory DuckDB
# table. Every identifier flows through `DBI::dbQuoteIdentifier` and every
# literal through `DBI::dbQuoteString`/`dbQuoteLiteral`; no user input is ever
# pasted raw into SQL (see the injection test).
#
# The registry is an environment (not an S7 property) deliberately: DuckDB
# registration is inherently side-effecting stateful work, and an environment
# gives the catalog reference semantics so a single handle threads through the
# app without set_props() churn on every register/load.

# ---- catalog handle -------------------------------------------------------

#' @importFrom S7 new_class new_property class_list
NULL

#' A DuckDB catalog handle
#'
#' The object returned by [engine_open()]. It bundles a live DBI/DuckDB
#' connection with a mutable metadata registry (an environment) tracking one
#' entry per registered dataset. You rarely construct one directly -- open a
#' catalog with [engine_open()] and close it with [engine_close()].
#'
#' @param con *Live DuckDB connection.* `<DBIConnection>: required`. The
#'   in-process DuckDB connection every query runs against.
#' @param registry *Metadata registry.* `<environment>: required`. Keyed by
#'   `"<library>::<name>"`; each value is a one-row list of dataset metadata.
#'
#' @return *`catalog` S7 object.*
#' @seealso [engine_open()], [engine_close()], [register_dataset()].
#' @export
catalog <- S7::new_class(
  "catalog",
  package = "arpillar",
  properties = list(
    con = S7::new_property(S7::class_any, default = NULL),
    registry = S7::new_property(
      S7::class_environment,
      default = quote(new.env(parent = emptyenv()))
    )
  )
)

# ---- open / close ---------------------------------------------------------

#' Open a DuckDB-backed catalog
#'
#' Opens an in-process DuckDB connection and returns a [catalog] handle wrapping
#' it plus an empty metadata registry. Register datasets with [register_dataset()]
#' and always release the connection with [engine_close()] when done.
#'
#' @param dbdir *Database location.* `<character(1)>: default ":memory:"`. Where
#'   DuckDB keeps its database; the default is an in-memory database, so nothing
#'   touches disk except the parquet files a dataset reads through.
#'
#' @return *`<catalog>`.* An open catalog handle. Close it with [engine_close()].
#'
#' @examples
#' # ---- Example 1: open, inspect, close ----
#' #
#' # A fresh catalog has an empty grid. `engine_close()` releases the DuckDB
#' # connection; always pair it with the open (here via `withr::defer()`).
#' con <- engine_open()
#' nrow(catalog_grid(con))
#' engine_close(con)
#'
#' # ---- Example 2: register a parquet, then close ----
#' #
#' # Registering a dataset creates a lazy view; the grid then lists it.
#' df <- data.frame(USUBJID = c("S1", "S2"), AGE = c(34L, 56L))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' catalog_grid(con)[, c("name", "rows", "loaded")]
#' engine_close(con)
#'
#' @seealso [engine_close()] for the paired teardown; [register_dataset()] to
#'   add a dataset.
#' @export
engine_open <- function(dbdir = ":memory:") {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = dbdir)
  catalog(con = con, registry = new.env(parent = emptyenv()))
}

#' Close a catalog's DuckDB connection
#'
#' Disconnects (and shuts down) the DuckDB connection a [catalog] holds. Safe to
#' call on an already-closed catalog -- it is a no-op when the connection is
#' invalid. Pair it with every [engine_open()], typically via `withr::defer()` or
#' an `onStop()` handler.
#'
#' @param con *Catalog to close.* `<catalog>: required`. From [engine_open()].
#'
#' @return `NULL`, invisibly.
#'
#' @examples
#' # ---- Example 1: open and close ----
#' #
#' # The idiomatic lifecycle: open, use, close.
#' con <- engine_open()
#' engine_close(con)
#'
#' @seealso [engine_open()].
#' @export
engine_close <- function(con) {
  .check_catalog(con)
  dbcon <- con@con
  if (!is.null(dbcon) && DBI::dbIsValid(dbcon)) {
    DBI::dbDisconnect(dbcon, shutdown = TRUE)
  }
  invisible(NULL)
}

# ---- register -------------------------------------------------------------

#' Register a dataset as a lazy DuckDB view
#'
#' Adds one file to the catalog as a lazy DuckDB VIEW over its parquet -- no rows
#' are read into R or into memory. A `.parquet` file is registered directly; an
#' `.xpt` (SAS transport) or `.json` (Dataset-JSON) file is first converted to a
#' cached parquet through 'artoo' (preserving CDISC labels and formats), and the
#' cache is registered instead, so every source flows through the same
#' lazy-parquet path.
#'
#' @details
#' **Lazy, not materialized.** Registration defines a view and records
#' footer-derived stats (row count, column count, on-disk size). The data stays
#' on disk until an explicit [load_table()] promotes the view to an in-memory
#' table. Introspection ([data_items()], [distinct_values()], [column_precision()],
#' ...) runs as pushed-down SQL against the view.
#'
#' **No duplicates.** A `(library, name)` pair already in the catalog aborts with
#' class `arpillar_error_input`; unregister first to replace it.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. The catalog-visible
#'   name (e.g. `"ADSL"`); combined with `library` it must be unique.
#' @param path *Source file.* `<character(1)>: required`. A `.parquet`, `.xpt`,
#'   or `.json` file that must exist.
#' @param library *Library node.* `<character(1)>: default "WORK"`. The library
#'   tree node the dataset lives under, mirroring a SAS libref.
#'
#' @return *`<data.frame>`.* The catalog grid row for the freshly registered
#'   dataset, invisibly. Call [catalog_grid()] for the whole grid.
#'
#' @examples
#' # ---- Example 1: register a parquet directly ----
#' #
#' # The most common path: a native parquet becomes a lazy view. The returned
#' # row (invisible) carries its rows/cols/size and `loaded = FALSE`.
#' df <- data.frame(USUBJID = c("S1", "S2", "S3"), AVAL = c(1.5, 2.25, 3))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADVS", pq)
#' catalog_grid(con)
#'
#' # ---- Example 2: a second dataset in another library ----
#' #
#' # Name + library together form the key, so the same name can live under two
#' # libraries.
#' register_dataset(con, "ADVS", pq, library = "ADAM")
#' catalog_grid(con)[, c("name", "library")]
#' engine_close(con)
#'
#' @seealso [catalog_grid()] for the listing; [load_table()] to materialize;
#'   [data_items()] for lazy column introspection.
#' @export
register_dataset <- function(con, name, path, library = "WORK") {
  .check_catalog(con)
  .check_scalar_chr(name, "name")
  .check_scalar_chr(path, "path")
  .check_scalar_chr(library, "library")
  if (!file.exists(path)) {
    cli::cli_abort(
      c(
        "Cannot register dataset {.val {name}}.",
        "x" = "No file at {.path {path}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  key <- .registry_key(library, name)
  if (!is.null(con@registry[[key]])) {
    cli::cli_abort(
      c(
        "Dataset already registered.",
        "x" = "{.val {name}} already exists in library {.val {library}}.",
        "i" = "Unregister it first, or register under a different name."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }

  parquet <- .to_parquet(path, name)
  view <- .view_name(library, name)
  .define_view(con@con, view, parquet)

  stats <- .cheap_stats(con@con, view, parquet)
  finfo <- file.info(parquet)
  entry <- list(
    name = name,
    library = library,
    source_path = normalizePath(path, mustWork = FALSE),
    parquet_path = parquet,
    view_name = view,
    n_rows = stats$n_rows,
    n_cols = stats$n_cols,
    disk_bytes = as.double(finfo$size),
    memory_bytes = NA_real_,
    modified = format(finfo$mtime, "%Y-%m-%dT%H:%M:%S"),
    loaded = FALSE,
    # Monotonic registration order, so catalog_grid() lists datasets in the
    # order they were added rather than the environment's alphabetical ls().
    seq = length(ls(con@registry))
  )
  con@registry[[key]] <- entry
  invisible(.grid_row(entry))
}

# ---- grid -----------------------------------------------------------------

#' The catalog as a data frame
#'
#' One row per registered dataset, the listing that drives the Data-mode catalog
#' pane. Reads only cached metadata (no query runs), so it is cheap to call on
#' every reactive tick.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#'
#' @return *`<data.frame>`.* Columns: `name`, `library`, `rows`, `cols`, `size`
#'   (bytes -- in-memory when loaded, on-disk otherwise), `modified`, `loaded`.
#'   Zero rows when the catalog is empty.
#'
#' @examples
#' # ---- Example 1: an empty then a populated grid ----
#' #
#' # Fresh catalogs list nothing; a registration adds a row with `loaded = FALSE`.
#' con <- engine_open()
#' nrow(catalog_grid(con))
#' df <- data.frame(USUBJID = "S1", AGE = 40L)
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' register_dataset(con, "ADSL", pq)
#' catalog_grid(con)
#' engine_close(con)
#'
#' @seealso [register_dataset()] to add rows; [load_table()] which flips the
#'   `loaded` flag and the reported `size`.
#' @export
catalog_grid <- function(con) {
  .check_catalog(con)
  entries <- .registry_entries(con)
  if (length(entries) == 0L) {
    return(.grid_empty())
  }
  do.call(rbind, lapply(entries, .grid_row))
}

# ---- sample / collect -----------------------------------------------------

#' A small sample of a dataset's rows
#'
#' A pushed-down `SELECT * ... LIMIT n` -- never the whole table. Use it to preview
#' a dataset in a grid without materializing it.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param n *Row cap.* `<integer(1)>: default 100L`. At most this many rows come
#'   back.
#' @param library *Library node.* `<character(1)>: default "WORK"`. Disambiguates
#'   a name shared across libraries.
#'
#' @return *`<data.frame>`.* At most `n` rows.
#'
#' @examples
#' # ---- Example 1: preview at most n rows ----
#' #
#' # A 500-row dataset sampled at 5 returns 5 rows -- the parquet is never fully
#' # read.
#' df <- data.frame(USUBJID = sprintf("S%03d", 1:500), AGE = 40:539)
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' nrow(sample_rows(con, "ADSL", n = 5L))
#' engine_close(con)
#'
#' @seealso [collect_data()] for the guarded full pull.
#' @export
sample_rows <- function(con, name, n = 100L, library = "WORK") {
  .check_catalog(con)
  view <- .require_entry(con, name, library)$view_name
  qview <- DBI::dbQuoteIdentifier(con@con, view)
  n <- as.integer(n)
  DBI::dbGetQuery(
    con@con,
    paste0("SELECT * FROM ", qview, " LIMIT ", DBI::dbQuoteLiteral(con@con, n))
  )
}

#' Collect selected columns of a dataset into R
#'
#' The explicit "pull" path: materialize a dataset (or a projection of it) into
#' an R data frame. When `columns` is given, only those columns are fetched -- the
#' projection is pushed into DuckDB, so unselected columns never leave the
#' storage layer (the column-visibility rule). Prefer [sample_rows()] for a
#' preview; use this only when the full values are actually needed downstream.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param columns *Columns to fetch.* `<character> | NULL: default NULL`. `NULL`
#'   fetches every column; a character vector projects to just those (in the
#'   given order). An unknown column aborts with class `arpillar_error_input`.
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<data.frame>`.* Every row, restricted to `columns` when supplied.
#'
#' @examples
#' # ---- Example 1: pull two of three columns ----
#' #
#' # Only USUBJID and AVAL cross into R; AGE is never fetched.
#' df <- data.frame(USUBJID = c("S1", "S2"), AGE = c(40L, 50L), AVAL = c(1.5, 2.5))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADVS", pq)
#' names(collect_data(con, "ADVS", columns = c("USUBJID", "AVAL")))
#' engine_close(con)
#'
#' @seealso [sample_rows()] for a bounded preview.
#' @export
collect_data <- function(con, name, columns = NULL, library = "WORK") {
  .check_catalog(con)
  entry <- .require_entry(con, name, library)
  qview <- DBI::dbQuoteIdentifier(con@con, entry$view_name)
  select <- .projection_sql(
    con@con,
    entry$view_name,
    columns,
    rlang::caller_env()
  )
  DBI::dbGetQuery(con@con, paste0("SELECT ", select, " FROM ", qview))
}

# ---- load / unload --------------------------------------------------------

#' Materialize a dataset into an in-memory DuckDB table
#'
#' Promotes a lazy view to an in-memory DuckDB table of the same name: queries
#' are unchanged but no longer touch the parquet file. Flips the entry's `loaded`
#' flag and records the exact in-memory byte size. Idempotent -- loading an
#' already-loaded dataset is a no-op.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<data.frame>`.* The updated grid row for the dataset, invisibly.
#'
#' @examples
#' # ---- Example 1: load flips the flag and reports memory size ----
#' #
#' # After `load_table()` the grid shows `loaded = TRUE` and an in-memory size.
#' df <- data.frame(x = 1:1000)
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "BIG", pq)
#' load_table(con, "BIG")
#' catalog_grid(con)[, c("name", "loaded")]
#' engine_close(con)
#'
#' @seealso [unload_table()] for the inverse.
#' @export
load_table <- function(con, name, library = "WORK") {
  .check_catalog(con)
  key <- .registry_key(library, name)
  entry <- .require_entry(con, name, library)
  if (isTRUE(entry$loaded)) {
    return(invisible(.grid_row(entry)))
  }
  dbcon <- con@con
  qview <- DBI::dbQuoteIdentifier(dbcon, entry$view_name)
  qpath <- DBI::dbQuoteString(dbcon, entry$parquet_path)

  before <- .in_memory_bytes(dbcon)
  DBI::dbExecute(dbcon, paste0("DROP VIEW IF EXISTS ", qview))
  DBI::dbExecute(
    dbcon,
    paste0(
      "CREATE TABLE ",
      qview,
      " AS SELECT * FROM read_parquet(",
      qpath,
      ")"
    )
  )
  entry$loaded <- TRUE
  entry$memory_bytes <- .in_memory_bytes(dbcon) - before
  con@registry[[key]] <- entry
  invisible(.grid_row(entry))
}

#' Free a dataset's in-memory copy
#'
#' Reverts a loaded dataset to a lazy view over its parquet: the in-memory table
#' is dropped and the view recreated. Clears the `loaded` flag and the tracked
#' in-memory size. Idempotent -- unloading a lazy dataset is a no-op.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<data.frame>`.* The updated grid row for the dataset, invisibly.
#'
#' @examples
#' # ---- Example 1: unload reverts to a lazy view ----
#' #
#' # After unloading, `loaded` is FALSE again and the memory is released.
#' df <- data.frame(x = 1:100)
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "T", pq)
#' load_table(con, "T")
#' unload_table(con, "T")
#' catalog_grid(con)[, c("name", "loaded")]
#' engine_close(con)
#'
#' @seealso [load_table()] for the inverse.
#' @export
unload_table <- function(con, name, library = "WORK") {
  .check_catalog(con)
  key <- .registry_key(library, name)
  entry <- .require_entry(con, name, library)
  if (!isTRUE(entry$loaded)) {
    return(invisible(.grid_row(entry)))
  }
  dbcon <- con@con
  qview <- DBI::dbQuoteIdentifier(dbcon, entry$view_name)
  DBI::dbExecute(dbcon, paste0("DROP TABLE IF EXISTS ", qview))
  .define_view(dbcon, entry$view_name, entry$parquet_path)
  entry$loaded <- FALSE
  entry$memory_bytes <- NA_real_
  con@registry[[key]] <- entry
  invisible(.grid_row(entry))
}

# ---- unregister -----------------------------------------------------------

#' Remove a dataset from the catalog
#'
#' Drops a dataset from the catalog: the backing DuckDB object (a view, or a
#' table when the dataset was materialized by [load_table()]) is dropped and the
#' registry entry is removed, so the name no longer appears in [catalog_grid()]
#' and can be re-registered. The inverse of [register_dataset()].
#'
#' @details
#' **The source file is untouched.** Only the catalog binding is removed -- the
#' original `.parquet` / `.xpt` on disk and any 'artoo' parquet cache remain, so
#' the same file can be registered again. Unregistering frees any in-memory
#' table a prior [load_table()] created.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param library *Library node.* `<character(1)>: default "WORK"`. Disambiguates
#'   a name shared across libraries.
#'
#' @return *`<data.frame>`.* The catalog grid AFTER removal (zero rows once the
#'   last dataset is gone), invisibly.
#'
#' @examples
#' # ---- Example 1: register then unregister ----
#' #
#' # Removing the only dataset leaves an empty catalog; the parquet on disk is
#' # untouched and can be registered again.
#' df <- data.frame(USUBJID = c("S1", "S2"), AGE = c(40L, 55L))
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' nrow(catalog_grid(con))
#' unregister_dataset(con, "ADSL")
#' nrow(catalog_grid(con))
#'
#' # ---- Example 2: re-register the same file ----
#' #
#' # The binding is gone, so the name is free again.
#' register_dataset(con, "ADSL", pq)
#' catalog_grid(con)$name
#' engine_close(con)
#'
#' @seealso [register_dataset()] the inverse; [unload_table()] which only frees
#'   memory while keeping the dataset registered.
#' @export
unregister_dataset <- function(con, name, library = "WORK") {
  .check_catalog(con)
  key <- .registry_key(library, name)
  entry <- .require_entry(con, name, library)
  dbcon <- con@con
  qview <- DBI::dbQuoteIdentifier(dbcon, entry$view_name)
  # A loaded dataset is a TABLE, an unloaded one a VIEW -- drop whichever
  # this entry currently is.
  if (isTRUE(entry$loaded)) {
    DBI::dbExecute(dbcon, paste0("DROP TABLE IF EXISTS ", qview))
  } else {
    DBI::dbExecute(dbcon, paste0("DROP VIEW IF EXISTS ", qview))
  }
  rm(list = key, envir = con@registry)
  invisible(catalog_grid(con))
}

# ---- path -----------------------------------------------------------------

#' The parquet file backing a dataset
#'
#' Returns the on-disk parquet a dataset reads from -- its native parquet, or the
#' parquet cache written when an xpt / Dataset-JSON / sas7bdat source was
#' ingested. An async daemon must open its OWN DuckDB connection to this path
#' (never capturing the app's live connection), so this is the seam that hands a
#' worker the file to read.
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param name *Dataset name.* `<character(1)>: required`. As listed by
#'   [catalog_grid()].
#' @param library *Library node.* `<character(1)>: default "WORK"`.
#'
#' @return *`<character(1)>`.* The parquet path.
#'
#' @examples
#' # ---- Example 1: recover the backing parquet ----
#' #
#' # Hand this path to a worker so it can open its own connection to the file.
#' df <- data.frame(x = 1:3)
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "T", pq)
#' basename(dataset_path(con, "T"))
#' engine_close(con)
#'
#' @seealso [register_dataset()] for what populates the path.
#' @export
dataset_path <- function(con, name, library = "WORK") {
  .check_catalog(con)
  .require_entry(con, name, library)$parquet_path
}

# ---- internals: registry --------------------------------------------------

#' Registry key for a (library, name) pair.
#' @noRd
.registry_key <- function(library, name) {
  paste0(library, "::", name)
}

#' A DuckDB-safe view name for a (library, name) pair.
#'
#' Sanitized to a bare identifier so the view name is legible in DuckDB
#' introspection; the value is STILL quoted at every call site, so sanitizing is
#' cosmetic, not the injection defense.
#' @noRd
.view_name <- function(library, name) {
  raw <- paste0("v_", library, "_", name)
  gsub("[^A-Za-z0-9_]+", "_", raw)
}

#' All registry entries, in registration order.
#' @noRd
.registry_entries <- function(con) {
  keys <- ls(con@registry, sorted = FALSE)
  # ls() returns alphabetical; preserve insertion order via a stored counter.
  entries <- mget(keys, envir = con@registry)
  ord <- order(vapply(entries, function(e) e$seq %||% Inf, numeric(1)))
  entries[ord]
}

#' Resolve a (name, library) to its registry entry, or abort.
#' @noRd
.require_entry <- function(con, name, library) {
  key <- .registry_key(library, name)
  entry <- con@registry[[key]]
  if (is.null(entry)) {
    cli::cli_abort(
      c(
        "Unknown dataset.",
        "x" = "No dataset {.val {name}} in library {.val {library}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  entry
}

# ---- internals: grid rows -------------------------------------------------

#' The empty grid data frame (stable column contract).
#' @noRd
.grid_empty <- function() {
  data.frame(
    name = character(0),
    library = character(0),
    rows = double(0),
    cols = integer(0),
    size = double(0),
    modified = character(0),
    loaded = logical(0),
    stringsAsFactors = FALSE
  )
}

#' One grid row from a registry entry.
#' @noRd
.grid_row <- function(entry) {
  size <- if (isTRUE(entry$loaded) && !is.na(entry$memory_bytes)) {
    entry$memory_bytes
  } else {
    entry$disk_bytes
  }
  data.frame(
    name = entry$name,
    library = entry$library,
    rows = entry$n_rows,
    cols = entry$n_cols,
    size = as.double(size),
    modified = entry$modified %||% NA_character_,
    loaded = entry$loaded,
    stringsAsFactors = FALSE
  )
}

# ---- internals: source conversion + view definition -----------------------

#' Resolve any supported source to a parquet path (converting via artoo).
#'
#' A `.parquet` passes through; `.xpt` / `.json` are read through artoo (lossless
#' labels/formats) and cached as parquet. `.sas7bdat` is NOT supported: artoo
#' provides no sas7bdat reader, so it is rejected rather than routed through a
#' nonexistent function (convert to xpt or parquet upstream).
#' @noRd
.to_parquet <- function(path, name) {
  fmt <- tolower(tools::file_ext(path))
  if (fmt == "parquet") {
    return(normalizePath(path, mustWork = TRUE))
  }
  if (!fmt %in% c("xpt", "json")) {
    cli::cli_abort(
      c(
        "Cannot register dataset {.val {name}}.",
        "x" = "Unsupported file type {.val {fmt}}.",
        "i" = "Import a {.val parquet}, {.val xpt}, or {.val json} file."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  if (!requireNamespace("artoo", quietly = TRUE)) {
    cli::cli_abort(
      c(
        "Cannot ingest {.val {fmt}} source without {.pkg artoo}.",
        "i" = "Install {.pkg artoo} or supply a {.val parquet} file."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  df <- switch(
    fmt,
    xpt = artoo::read_xpt(path),
    json = artoo::read_json(path)
  )
  cache <- tempfile(pattern = "arpillar_", fileext = ".parquet")
  artoo::write_parquet(df, cache)
  normalizePath(cache, mustWork = TRUE)
}

#' Define (or replace) a lazy parquet view.
#' @noRd
.define_view <- function(dbcon, view, path) {
  qview <- DBI::dbQuoteIdentifier(dbcon, view)
  qpath <- DBI::dbQuoteString(dbcon, path)
  DBI::dbExecute(
    dbcon,
    paste0(
      "CREATE OR REPLACE VIEW ",
      qview,
      " AS SELECT * FROM read_parquet(",
      qpath,
      ")"
    )
  )
  invisible(NULL)
}

#' Cheap stats for a view: n_cols via metadata DESCRIBE, n_rows via parquet
#' footer. Neither scans the data.
#' @noRd
.cheap_stats <- function(dbcon, view, path) {
  qview <- DBI::dbQuoteIdentifier(dbcon, view)
  n_cols <- nrow(DBI::dbGetQuery(
    dbcon,
    paste0("DESCRIBE SELECT * FROM ", qview)
  ))
  qpath <- DBI::dbQuoteString(dbcon, path)
  n_rows <- DBI::dbGetQuery(
    dbcon,
    paste0("SELECT num_rows FROM parquet_file_metadata(", qpath, ")")
  )$num_rows
  list(n_cols = as.integer(n_cols), n_rows = as.double(n_rows))
}

#' A pushed-down column projection, injection-safe.
#'
#' `NULL` -> "*"; otherwise a comma list of quoted identifiers. An unknown column
#' aborts (so a projection never silently drops a mistyped name).
#' @noRd
.projection_sql <- function(dbcon, view, columns, call) {
  if (is.null(columns)) {
    return("*")
  }
  qview <- DBI::dbQuoteIdentifier(dbcon, view)
  known <- DBI::dbGetQuery(
    dbcon,
    paste0("DESCRIBE SELECT * FROM ", qview)
  )$column_name
  missing <- setdiff(columns, known)
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Unknown column{cli::qty(missing)}{?s} in projection.",
        "x" = "{cli::qty(missing)}{.val {missing}} {?is/are} not in the dataset."
      ),
      class = "arpillar_error_input",
      call = call
    )
  }
  quoted <- vapply(
    columns,
    function(cn) as.character(DBI::dbQuoteIdentifier(dbcon, cn)),
    character(1)
  )
  paste(quoted, collapse = ", ")
}

#' Bytes held by DuckDB in-memory tables (exact).
#'
#' The IN_MEMORY_TABLE tag of `duckdb_memory()` reports exact bytes; the delta
#' across a CREATE TABLE is that table's materialized size.
#' @noRd
.in_memory_bytes <- function(dbcon) {
  df <- DBI::dbGetQuery(
    dbcon,
    "SELECT memory_usage_bytes FROM duckdb_memory() WHERE tag = 'IN_MEMORY_TABLE'"
  )
  if (nrow(df) == 0L) {
    return(0)
  }
  as.double(df$memory_usage_bytes[[1L]])
}

#' Abort unless `x` is a catalog.
#' @noRd
.check_catalog <- function(con) {
  if (!S7::S7_inherits(con, catalog)) {
    cli::cli_abort(
      c(
        "{.arg con} must be a {.cls catalog}.",
        "x" = "You supplied {.obj_type_friendly {con}}.",
        "i" = "Open one with {.fn engine_open}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  invisible(con)
}
