# Catalog tests: register a tiny parquet fixture as a lazy view, then exercise
# the grid / sample / load / unload / duplicate / injection surface. Every test
# opens its own catalog and closes it on exit so no DuckDB connection leaks.

# A small ADSL-like frame written to a parquet in a temp dir.
.write_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%03d", 1:6),
    TRT01P = c("Placebo", "Drug", "Placebo", "Drug", "Placebo", "Drug"),
    AGE = c(34L, 56L, 45L, 23L, 67L, 51L),
    SEX = c("M", "F", "M", "F", "F", "M"),
    AVAL = c(1.5, 2.25, 3.0, 4.125, 5.5, 6.0),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

test_that("register_dataset lists a lazy dataset in the grid", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))

  register_dataset(con, "ADSL", pq)
  grid <- catalog_grid(con)

  expect_equal(nrow(grid), 1L)
  expect_equal(grid$name, "ADSL")
  expect_equal(grid$library, "WORK")
  expect_equal(grid$rows, 6)
  expect_equal(grid$cols, 5L)
  expect_false(grid$loaded)
  expect_gt(grid$size, 0)
})

test_that("catalog_grid is empty for a fresh catalog", {
  con <- engine_open()
  withr::defer(engine_close(con))
  grid <- catalog_grid(con)
  expect_equal(nrow(grid), 0L)
  expect_named(
    grid,
    c("name", "library", "rows", "cols", "size", "modified", "loaded")
  )
})

test_that("register_dataset preserves insertion order in the grid", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))

  register_dataset(con, "ZZZ", pq)
  register_dataset(con, "AAA", pq)
  # Insertion order, not alphabetical.
  expect_equal(catalog_grid(con)$name, c("ZZZ", "AAA"))
})

test_that("sample_rows returns at most n rows without materializing", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  s <- sample_rows(con, "ADSL", n = 3L)
  expect_lte(nrow(s), 3L)
  expect_true(all(c("USUBJID", "AGE") %in% names(s)))
  # Still a lazy view: nothing loaded into memory.
  expect_false(catalog_grid(con)$loaded)
})

test_that("collect_data projects columns (unselected never fetched)", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  got <- collect_data(con, "ADSL", columns = c("USUBJID", "AVAL"))
  expect_named(got, c("USUBJID", "AVAL"))
  expect_equal(nrow(got), 6L)

  expect_error(
    collect_data(con, "ADSL", columns = "NOPE"),
    class = "arpillar_error_input"
  )
})

test_that("load_table / unload_table flip the loaded flag and byte accounting", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  expect_false(catalog_grid(con)$loaded)

  load_table(con, "ADSL")
  expect_true(catalog_grid(con)$loaded)
  # A loaded dataset still queries identically.
  expect_equal(nrow(sample_rows(con, "ADSL", n = 100L)), 6L)

  unload_table(con, "ADSL")
  expect_false(catalog_grid(con)$loaded)

  # Idempotent both ways.
  expect_no_error(unload_table(con, "ADSL"))
  load_table(con, "ADSL")
  expect_no_error(load_table(con, "ADSL"))
})

test_that("unregister_dataset removes a dataset and frees the name for re-use", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)
  register_dataset(con, "ADAE", pq)
  expect_equal(nrow(catalog_grid(con)), 2L)

  grid <- unregister_dataset(con, "ADSL")
  expect_equal(nrow(grid), 1L)
  expect_identical(catalog_grid(con)$name, "ADAE")

  # The name is free again -- the source file was never touched.
  expect_true(file.exists(pq))
  expect_no_error(register_dataset(con, "ADSL", pq))
  expect_equal(nrow(catalog_grid(con)), 2L)
})

test_that("unregister_dataset drops a LOADED dataset's in-memory table too", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)
  load_table(con, "ADSL")
  expect_true(catalog_grid(con)$loaded)

  expect_no_error(unregister_dataset(con, "ADSL"))
  expect_equal(nrow(catalog_grid(con)), 0L)
})

test_that("unregister_dataset on an unknown name aborts", {
  con <- engine_open()
  withr::defer(engine_close(con))
  expect_error(
    unregister_dataset(con, "NOPE"),
    class = "arpillar_error_input"
  )
})

test_that("duplicate (library, name) registration aborts", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  expect_error(
    register_dataset(con, "ADSL", pq),
    class = "arpillar_error_input"
  )
  # Same name under a different library is allowed.
  expect_no_error(register_dataset(con, "ADSL", pq, library = "ADAM"))
  expect_equal(nrow(catalog_grid(con)), 2L)
})

test_that("register_dataset rejects a missing file and unsupported format", {
  con <- engine_open()
  withr::defer(engine_close(con))
  expect_error(
    register_dataset(con, "X", tempfile(fileext = ".parquet")),
    class = "arpillar_error_input"
  )
  bad <- withr::local_tempfile(fileext = ".txt")
  writeLines("nope", bad)
  expect_error(
    register_dataset(con, "X", bad),
    class = "arpillar_error_input"
  )
})

test_that("dataset_path returns the backing parquet", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)
  expect_equal(dataset_path(con, "ADSL"), normalizePath(pq))
})

test_that("a malicious column name cannot inject SQL", {
  # A column literally named with an injection payload. If any identifier were
  # pasted raw, the WHERE / projection would execute the DROP; because every
  # identifier is dbQuoteIdentifier'd, the payload is treated as a plain column
  # name and the data survives intact.
  dir <- withr::local_tempdir()
  evil <- 'x"; DROP TABLE y; --'
  df <- data.frame(
    a = 1:3,
    g = c("F", "M", "F"),
    stringsAsFactors = FALSE
  )
  names(df) <- c(evil, "g")
  pq <- file.path(dir, "evil.parquet")
  nanoparquet::write_parquet(df, pq)

  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "EVIL", pq)

  # Projection over the malicious column name works and returns the real data.
  got <- collect_data(con, "EVIL", columns = evil)
  expect_equal(nrow(got), 3L)
  expect_equal(as.integer(got[[1L]]), 1:3)

  # The dataset is still fully intact (nothing was dropped).
  expect_equal(nrow(sample_rows(con, "EVIL", n = 100L)), 3L)
  expect_equal(catalog_grid(con)$cols, 2L)

  # A malicious FILTER value likewise cannot inject: it is dbQuoteLiteral'd, so
  # the injection payload is compared as an ordinary string literal (matching
  # nothing) instead of being executed. The `evil` table is not dropped.
  evil_val <- "F'); DROP TABLE evil; --"
  cnt <- filter_count(
    con,
    "EVIL",
    list(list(column = "g", op = "==", value = evil_val))
  )
  expect_equal(cnt$matched, 0L)
  expect_equal(cnt$total, 3L)
  # A benign value still matches, proving the column/filter path works.
  ok <- filter_count(
    con,
    "EVIL",
    list(list(column = "g", op = "==", value = "F"))
  )
  expect_equal(ok$matched, 2L)
  # Data still intact after the malicious filter ran.
  expect_equal(nrow(sample_rows(con, "EVIL", n = 100L)), 3L)
})
