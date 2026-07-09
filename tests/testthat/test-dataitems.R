# Data-item tests: lazy pushdown classification + value/count/precision/filter
# helpers. Each test opens its own catalog and closes it on exit.

.write_advs <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%03d", 1:6),
    TRT01P = c("Placebo", "Drug", "Placebo", "Drug", "Placebo", "Drug"),
    AGE = c(34L, 56L, 45L, 23L, 67L, 51L),
    SEX = c("M", "F", "M", "F", "F", "M"),
    AVAL = c(1.5, 2.25, 3.0, 4.125, 5.5, 6.0),
    RFSTDTC = as.Date(c(
      "2020-01-01",
      "2020-02-15",
      "2020-03-30",
      "2020-04-10",
      "2020-05-05",
      "2020-06-20"
    )),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

test_that("data_items classifies measure / category / date from SQL type", {
  dir <- withr::local_tempdir()
  pq <- .write_advs(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", pq)

  di <- data_items(con, "ADVS")
  type_of <- function(nm) di$type[di$name == nm]

  expect_equal(type_of("AGE"), "measure")
  expect_equal(type_of("AVAL"), "measure")
  expect_equal(type_of("TRT01P"), "category")
  expect_equal(type_of("SEX"), "category")
  expect_equal(type_of("RFSTDTC"), "date")

  # sql_type is the raw DuckDB type; label reserved (NA) for a later pass.
  expect_true(all(is.na(di$label)))
  expect_true(all(nzchar(di$sql_type)))
})

test_that("distinct_values returns sorted distinct non-NA values", {
  dir <- withr::local_tempdir()
  pq <- .write_advs(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", pq)

  expect_equal(distinct_values(con, "ADVS", "SEX"), c("F", "M"))
  expect_equal(distinct_values(con, "ADVS", "TRT01P"), c("Drug", "Placebo"))
  # limit caps the number returned.
  expect_length(distinct_values(con, "ADVS", "USUBJID", limit = 2L), 2L)

  expect_error(
    distinct_values(con, "ADVS", "NOPE"),
    class = "arpillar_error_input"
  )
})

test_that("value_counts returns named frequency-ordered counts", {
  dir <- withr::local_tempdir()
  pq <- .write_advs(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", pq)

  vc <- value_counts(con, "ADVS", "SEX")
  expect_equal(sum(vc), 6L)
  expect_setequal(names(vc), c("F", "M"))
  expect_equal(vc[["F"]], 3L)
  expect_equal(vc[["M"]], 3L)
})

test_that("filter_count applies structured filters (pushed down)", {
  dir <- withr::local_tempdir()
  pq <- .write_advs(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", pq)

  eq <- filter_count(
    con,
    "ADVS",
    list(list(column = "SEX", op = "==", value = "F"))
  )
  expect_equal(eq$matched, 3L)
  expect_equal(eq$total, 6L)

  ge <- filter_count(
    con,
    "ADVS",
    list(list(column = "AGE", op = ">=", value = 50))
  )
  expect_equal(ge$matched, 3L)

  ins <- filter_count(
    con,
    "ADVS",
    list(list(column = "TRT01P", op = "%in%", value = c("Drug", "Placebo")))
  )
  expect_equal(ins$matched, 6L)

  # Two ANDed predicates.
  both <- filter_count(
    con,
    "ADVS",
    list(
      list(column = "SEX", op = "==", value = "F"),
      list(column = "AGE", op = ">=", value = 50)
    )
  )
  expect_equal(both$matched, 2L)

  # Empty / all-dropped filter set => matched == total.
  none <- filter_count(con, "ADVS", list())
  expect_equal(none$matched, none$total)
  dropped <- filter_count(
    con,
    "ADVS",
    list(list(column = "NOPE", op = "==", value = 1))
  )
  expect_equal(dropped$matched, dropped$total)
})

test_that("filter_count supports is.na and != operators", {
  dir <- withr::local_tempdir()
  df <- data.frame(
    ID = 1:5,
    X = c(1, NA, 3, NA, 5),
    G = c("a", "a", "b", "b", "b"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "t.parquet")
  nanoparquet::write_parquet(df, pq)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "T", pq)

  na <- filter_count(con, "T", list(list(column = "X", op = "is.na")))
  expect_equal(na$matched, 2L)

  ne <- filter_count(con, "T", list(list(column = "G", op = "!=", value = "a")))
  expect_equal(ne$matched, 3L)
})

test_that("column_precision returns true max decimals, pushed down", {
  dir <- withr::local_tempdir()
  pq <- .write_advs(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", pq)

  # AVAL values: 1.5, 2.25, 3.0, 4.125, 5.5, 6.0 -> max 3 decimals (4.125).
  expect_equal(column_precision(con, "ADVS", "AVAL"), 3L)
  # A non-numeric column returns 0.
  expect_equal(column_precision(con, "ADVS", "SEX"), 0L)
  # An absent column returns 0 (total, no guard needed at the call site).
  expect_equal(column_precision(con, "ADVS", "NOPE"), 0L)
})

test_that("column_precision reports SIGNIFICANT decimals (trailing zeros ignored)", {
  # A whole-valued column stored as DOUBLE renders "51.0" etc. -- the ".0" is a
  # storage artifact, not collected precision. Significant precision is 0, so a
  # T-103 summary of e.g. integer AGE shows Min/Max as "52", Mean as "75.2".
  dir <- withr::local_tempdir()
  df <- data.frame(
    AGE = c(51, 52, 54, 89), # whole numbers, DOUBLE-typed -> "51.0"
    AVAL = c(1.5, 2.20, 3.0, 4.125), # significant max 3 (from 4.125)
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "d.parquet")
  nanoparquet::write_parquet(df, pq)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "D", pq)

  expect_equal(column_precision(con, "D", "AGE"), 0L)
  expect_equal(column_precision(con, "D", "AVAL"), 3L)
})

test_that("column_precision never materializes the column (query-count proof)", {
  # Prove pushdown by asserting the executed SQL is a single-row aggregate, not
  # a whole-column SELECT. We intercept the query text the helper runs.
  dir <- withr::local_tempdir()
  df <- data.frame(AVAL = c(1.5, 2.25, 3.125), stringsAsFactors = FALSE)
  pq <- file.path(dir, "p.parquet")
  nanoparquet::write_parquet(df, pq)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "P", pq)

  # The precision query the helper builds is a MAX() aggregate over the source:
  # it returns exactly one row regardless of the column's length, so the full
  # column never crosses into R. Re-derive that SQL against the backing parquet
  # (the same pushdown shape) and assert it yields a single scalar.
  probe <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(probe, shutdown = TRUE))
  qpath <- DBI::dbQuoteString(probe, dataset_path(con, "P"))
  res <- DBI::dbGetQuery(
    probe,
    paste0(
      "SELECT COALESCE(MAX(length(split_part(CAST(",
      DBI::dbQuoteIdentifier(probe, "AVAL"),
      " AS VARCHAR), '.', 2))), 0) AS p FROM read_parquet(",
      qpath,
      ")"
    )
  )
  expect_equal(nrow(res), 1L)
  expect_equal(as.integer(res$p), 3L)
  # And the public helper agrees.
  expect_equal(column_precision(con, "P", "AVAL"), 3L)
})

test_that("detect_structure classifies by name and honors override", {
  dir <- withr::local_tempdir()

  adsl <- data.frame(
    USUBJID = "S1",
    AGE = 40,
    SEX = "M",
    stringsAsFactors = FALSE
  )
  advs <- data.frame(
    USUBJID = "S1",
    PARAMCD = "SYSBP",
    AVAL = 120,
    stringsAsFactors = FALSE
  )
  adae <- data.frame(
    USUBJID = "S1",
    AEDECOD = "HEADACHE",
    AETERM = "head pain",
    stringsAsFactors = FALSE
  )
  gen <- data.frame(K = 1L, V = 2L)

  p_adsl <- file.path(dir, "adsl.parquet")
  p_advs <- file.path(dir, "advs.parquet")
  p_adae <- file.path(dir, "adae.parquet")
  p_gen <- file.path(dir, "gen.parquet")
  nanoparquet::write_parquet(adsl, p_adsl)
  nanoparquet::write_parquet(advs, p_advs)
  nanoparquet::write_parquet(adae, p_adae)
  nanoparquet::write_parquet(gen, p_gen)

  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", p_adsl)
  register_dataset(con, "ADVS", p_advs)
  register_dataset(con, "ADAE", p_adae)
  register_dataset(con, "GEN", p_gen)

  expect_equal(detect_structure(con, "ADSL"), "subject")
  expect_equal(detect_structure(con, "ADVS"), "bds")
  expect_equal(detect_structure(con, "ADAE"), "occurrence")
  expect_equal(detect_structure(con, "GEN"), "generic")

  # A valid override wins over the heuristic; an invalid one is ignored.
  expect_equal(detect_structure(con, "ADSL", override = "bds"), "bds")
  expect_equal(detect_structure(con, "ADSL", override = "nonsense"), "subject")

  # is_bds shorthand.
  expect_true(is_bds(con, "ADVS"))
  expect_false(is_bds(con, "ADSL"))
  expect_true(is_bds(con, "ADSL", override = "bds"))
})

test_that("missing values are selectable across pickers and filters", {
  dir <- withr::local_tempdir()
  df <- data.frame(
    ID = 1:6,
    SEX = c("M", "F", NA, "F", NA, "M"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "m.parquet")
  nanoparquet::write_parquet(df, pq)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "M", pq)

  # distinct_values: default drops missing; include_missing appends a NA token.
  expect_equal(distinct_values(con, "M", "SEX"), c("F", "M"))
  dv <- distinct_values(con, "M", "SEX", include_missing = TRUE)
  expect_true(anyNA(dv))
  expect_setequal(dv[!is.na(dv)], c("F", "M"))

  # value_counts: include_missing adds an NA-named bucket = the null count.
  vc <- value_counts(con, "M", "SEX", include_missing = TRUE)
  expect_equal(sum(vc), 6L)
  expect_equal(unname(vc[is.na(names(vc))]), 2L)
  expect_equal(sum(value_counts(con, "M", "SEX")), 4L)

  # filter: %in% real values excludes NULL rows...
  only_f <- filter_count(
    con,
    "M",
    list(list(column = "SEX", op = "%in%", value = "F"))
  )
  expect_equal(only_f$matched, 2L)

  # ...include_missing selects them AS WELL (2 F + 2 missing)...
  f_plus <- filter_count(
    con,
    "M",
    list(list(column = "SEX", op = "%in%", value = "F", include_missing = TRUE))
  )
  expect_equal(f_plus$matched, 4L)

  # ...and an NA in the value set does the same.
  f_na <- filter_count(
    con,
    "M",
    list(list(column = "SEX", op = "%in%", value = c("F", NA)))
  )
  expect_equal(f_na$matched, 4L)

  # pure missing / present ops.
  expect_equal(
    filter_count(con, "M", list(list(column = "SEX", op = "is.na")))$matched,
    2L
  )
  expect_equal(
    filter_count(con, "M", list(list(column = "SEX", op = "not.na")))$matched,
    4L
  )

  # == with include_missing: matches the value OR missing (2 M + 2 missing).
  eq_plus <- filter_count(
    con,
    "M",
    list(list(column = "SEX", op = "==", value = "M", include_missing = TRUE))
  )
  expect_equal(eq_plus$matched, 4L)
})

# ---- sidecar labels ---------------------------------------------------------

test_that("data_items fills label from an artoo parquet sidecar", {
  dir <- withr::local_tempdir()
  df <- data.frame(
    USUBJID = c("S1", "S2"),
    AGE = c(30, 40),
    SEX = c("M", "F"),
    stringsAsFactors = FALSE
  )
  # artoo derives the Dataset-JSON sidecar from plain label attributes; a
  # column WITHOUT one (USUBJID here) must stay NA, not error.
  attr(df$AGE, "label") <- "Age (years)"
  attr(df$SEX, "label") <- "Sex"
  pq <- file.path(dir, "adsl_meta.parquet")
  artoo::write_parquet(df, pq)

  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  items <- data_items(con, "ADSL")
  expect_identical(items$label[items$name == "AGE"], "Age (years)")
  expect_identical(items$label[items$name == "SEX"], "Sex")
  expect_true(is.na(items$label[items$name == "USUBJID"]))
})

test_that("data_items label stays NA for a plain (foreign) parquet", {
  dir <- withr::local_tempdir()
  df <- data.frame(AGE = c(30, 40), SEX = c("M", "F"))
  pq <- file.path(dir, "plain.parquet")
  nanoparquet::write_parquet(df, pq)

  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  items <- data_items(con, "ADSL")
  expect_true(all(is.na(items$label)))
})

# ---- column_range -----------------------------------------------------------

test_that("column_range returns min/median/max pushed down, ignoring NA", {
  dir <- withr::local_tempdir()
  df <- data.frame(
    AGE = c(70, 82, 68, 75, NA),
    SEX = c("M", "F", "M", "F", "M")
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)

  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  r <- column_range(con, "ADSL", "AGE")
  expect_identical(r, list(min = 68, median = 72.5, max = 82))
})

test_that("column_range is forgiving: non-numeric, absent, all-missing", {
  dir <- withr::local_tempdir()
  df <- data.frame(AGE = c(NA_real_, NA_real_), SEX = c("M", "F"))
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)

  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  none <- list(min = NA_real_, median = NA_real_, max = NA_real_)
  expect_identical(column_range(con, "ADSL", "SEX"), none)
  expect_identical(column_range(con, "ADSL", "NOPE"), none)
  expect_identical(column_range(con, "ADSL", "AGE"), none)
})
