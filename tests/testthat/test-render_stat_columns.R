# Statistics-as-columns (Capability 2 / ⑥): stat_layout = "columns" pivots each
# measure into a spanned column GROUP (Value | Percent Change ...) with its
# stats as columns and treatment arms as the outer spanner tier; rows are the
# by-level combinations. A DISPLAY pivot only -- same ARD. Inertness invariant:
# stat_layout unset (or "rows") renders byte-identically to today.

.sc_bds <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%02d", rep(1:6, each = 4)),
    TRT01P = rep(c("A", "B"), each = 12),
    PARAM = rep(c("Systolic BP", "Diastolic BP"), each = 2, times = 6),
    AVISIT = rep(c("Baseline", "Week 4"), times = 12),
    AVAL = as.numeric(1:24) + 100,
    CHG = as.numeric(1:24) - 12,
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.sc_obj <- function(stat_layout = "columns", summarize = NULL, by = TRUE, ...) {
  summarize <- summarize %||%
    list(
      data_item(name = "AVAL", role_type = "measure", label = "Value"),
      data_item(name = "CHG", role_type = "measure", label = "Change")
    )
  roles <- list(
    role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
    role(slot = "summarize", items = summarize)
  )
  if (by) {
    roles <- c(
      roles,
      list(role(
        slot = "by",
        items = list(
          data_item(name = "PARAM", label = "Parameter"),
          data_item(name = "AVISIT", label = "Visit")
        )
      ))
    )
  }
  opts <- list(
    number = "14.4.2",
    number_label = "Table",
    stats = c("n", "Mean (SD)", "Median")
  )
  if (!is.null(stat_layout)) {
    opts$stat_layout <- stat_layout
  }
  object(
    id = "sc",
    type = "summary",
    dataset = "ADVS",
    title = "Values and Change from Baseline",
    options = opts,
    roles = roles
  )
}

# ---- frame shape -----------------------------------------------------------

test_that(".stat_columns_frame emits one contiguous column per (arm, measure, stat)", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .sc_bds(dir))
  obj <- .sc_obj()
  disp <- arpillar:::render_display(build_ard(con, obj), obj)
  sc <- attr(disp, "stat_cols")

  # 2 by cols + 2 arms x 2 measures x 3 stats = 14 columns; 4 by-combo rows.
  expect_identical(names(disp)[1:2], c(".by1", ".by2"))
  expect_identical(sum(grepl("^\\.sc_", names(disp))), 12L)
  expect_identical(nrow(disp), 4L)
  # spanner: arm-outer, measure groups within.
  expect_identical(names(sc$spanner), c("A", "B"))
  expect_identical(names(sc$spanner[["A"]]), c("Value", "Change"))
  # each (arm, measure) group's stat columns are contiguous in frame order.
  vcols <- sc$spanner[["A"]][["Value"]]
  idx <- match(vcols, names(disp))
  expect_true(all(diff(idx) == 1L))
  # per-column labels are the stat labels.
  expect_identical(unname(sc$col_labels[vcols]), c("n", "Mean (SD)", "Median"))
})

test_that("stat_columns works without by: a single row of stat columns", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .sc_bds(dir))
  obj <- .sc_obj(by = FALSE)
  disp <- arpillar:::render_display(build_ard(con, obj), obj)
  expect_identical(nrow(disp), 1L)
  expect_false(any(grepl("^\\.by", names(disp))))
  expect_identical(sum(grepl("^\\.sc_", names(disp))), 12L)
})

test_that("stat_columns with no measure item falls back to the rows layout", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .sc_bds(dir))
  # A category-only summarize with stat_layout=columns -> no measures -> NULL ->
  # the ordinary rows frame (which has a `group`/`stat_label` stub, no stat_cols).
  obj <- object(
    id = "sc",
    type = "crosstab",
    dataset = "ADVS",
    title = "t",
    options = list(stat_layout = "columns"),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(data_item(name = "AVISIT", role_type = "category"))
      )
    )
  )
  disp <- arpillar:::render_display(build_ard(con, obj), obj)
  expect_null(attr(disp, "stat_cols"))
})

# ---- inertness: rows == unset ---------------------------------------------

test_that("stat_layout = 'rows' renders byte-identical to an unset stat_layout", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .sc_bds(dir))
  unset <- .sc_obj(
    stat_layout = NULL,
    summarize = list(
      data_item(name = "AVAL", role_type = "measure", label = "Value")
    )
  )
  rows <- .sc_obj(
    stat_layout = "rows",
    summarize = list(
      data_item(name = "AVAL", role_type = "measure", label = "Value")
    )
  )
  f1 <- file.path(dir, "unset.rtf")
  f2 <- file.path(dir, "rows.rtf")
  render_rtf(build_ard(con, unset), unset, f1)
  render_rtf(build_ard(con, rows), rows, f2)
  expect_identical(
    readBin(f1, "raw", file.info(f1)$size),
    readBin(f2, "raw", file.info(f2)$size)
  )
})

# ---- render round-trip -----------------------------------------------------

test_that("a stat_columns output renders a non-empty RTF through the full seam", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .sc_bds(dir))
  obj <- .sc_obj()
  f <- file.path(dir, "sc.rtf")
  render_rtf(build_ard(con, obj), obj, f)
  expect_gt(file.info(f)$size, 0)
})
