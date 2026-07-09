# Nested `by` row grouping (Capability 1 / ⑤): a summary/crosstab output can
# nest its rows under 1-3 ordered `by` variables (Parameter > Visit > ...),
# reusing cards' `.by` stack and tabular's header-row group columns. The
# load-bearing invariant is INERTNESS: an empty (or absent) `by` role renders
# byte-identically to today.

.by_bds <- function(dir) {
  # 2 params x 2 visits x 3 subjects x 2 arms = deterministic BDS, with AVAL
  # and a distinct CHG measure (the "Value" / "Change" pair Stage 4 groups).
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

.by_obj <- function(by_names = c("PARAM", "AVISIT"), summarize = NULL, ...) {
  by_items <- lapply(by_names, function(n) {
    data_item(name = n, label = if (n == "PARAM") "Parameter" else "Visit")
  })
  summarize <- summarize %||%
    list(data_item(
      name = "AVAL",
      role_type = "measure",
      label = "Analysis Value"
    ))
  roles <- list(
    role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
    role(slot = "summarize", items = summarize)
  )
  if (length(by_names) > 0L) {
    roles <- c(roles, list(role(slot = "by", items = by_items)))
  }
  object(
    id = "by1",
    type = "summary",
    dataset = "ADVS",
    title = "Values over Time",
    options = list(number = "14.4.1", number_label = "Table", ...),
    roles = roles
  )
}

# ---- .by_items -------------------------------------------------------------

test_that(".by_items reads the ordered by slot and caps at 3 levels", {
  o0 <- .by_obj(by_names = character(0))
  expect_identical(arpillar:::.by_items(o0), list())

  o2 <- .by_obj(by_names = c("PARAM", "AVISIT"))
  it <- arpillar:::.by_items(o2)
  expect_length(it, 2L)
  expect_identical(vapply(it, function(x) x@name, ""), c("PARAM", "AVISIT"))

  o4 <- .by_obj(by_names = c("A", "B", "C", "D"))
  expect_error(arpillar:::.by_items(o4), class = "arpillar_error_input")
})

# ---- ARD stack carries the nested group columns ----------------------------

test_that("build_ard stacks each by var into a positional group column", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .by_bds(dir))
  ard <- build_ard(con, .by_obj())
  # cards also emits univariate (arm-only) rows with NA group2/group3; the
  # nested-by grouping lands in the non-NA values.
  g <- function(col) setdiff(unique(unlist(ard[[col]])), NA)
  expect_setequal(g("group2"), "PARAM")
  expect_setequal(g("group3"), "AVISIT")
  expect_setequal(g("group2_level"), c("Systolic BP", "Diastolic BP"))
  expect_setequal(g("group3_level"), c("Baseline", "Week 4"))
})

# ---- by-var -> group column resolution (name-based) ------------------------

test_that(".by_level_col resolves a by var to its group column by NAME", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .by_bds(dir))
  d <- as.data.frame(build_ard(con, .by_obj()))
  expect_identical(arpillar:::.by_level_col(d, "PARAM"), "group2_level")
  expect_identical(arpillar:::.by_level_col(d, "AVISIT"), "group3_level")
  expect_true(is.na(arpillar:::.by_level_col(d, "NOPE")))
})

# ---- display frame shape ---------------------------------------------------

test_that("render_display nests by vars: reserved cols, contiguous runs, O1 drop", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .by_bds(dir))
  disp <- arpillar:::render_display(build_ard(con, .by_obj()), .by_obj())

  # O1: a single measure -> no `group` variable header column.
  expect_false("group" %in% names(disp))
  # by columns come first (outer = leftmost), then the stat leaf, then arms.
  expect_identical(names(disp)[1:3], c(".by1", ".by2", "stat_label"))
  expect_identical(
    attr(disp, "by_cols"),
    stats::setNames(c("Parameter", "Visit"), c(".by1", ".by2"))
  )
  # 2 params x 2 visits x 5 default stat rows.
  expect_identical(nrow(disp), 20L)
  # Each by-combination is a contiguous run (tabular does not sort).
  key <- paste(disp$.by1, disp$.by2)
  expect_identical(
    key,
    key[!duplicated(key)][match(key, key[!duplicated(key)])]
  )
  expect_false(any(diff(match(key, unique(key))) < 0L))
})

test_that("render_display keeps the variable group column with >=2 summarize items", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .by_bds(dir))
  obj <- .by_obj(
    summarize = list(
      data_item(name = "AVAL", role_type = "measure", label = "Value"),
      data_item(name = "CHG", role_type = "measure", label = "Change")
    )
  )
  disp <- arpillar:::render_display(build_ard(con, obj), obj)
  # >=2 items: the variable `group` stays an inner nesting level below the by
  # vars (O1 collapse applies only to a lone measure).
  expect_true("group" %in% names(disp))
  expect_setequal(unique(disp$group), c("Value", "Change"))
})

# ---- inertness: empty/absent by == baseline --------------------------------

test_that("an empty by role renders byte-identical to no by role", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .by_bds(dir))

  no_by <- .by_obj(by_names = character(0))
  empty_by <- object(
    id = "by1",
    type = "summary",
    dataset = "ADVS",
    title = "Values over Time",
    options = list(number = "14.4.1", number_label = "Table"),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(
            name = "AVAL",
            role_type = "measure",
            label = "Analysis Value"
          )
        )
      ),
      role(slot = "by", items = list()) # EMPTY by role
    )
  )
  f1 <- file.path(dir, "no_by.rtf")
  f2 <- file.path(dir, "empty_by.rtf")
  render_rtf(build_ard(con, no_by), no_by, f1)
  render_rtf(build_ard(con, empty_by), empty_by, f2)
  expect_identical(
    readBin(f1, "raw", file.info(f1)$size),
    readBin(f2, "raw", file.info(f2)$size)
  )
})

# ---- header N is suppressed under by (pooled-N hazard) ---------------------

test_that("nested by suppresses the pooled arm header N even when the study asks for it", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .by_bds(dir))
  obj <- .by_obj()
  # Study asks for the (N=) header line; under `by` it would be the misleading
  # MAX across by-cells, so `.header_n_labels` must return no N line.
  theme <- list(arm = list(show_header_n = TRUE))
  d <- as.data.frame(build_ard(con, obj))
  arms <- c("A", "B")
  labs <- arpillar:::.header_n_labels(d, obj, arms, theme)
  # No arm label carries the "(N=" second line under an active `by`.
  has_n <- any(vapply(
    labs %||% list(),
    function(l) any(grepl("N=", as.character(l), fixed = TRUE)),
    logical(1)
  ))
  expect_false(has_n)
})

# ---- guards ----------------------------------------------------------------

test_that("build_ard aborts when page_by and by are both set", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .by_bds(dir))
  obj <- .by_obj(page_by = "AVISIT")
  expect_error(build_ard(con, obj), class = "arpillar_error_input")
})

test_that("build_ard aborts when the only summarize item is also a by var", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .by_bds(dir))
  obj <- object(
    id = "b",
    type = "summary",
    dataset = "ADVS",
    title = "t",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AVAL", role_type = "measure")
        )
      ),
      role(slot = "by", items = list(data_item(name = "AVAL")))
    )
  )
  expect_error(build_ard(con, obj), class = "arpillar_error_input")
})
