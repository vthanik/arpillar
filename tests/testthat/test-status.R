.st_items <- function(...) lapply(list(...), function(nm) data_item(name = nm))

.st_obj <- function(type, dataset = "ADSL", roles = list()) {
  object(id = "o1", type = type, dataset = dataset, roles = roles)
}

test_that("needs_data when the object names no dataset", {
  o <- .st_obj("summary", dataset = "")
  expect_identical(output_status(o), "needs_data")
  v <- validate_output(o)
  expect_identical(v$control_id[[1L]], "dataset")
})

test_that("draft lists each unfilled slot in slot order", {
  o <- .st_obj("summary")
  v <- validate_output(o)
  expect_identical(v$control_id, c("roles-treatment", "roles-summarize"))
  expect_identical(v$order_index, c(1L, 2L))
  expect_identical(output_status(o), "draft")

  half <- .st_obj(
    "summary",
    roles = list(
      role(slot = "treatment", items = .st_items("TRT01P"))
    )
  )
  expect_identical(validate_output(half)$control_id, "roles-summarize")
})

test_that("group/row/strata aliases satisfy their slots", {
  o <- .st_obj(
    "summary",
    roles = list(
      role(slot = "group", items = .st_items("TRT01P")),
      role(slot = "row", items = .st_items("AGE"))
    )
  )
  expect_identical(output_status(o), "ready")
})

test_that("a slot holding too many items is reported, not ready", {
  o <- .st_obj(
    "line",
    roles = list(
      role(slot = "x", items = .st_items("AVISIT", "AVISITN")),
      role(slot = "y", items = .st_items("AVAL")),
      role(slot = "group", items = .st_items("TRT01P"))
    )
  )
  expect_identical(output_status(o), "draft")
  expect_match(validate_output(o)$message[[1L]], "exactly one")
})

test_that("crosstab requires at least one category item", {
  o <- .st_obj(
    "crosstab",
    roles = list(
      role(slot = "treatment", items = .st_items("TRT01P")),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", role_type = "measure")
        )
      )
    )
  )
  expect_identical(output_status(o), "draft")
})

test_that("an unrenderable type reports control_id 'type'", {
  o <- .st_obj("waterfall")
  expect_identical(output_status(o), "draft")
  expect_identical(validate_output(o)$control_id[[1L]], "type")
})

test_that("ORACLE: ready predicts render acceptance, draft predicts rejection", {
  skip_if_not_installed("nanoparquet")
  dir <- withr::local_tempdir()
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:8),
    TRT01P = rep(c("A", "B"), 4),
    AGE = c(30, 40, 50, 60, 55, 33, 44, 51),
    AVISIT = rep(c("W1", "W2"), 4),
    AVAL = as.double(1:8),
    CNSR = rep(0:1, 4),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  ready_tbl <- .st_obj(
    "summary",
    roles = list(
      role(slot = "treatment", items = .st_items("TRT01P")),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", role_type = "measure")
        )
      )
    )
  )
  expect_identical(output_status(ready_tbl), "ready")
  expect_no_error(build_ard(con, ready_tbl))

  draft_tbl <- .st_obj("summary")
  expect_identical(output_status(draft_tbl), "draft")
  expect_error(build_ard(con, draft_tbl), class = "arpillar_error_input")

  ready_km <- .st_obj(
    "km",
    roles = list(
      role(
        slot = "time",
        items = list(data_item(name = "AVAL", role_type = "measure"))
      ),
      role(slot = "censor", items = .st_items("CNSR")),
      role(slot = "group", items = .st_items("TRT01P"))
    )
  )
  expect_identical(output_status(ready_km), "ready")
  expect_no_error(render_ggplot(con, ready_km))
})
