# Display-stage tests: render_display() over an ADSL-like ARD. These are PURE
# arpillar -- no 'tabular', no RTF. They pin the wide-frame column contract, the
# cell formatting (Mean (SD) / n (pct)), the population-N percent base carried
# through from the ARD stage, and the preserved summarize order. Each test opens
# its own catalog and closes it on exit so no DuckDB connection leaks.

# A 2-arm ADSL with a deliberate missing AGE (S03) and missing SEX (S03) so the
# non-missing mean and the population-N percent base are both exercised.
.write_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:8),
    TRT01P = c("A", "B", "A", "B", "A", "B", "A", "B"),
    AGE = c(30, 40, NA, 60, 55, 33, 44, 51),
    SEX = c("M", "F", NA, "F", "F", "M", "M", "F"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

# A demographics summary object: treatment = TRT01P, summarize = [AGE, SEX].
.demo_object <- function() {
  object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    title = "Demographics",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", label = "Age (years)", role_type = "measure"),
          data_item(name = "SEX", label = "Sex", role_type = "category")
        )
      )
    )
  )
}

test_that("render_display gives a wide frame: a stub plus one column per arm", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  disp <- render_display(build_ard(con, obj), obj)

  expect_s3_class(disp, "data.frame")
  # Column contract: a "label" stub, then one column per arm in arm order.
  expect_equal(names(disp), c("label", "A", "B"))
})

test_that("the Age Mean (SD) cell is correctly formatted per arm", {
  # Arm A ages: S01(30), S03(NA), S05(55), S07(44) -> non-missing mean 43.0,
  # sd = sd(c(30,55,44)) = 12.5300 -> "43.0 (12.53)" (mean at d=1, sd at d+1=2).
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  disp <- render_display(build_ard(con, obj), obj)

  # The Age header row, then its Mean (SD) row.
  expect_true("Age (years)" %in% trimws(disp$label))
  mean_row <- disp[trimws(disp$label) == "Mean (SD)", ]
  expect_equal(mean_row$A, "43.0 (12.53)")
  expect_equal(mean_row$B, "46.0 (11.92)")

  # n (the count of non-missing) for arm A is 3 (S03 AGE is NA).
  n_row <- disp[trimws(disp$label) == "n", ]
  expect_equal(n_row$A, "3")
})

test_that("Sex n (%) cells use the POPULATION-N percent base under missingness", {
  # Arm A subjects: S01(M), S03(NA), S05(F), S07(M) -> population N 4. M appears
  # twice -> 2/4 = 50.0 (NOT 2/3 = 66.7 -- the non-missing base would be wrong).
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  disp <- render_display(build_ard(con, obj), obj)

  # The Sex header row carries the ", n (%)" suffix.
  expect_true("Sex, n (%)" %in% disp$label)

  m_row <- disp[trimws(disp$label) == "M", ]
  expect_equal(m_row$A, "2 (50.0)")
  # Cross-check the wrong (non-missing) base 2/3 = 66.7 is NOT produced.
  expect_false(identical(m_row$A, "2 (66.7)"))

  f_row <- disp[trimws(disp$label) == "F", ]
  expect_equal(f_row$A, "1 (25.0)")
})

test_that("summarize ORDER (AGE before SEX) is preserved in the display rows", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  disp <- render_display(build_ard(con, obj), obj)

  age_hdr <- which(disp$label == "Age (years)")
  sex_hdr <- which(disp$label == "Sex, n (%)")
  expect_length(age_hdr, 1L)
  expect_length(sex_hdr, 1L)
  # The Age block (and all its stat rows) precede the Sex block.
  expect_lt(age_hdr, sex_hdr)
  # The categorical levels sit under the Sex header, in appearance order F, M.
  f_row <- which(trimws(disp$label) == "F")
  m_row <- which(trimws(disp$label) == "M")
  expect_gt(f_row, sex_hdr)
  expect_lt(f_row, m_row)
})

test_that("options$decimals raises the base precision d", {
  # d = 2 -> mean at 2 dp, sd at 3 dp: "43.00 (12.530)".
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  obj <- S7::set_props(obj, options = list(decimals = 2L))
  disp <- render_display(build_ard(con, obj), obj)

  mean_row <- disp[trimws(disp$label) == "Mean (SD)", ]
  expect_equal(mean_row$A, "43.00 (12.530)")
})

test_that("render_display is a pure function of (ard, object)", {
  # Same ARD + object -> identical frame, twice. No hidden state, no I/O.
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  ard <- build_ard(con, obj)
  expect_identical(render_display(ard, obj), render_display(ard, obj))
})

test_that("render_rtf rejects a non-.rtf path with class arpillar_error_input", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  ard <- build_ard(con, obj)
  expect_error(
    render_rtf(ard, obj, file.path(dir, "out.pdf")),
    class = "arpillar_error_input"
  )
  expect_error(
    render_rtf(ard, obj, character(0)),
    class = "arpillar_error_input"
  )
})

test_that("render_spec returns the same spec render_rtf emits (byte gate)", {
  skip_if_not_installed("nanoparquet")
  # This file builds its fixture INSIDE each test_that (there is no shared
  # file-scope con/obj) -- mirror that pattern here.
  dir <- withr::local_tempdir()
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:8),
    TRT01P = rep(c("A", "B"), 4),
    AGE = c(30, 40, 50, 60, 55, 33, 44, 51),
    SEX = c("M", "F", "M", "F", "F", "M", "M", "F"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)
  obj <- object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    title = "Demographics",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", role_type = "measure"),
          data_item(name = "SEX", role_type = "category")
        )
      )
    )
  )

  ard <- build_ard(con, obj)
  spec <- render_spec(ard, obj)
  # tabular's spec is S7; its class vector is "tabular::tabular_spec", not the
  # bare "tabular_spec" -- assert via tabular's own exported predicate (which
  # is itself `S7::S7_inherits(x, tabular_spec)` under the hood), not
  # `expect_s3_class(bare-name)` and not a `:::`-reach at an unexported class.
  expect_true(tabular::is_tabular_spec(spec))

  # as.tags is the Shiny embed seam -- must return renderable tags.
  tags <- htmltools::as.tags(spec)
  expect_s3_class(tags, "shiny.tag.list")
  expect_match(as.character(tags), "tabular-doc", fixed = TRUE)

  # emitting the spec ourselves == render_rtf byte-for-byte.
  a <- file.path(dir, "a.rtf")
  b <- file.path(dir, "b.rtf")
  render_rtf(ard, obj, a)
  tabular::emit(spec, b, format = "rtf")
  expect_identical(
    readBin(a, "raw", file.info(a)$size),
    readBin(b, "raw", file.info(b)$size)
  )
})
