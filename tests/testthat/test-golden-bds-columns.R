# GOLDEN GATE (opt-in, Capability 2 / stats-as-columns): a fixed BDS "Values
# and Change from Baseline" summary -- nested Parameter > Visit stub, arm >
# measure spanned stat columns (Value | Change) -- rendered to RTF through the
# full seam and pinned byte-for-byte. Mirrors test-golden-bds-by.R.

.golden_sc_advs <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%02d", rep(1:6, each = 4)),
    TRT01P = rep(c("A", "B"), each = 12),
    PARAM = rep(
      c("Systolic BP (mmHg)", "Diastolic BP (mmHg)"),
      each = 2,
      times = 6
    ),
    AVISIT = rep(c("Baseline", "Week 4"), times = 12),
    AVAL = as.numeric(1:24) + 100,
    CHG = as.numeric(1:24) - 12,
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.golden_sc_object <- function() {
  object(
    id = "sc_golden",
    type = "summary",
    dataset = "ADVS",
    title = "Vital Signs Values and Change from Baseline",
    footnotes = "Descriptive statistics of the analysis value and change from baseline.",
    options = list(
      number = "14.4.2",
      number_label = "Table",
      stat_layout = "columns",
      stats = c("n", "Mean (SD)", "Median")
    ),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AVAL", role_type = "measure", label = "Value"),
          data_item(
            name = "CHG",
            role_type = "measure",
            label = "Change from Baseline"
          )
        )
      ),
      role(
        slot = "by",
        items = list(
          data_item(name = "PARAM", label = "Parameter"),
          data_item(name = "AVISIT", label = "Visit")
        )
      )
    )
  )
}

test_that("stats-as-columns BDS RTF matches the byte-golden and is deterministic", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .golden_sc_advs(dir))

  obj <- .golden_sc_object()
  ard <- build_ard(con, obj)

  f1 <- file.path(dir, "sc_1.rtf")
  f2 <- file.path(dir, "sc_2.rtf")
  render_rtf(ard, obj, f1)
  render_rtf(ard, obj, f2)
  expect_identical(
    readBin(f1, "raw", file.info(f1)$size),
    readBin(f2, "raw", file.info(f2)$size)
  )

  golden <- file.path(dir, "bds-columns.rtf")
  render_rtf(ard, obj, golden)
  expect_snapshot_file(
    golden,
    name = "bds-columns.rtf",
    compare = compare_file_binary
  )
})
