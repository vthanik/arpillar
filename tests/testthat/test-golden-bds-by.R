# GOLDEN GATE (opt-in, Capability 1 / nested `by`): a fixed BDS "Values over
# Time" summary nested Parameter > Visit, rendered to RTF through the full seam
# (build_ard -> render_display -> tabular -> emit) and pinned byte-for-byte.
# Mirrors test-golden-occurrence.R (the tabular footnoted RTF backend embeds no
# date/time, so an in-session double-render expect_identical guards regressions).

.golden_by_advs <- function(dir) {
  # 2 parameters x 2 visits x 3 subjects x 2 arms; fixed AVAL so cells are
  # stable and hand-checkable.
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
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.golden_by_object <- function() {
  object(
    id = "by_golden",
    type = "summary",
    dataset = "ADVS",
    title = "Vital Signs Values Over Time by Treatment Arm",
    footnotes = "Descriptive statistics of the analysis value by parameter and visit.",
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

test_that("nested-by BDS RTF matches the byte-golden and is deterministic", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", .golden_by_advs(dir))

  obj <- .golden_by_object()
  ard <- build_ard(con, obj)

  # Byte-identical across two renders.
  f1 <- file.path(dir, "by_1.rtf")
  f2 <- file.path(dir, "by_2.rtf")
  render_rtf(ard, obj, f1)
  render_rtf(ard, obj, f2)
  expect_identical(
    readBin(f1, "raw", file.info(f1)$size),
    readBin(f2, "raw", file.info(f2)$size)
  )

  golden <- file.path(dir, "bds-by.rtf")
  render_rtf(ard, obj, golden)
  expect_snapshot_file(
    golden,
    name = "bds-by.rtf",
    compare = compare_file_binary
  )
})
