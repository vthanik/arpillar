# GOLDEN GATE: the first RTF byte-golden. Render a fixed demographics object to
# RTF through the full seam (build_ard -> render_display -> tabular -> emit) and
# pin the exact bytes with expect_snapshot_file(). This first run CREATES the
# golden; thereafter it is the ORACLE -- a later code change must CONFORM to it,
# never regenerate it (regenerate only on a deliberate, reviewed layout change
# via testthat::snapshot_accept()).
#
# DETERMINISM. The 'tabular' footnoted RTF backend embeds NO date/time: probed
# byte-identical across two separate R sessions, with no timestamp control word
# (\yr / \creatim / \revtim / ...) and no literal year in the output. So there
# is NOTHING to freeze -- the golden is stable as written. This test still
# guards that property with an in-session double-render `expect_identical`, so
# any future non-determinism (a tabular bump that starts stamping a date) is
# caught here rather than silently churning the snapshot.

# A fixed, no-missing 2-arm ADSL so the golden's cell values are stable and
# hand-checkable. USUBJID never enters the table; it exists only to make the
# frame subject-shaped.
.golden_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:8),
    TRT01P = c("A", "B", "A", "B", "A", "B", "A", "B"),
    AGE = c(30, 40, 50, 60, 55, 33, 44, 51),
    SEX = c("M", "F", "M", "F", "F", "M", "M", "F"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.golden_object <- function() {
  object(
    id = "demo1",
    type = "summary",
    dataset = "ADSL",
    title = "Demographics and Baseline Characteristics",
    footnotes = "Safety Population.",
    # The golden pins the FULL paper chrome: the TLF number line, the
    # population subtitle, and a verbatim (fixed -- determinism) source line.
    options = list(
      number = "14.1.1",
      number_label = "Table",
      source = "Source: ADSL - arpillar golden"
    ),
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

test_that("demographics RTF matches the byte-golden and is deterministic", {
  dir <- withr::local_tempdir()
  pq <- .golden_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .golden_object()
  ard <- build_ard(con, obj)

  # Render twice into distinct files: the RTF must be byte-identical (the
  # golden-gate determinism prerequisite -- no embedded timestamp).
  f1 <- file.path(dir, "demographics_1.rtf")
  f2 <- file.path(dir, "demographics_2.rtf")
  render_rtf(ard, obj, f1)
  render_rtf(ard, obj, f2)
  expect_identical(
    readBin(f1, "raw", file.info(f1)$size),
    readBin(f2, "raw", file.info(f2)$size)
  )

  # Snapshot the golden RTF. Stable name so the oracle file is
  # _snaps/golden-demographics/demographics.rtf.
  golden <- file.path(dir, "demographics.rtf")
  render_rtf(ard, obj, golden)
  expect_snapshot_file(
    golden,
    name = "demographics.rtf",
    compare = compare_file_binary
  )
})
