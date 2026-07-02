# GOLDEN GATE: the occurrence RTF byte-golden. Render a fixed SOC>PT AE
# incidence object to RTF through the full seam (build_ard -> render_display ->
# tabular -> emit) and pin the exact bytes with expect_snapshot_file(). Mirrors
# test-golden-demographics.R exactly (see that file for the determinism
# rationale: the 'tabular' footnoted RTF backend embeds no date/time, so there
# is nothing to freeze -- an in-session double-render `expect_identical` still
# guards against a future regression).

# A fixed 3-arm ADSL (population/denominator) + a fixed event-level ADAE, so
# the golden's cell values are stable and hand-checkable (see
# test-render_occurrence.R for the hand-checked incidence numbers).
.golden_occ_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%03d", 1:12),
    TRT01P = rep(c("A", "B", "C"), each = 4),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.golden_occ_adae <- function(dir) {
  df <- data.frame(
    USUBJID = c("S001", "S001", "S005", "S009", "S010", "S002"),
    TRT01P = c("A", "A", "B", "C", "C", "A"),
    AEBODSYS = c("GI", "GI", "Cardiac", "GI", "Cardiac", "GI"),
    AEDECOD = c("Nausea", "Vomiting", "AF", "Nausea", "AF", "Nausea"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.golden_occ_object <- function() {
  object(
    id = "occ_golden",
    type = "occurrence",
    dataset = "ADAE",
    title = "Adverse Events by System Organ Class and Preferred Term",
    footnotes = "Safety Population. A subject is counted once per SOC and once per PT.",
    options = list(population = "ADSL"),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "hierarchy",
        items = list(
          data_item(name = "AEBODSYS", label = "System Organ Class"),
          data_item(name = "AEDECOD", label = "Preferred Term")
        )
      )
    )
  )
}

test_that("occurrence RTF matches the byte-golden and is deterministic", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .golden_occ_adsl(dir))
  register_dataset(con, "ADAE", .golden_occ_adae(dir))

  obj <- .golden_occ_object()
  ard <- build_ard(con, obj)

  # Render twice into distinct files: the RTF must be byte-identical.
  f1 <- file.path(dir, "occurrence_1.rtf")
  f2 <- file.path(dir, "occurrence_2.rtf")
  render_rtf(ard, obj, f1)
  render_rtf(ard, obj, f2)
  expect_identical(
    readBin(f1, "raw", file.info(f1)$size),
    readBin(f2, "raw", file.info(f2)$size)
  )

  # Snapshot the golden RTF. Stable name so the oracle file is
  # _snaps/golden-occurrence/occurrence.rtf.
  golden <- file.path(dir, "occurrence.rtf")
  render_rtf(ard, obj, golden)
  expect_snapshot_file(
    golden,
    name = "occurrence.rtf",
    compare = compare_file_binary
  )
})
