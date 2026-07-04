# GOLDEN GATE: the Appendix-I page-chrome RTF golden. One object exercising
# the FULL unified-format layout at once -- running header (Protocol left /
# status center / "Page x of y" right via the deterministic {page}/{npages}
# field codes), the TLG number line, the title plus a continuation title
# line, the header-N template on every arm column, footnotes, the verbatim
# source line, and a running footer whose program path + datetime are FIXED
# LITERALS (the engine rejects the render-time {datetime}/{program} tokens;
# a real caller stamps these upstream). Byte-determinism is asserted by a
# double render before the snapshot pin.

.chrome_adsl <- function(dir) {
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

.chrome_object <- function() {
  object(
    id = "chrome1",
    type = "summary",
    dataset = "ADSL",
    title = "Demographics and Baseline Characteristics",
    footnotes = "Safety Population.",
    options = list(
      number = "14.1.1",
      number_label = "Table",
      titles = "Randomized Subjects",
      header_n = "(N={n})",
      source = "Source: ADSL - arpillar golden",
      pagehead = list(
        left = "Protocol: XY123-4567",
        center = "Draft",
        right = "Page {page} of {npages}"
      ),
      pagefoot = list(
        left = "Program: /xy/xy-123-4567/programs/rpt/t_dem.R",
        right = "04JUL2026:00:00:00"
      )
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

test_that("Appendix-I page chrome RTF matches the byte-golden, deterministic", {
  dir <- withr::local_tempdir()
  pq <- .chrome_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .chrome_object()
  ard <- build_ard(con, obj)

  f1 <- file.path(dir, "pagechrome_1.rtf")
  f2 <- file.path(dir, "pagechrome_2.rtf")
  render_rtf(ard, obj, f1)
  render_rtf(ard, obj, f2)
  expect_identical(
    readBin(f1, "raw", file.info(f1)$size),
    readBin(f2, "raw", file.info(f2)$size)
  )

  # The emitted RTF carries every Appendix-I element verbatim.
  txt <- paste(readLines(f1, warn = FALSE), collapse = "\n")
  expect_match(txt, "Protocol: XY123-4567", fixed = TRUE)
  expect_match(txt, "Draft", fixed = TRUE)
  expect_match(txt, "Table 14.1.1", fixed = TRUE)
  expect_match(txt, "Randomized Subjects", fixed = TRUE)
  expect_match(txt, "(N=4)", fixed = TRUE)
  expect_match(
    txt,
    "Program: /xy/xy-123-4567/programs/rpt/t_dem.R",
    fixed = TRUE
  )
  expect_match(txt, "04JUL2026:00:00:00", fixed = TRUE)

  golden <- file.path(dir, "pagechrome.rtf")
  render_rtf(ard, obj, golden)
  expect_snapshot_file(
    golden,
    name = "pagechrome.rtf",
    compare = compare_file_binary
  )
})
