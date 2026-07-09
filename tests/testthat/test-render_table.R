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
  # Column contract: `group` + `stat_label` stubs, then one column per
  # arm in arm order. tabular::col_spec(usage = "group") on `group`
  # emits the header row + indent + blank spacer at render time; the
  # frame carries no synthetic header rows and no blank spacer rows.
  expect_equal(names(disp), c("group", "stat_label", "A", "B"))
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

  # Age is present as a group tag on the stat leaves; the Mean (SD) leaf
  # lives in `stat_label` (no leading space -- tabular handles indent).
  expect_true("Age (years)" %in% disp$group)
  mean_row <- disp[disp$stat_label == "Mean (SD)", ]
  expect_equal(mean_row$A, "43.0 (12.53)")
  expect_equal(mean_row$B, "46.0 (11.92)")

  # n (the count of non-missing) for arm A is 3 (S03 AGE is NA).
  n_row <- disp[disp$stat_label == "n", ]
  expect_equal(n_row$A, "3")
})

test_that("continuous stats render at the variable's observed precision (T-103)", {
  # AGE is whole-valued (stored DOUBLE) -> observed precision 0. Per T-103:
  # Min/Max at d=0, Mean/Median at d+1=1, SD at d+2=2. Arm A ages 30,55,44.
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  disp <- render_display(build_ard(con, obj), obj)

  # Min, Max at observed precision 0 -- NOT "30.0, 55.0".
  mm <- disp[disp$stat_label == "Min, Max", ]
  expect_equal(mm$A, "30, 55")
  # Median at d+1 = 1 dp.
  med <- disp[disp$stat_label == "Median", ]
  expect_equal(med$A, "44.0")
  # Mean (SD): mean at d+1 = 1, sd at d+2 = 2.
  mean_row <- disp[disp$stat_label == "Mean (SD)", ]
  expect_equal(mean_row$A, "43.0 (12.53)")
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

  # The Sex block is tagged with the ", n (%)" suffix on `group`.
  expect_true("Sex, n (%)" %in% disp$group)

  m_row <- disp[disp$stat_label == "M", ]
  expect_equal(m_row$A, "2 (50.0)")
  # Cross-check the wrong (non-missing) base 2/3 = 66.7 is NOT produced.
  expect_false(identical(m_row$A, "2 (66.7)"))

  f_row <- disp[disp$stat_label == "F", ]
  expect_equal(f_row$A, "1 (25.0)")
})

test_that("show_missing default is 'never'; 'auto'/'always' opt the Missing row in", {
  # The fixture has a missing SEX (S03, arm A). The Missing row is the NA bucket
  # for a categorical variable, surfacing as a `stat_label == missing label` row
  # under the SEX block. Pin the DEFAULT (never -- no row even though the data
  # has a missing value) and the two opt-in modes. Arm A base is the population
  # N 4 (S01,S03,S05,S07); SEX non-missing is M,F,M = 3, so the Missing cell is
  # 4 - 3 = 1 -> 1/4 = 25.0.
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  ard <- build_ard(con, obj)
  cat_theme <- function(mode) {
    list(summaries = list(categorical = list(show_missing = mode)))
  }

  # Default (empty theme) is "never": no Missing row despite the missing SEX.
  expect_false("Missing" %in% render_display(ard, obj)$stat_label)
  # Explicit "never" matches the default.
  expect_false(
    "Missing" %in% render_display(ard, obj, cat_theme("never"))$stat_label
  )

  # "auto" surfaces it because SEX actually has a missing value.
  disp_auto <- render_display(ard, obj, cat_theme("auto"))
  miss_auto <- disp_auto[disp_auto$stat_label == "Missing", ]
  expect_equal(nrow(miss_auto), 1L)
  expect_equal(miss_auto$A, "1 (25.0)")

  # "always" also shows it (here identical to auto, since SEX has a missing).
  expect_true(
    "Missing" %in% render_display(ard, obj, cat_theme("always"))$stat_label
  )
})

test_that(".item_missing_override reads the synthetic sentinel: TRUE / FALSE / NA", {
  sentinel <- arpillar:::.MISSING_LEVEL_VALUE
  f <- arpillar:::.item_missing_override
  expect_true(f(list(list(value = sentinel, include = TRUE))))
  expect_false(f(list(list(value = sentinel, include = FALSE))))
  expect_true(is.na(f(list()))) # no synthetic entry
  expect_true(is.na(f(list(list(value = "M", include = TRUE))))) # ordinary level only
})

test_that("per-variable Missing override (synthetic level) beats the study show_missing rule", {
  # A synthetic `__ARF_MISSING__` entry in SEX's @levels forces the Missing row
  # ON (include = TRUE) or OFF (include = FALSE) regardless of the study rule.
  # Fixture: SEX missing for S03 (arm A) -> Missing cell 4 - 3 = 1 -> 25.0.
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  sentinel <- arpillar:::.MISSING_LEVEL_VALUE
  obj_with <- function(include) {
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
            data_item(
              name = "AGE",
              label = "Age (years)",
              role_type = "measure"
            ),
            data_item(
              name = "SEX",
              label = "Sex",
              role_type = "category",
              levels = list(list(value = sentinel, include = include))
            )
          )
        )
      )
    )
  }
  cat_theme <- function(mode) {
    list(summaries = list(categorical = list(show_missing = mode)))
  }

  # include = TRUE forces the Missing row ON even under the study rule "never".
  on <- obj_with(TRUE)
  disp_on <- render_display(build_ard(con, on), on) # empty theme -> "never"
  miss <- disp_on[disp_on$stat_label == "Missing", ]
  expect_equal(nrow(miss), 1L)
  expect_equal(miss$A, "1 (25.0)")

  # include = FALSE forces it OFF even under the study rule "always".
  off <- obj_with(FALSE)
  disp_off <- render_display(build_ard(con, off), off, cat_theme("always"))
  expect_false("Missing" %in% disp_off$stat_label)

  # The sentinel never leaks into a rendered data row (stub or group).
  expect_false(any(grepl(sentinel, disp_on$stat_label, fixed = TRUE)))
  expect_false(any(grepl(sentinel, disp_on$group, fixed = TRUE)))
})

test_that("summarize ORDER (AGE before SEX) is preserved in the display rows", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  disp <- render_display(build_ard(con, obj), obj)

  # Rows tagged with the Age group precede rows tagged with the Sex group.
  age_rows <- which(disp$group == "Age (years)")
  sex_rows <- which(disp$group == "Sex, n (%)")
  expect_gt(length(age_rows), 0L)
  expect_gt(length(sex_rows), 0L)
  expect_lt(max(age_rows), min(sex_rows))
  # The categorical levels sit under the Sex group, in appearance order F, M.
  f_row <- which(disp$stat_label == "F")
  m_row <- which(disp$stat_label == "M")
  expect_gt(f_row, max(age_rows))
  expect_lt(f_row, m_row)
})

test_that("options$decimals sets the observed base d (T-103 offsets on top)", {
  # d = 2 (observed precision) -> mean at d+1 = 3 dp, sd at d+2 = 4 dp.
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  obj <- S7::set_props(obj, options = list(decimals = 2L))
  disp <- render_display(build_ard(con, obj), obj)

  mean_row <- disp[disp$stat_label == "Mean (SD)", ]
  expect_equal(mean_row$A, "43.000 (12.5300)")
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

# ---- RTF chrome parity: title block, footnotes, source ---------------------
#
# The paper leg must mirror the screen's title block (number line, title,
# population subtitle) and footer (footnotes + verbatim source line). The
# engine renders `options$source` verbatim and never stamps a date -- byte
# determinism is the golden-gate property these helpers must preserve.

test_that(".rtf_titles is number + title ONLY -- a footnote never becomes a title line", {
  obj <- object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    title = "Demographics and Baseline Characteristics",
    footnotes = "Safety Population.",
    options = list(number = "14.1.1", number_label = "Table")
  )
  expect_identical(
    arpillar:::.rtf_titles(obj),
    c(
      "Table 14.1.1",
      "Demographics and Baseline Characteristics"
    )
  )
})

test_that(".rtf_titles omits the number line when options$number is absent", {
  obj <- object(id = "t1", type = "summary", dataset = "ADSL", title = "T")
  expect_identical(arpillar:::.rtf_titles(obj), "T")

  # A blank title falls back to the table placeholder; the figure leg
  # (placeholder = NULL) drops it instead of inventing one.
  blank <- object(id = "t2", type = "summary", dataset = "ADSL")
  expect_identical(arpillar:::.rtf_titles(blank), "Summary Table")
  expect_null(arpillar:::.rtf_titles(blank, placeholder = NULL))
})

test_that(".rtf_footnotes appends the verbatim options$source line", {
  obj <- object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    title = "T",
    footnotes = c("Safety Population.", "Second line."),
    options = list(source = "Source: ADSL - arframe 0.0.0.9000 - 2026-07-03")
  )
  expect_identical(
    arpillar:::.rtf_footnotes(obj),
    c(
      "Safety Population.",
      "Second line.",
      "Source: ADSL - arframe 0.0.0.9000 - 2026-07-03"
    )
  )

  # No footnotes and no source -> NULL (2026-07-04: the fabricated
  # "Population: all subjects." default is gone -- no footnotes, no footer).
  bare <- object(id = "t2", type = "summary", dataset = "ADSL", title = "T")
  expect_null(arpillar:::.rtf_footnotes(bare))
})

# ---- RTF column widths: pinned autofit + slack ------------------------------
#
# tabular's autofit is EXACT-fit (AFM metrics over the decimal-padded cells,
# NBSP padding = no legal break point), so a viewer with slightly wider
# metrics emergency-breaks mid-cell. render_spec() therefore pins every
# column to the resolved width + slack. These tests parse the emitted RTF's
# \trowd...\cellx geometry and assert every body cell fits with room over.

# All \cellx boundary vectors (twips), one per \trowd row, plus whether the
# row is a repeating header (\trhdr -- titles + column headers).
.rtf_rows <- function(path) {
  txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
  chunks <- strsplit(txt, "\\trowd", fixed = TRUE)[[1]][-1]
  lapply(chunks, function(chunk) {
    m <- regmatches(chunk, gregexpr("\\\\cellx(-?[0-9]+)", chunk))[[1]]
    list(
      cellx = as.integer(sub("\\cellx", "", m, fixed = TRUE)),
      header = grepl("\\trhdr", chunk, fixed = TRUE),
      chunk = chunk
    )
  })
}

# Visible text of each \cell in a row chunk: NBSP/hex escapes count one char,
# control words and group braces are stripped.
.rtf_cell_text <- function(chunk) {
  # split on \cell but NOT \cellx (the width definitions in the prelude)
  cells <- strsplit(chunk, "\\\\cell(?!x)", perl = TRUE)[[1]]
  if (length(cells) < 2L) {
    return(character(0))
  }
  cells <- cells[-length(cells)]
  vapply(
    cells,
    function(x) {
      x <- gsub("\\u160?", " ", x, fixed = TRUE)
      x <- gsub("\\~", " ", x, fixed = TRUE) # NBSP control symbol (indent)
      x <- gsub("\\\\'[0-9a-fA-F]{2}", "#", x)
      x <- gsub("\\\\[a-zA-Z]+-?[0-9]*[ ]?", "", x)
      x <- gsub("[{}\n\r]", "", x)
      x
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# A CDISC-shaped fixture: three verbose arms and a RACE category whose level
# labels are the widest strings a demographics stub carries.
.write_race_adsl <- function(dir) {
  arms <- c("Placebo", "Xanomeline High Dose", "Xanomeline Low Dose")
  races <- c(
    "AMERICAN INDIAN OR ALASKA NATIVE",
    "BLACK OR AFRICAN AMERICAN",
    "WHITE"
  )
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:12),
    TRT01P = rep(arms, 4),
    AGE = c(30, 40, 50, 60, 55, 33, 44, 51, 62, 48, 39, 57),
    RACE = rep(races, 4),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl_race.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.race_object <- function() {
  object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    title = "Demographics and Baseline Characteristics",
    footnotes = "Safety Population.",
    options = list(number = "14.1.1", number_label = "Table"),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", label = "Age (years)", role_type = "measure"),
          data_item(name = "RACE", label = "Race", role_type = "category")
        )
      )
    )
  )
}

test_that("every body cell fits its pinned column with slack (no exact-fit cellx)", {
  dir <- withr::local_tempdir()
  pq <- .write_race_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .race_object()
  out <- file.path(dir, "race.rtf")
  render_rtf(build_ard(con, obj), obj, out)

  rows <- .rtf_rows(out)
  ncol_full <- max(vapply(rows, function(r) length(r$cellx), integer(1)))
  body <- Filter(function(r) !r$header && length(r$cellx) == ncol_full, rows)
  expect_gt(length(body), 5L)

  gaph <- 216L # \trgaph108: 108 twips of cell padding per side
  char <- 120L # 10pt mono: one character = 6pt = 120 twips
  for (r in body) {
    widths <- diff(c(0L, r$cellx))
    texts <- .rtf_cell_text(r$chunk)
    expect_length(texts, length(widths))
    for (i in seq_along(widths)) {
      # Content + padding must fit with real room over -- 36 twips proves the
      # column is not the exact-fit width that wraps under metric drift.
      expect_gte(widths[[i]] - gaph, char * nchar(texts[[i]]) + 36L)
    }
  }

  # The pinned table never overflows the printable area (letter landscape,
  # 1in margins = 9.0in).
  expect_lte(max(unlist(lapply(rows, `[[`, "cellx"))), 12960L)
})

test_that("pinned widths are the autofit widths plus the documented slack", {
  dir <- withr::local_tempdir()
  pq <- .write_race_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .race_object()
  ard <- build_ard(con, obj)
  disp <- render_display(ard, obj)
  arms <- setdiff(names(disp), c("label", "group", "stat_label", ".page"))

  # The spec exactly as render_spec builds it, minus the width pinning.
  unpinned <- tabular::tabular(
    disp,
    titles = arpillar:::.rtf_titles(obj),
    footnotes = arpillar:::.rtf_footnotes(obj)
  )
  unpinned <- arpillar:::.apply_cols(unpinned, arms)
  unpinned <- tabular::headers(unpinned, "Treatment Group" = arms)

  # The group col_spec width is "auto" (tabular autofits grouped columns);
  # pinning only applies to the pinnable (numeric-width) columns, so drop
  # "auto" widths from the slack comparison.
  .numeric_widths <- function(spec) {
    w <- vapply(
      tabular::as_grid(spec)@metadata$cols,
      function(cs) suppressWarnings(as.numeric(cs@width)),
      numeric(1)
    )
    w[!is.na(w)]
  }
  w0 <- .numeric_widths(unpinned)
  w1 <- .numeric_widths(render_spec(ard, obj))
  expect_equal(w1, w0 + arpillar:::.RTF_WIDTH_SLACK_IN, tolerance = 1e-8)
})

test_that("a page-overflowing table defers to tabular's shrink, gaining no slack", {
  dir <- withr::local_tempdir()
  arms <- sprintf("Investigational Treatment Arm %02d", 1:8)
  df <- data.frame(
    USUBJID = sprintf("S%03d", 1:96),
    TRT01P = rep(arms, 12),
    AGE = rep(c(30, 40, 50, 60, 55, 33, 44, 51, 62, 48, 39, 57), 8),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl_wide.parquet")
  nanoparquet::write_parquet(df, pq)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    title = "Overflow",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", role_type = "measure")
        )
      )
    )
  )
  # tabular's content mode leaves natural widths and warns -- it never
  # shrinks below content. Pinning must not fight that: with no spare
  # printable room the slack is zero, so the pinned geometry is EXACTLY the
  # natural geometry (overflow included), not natural + slack.
  ard <- build_ard(con, obj)
  disp <- render_display(ard, obj)
  arms <- setdiff(names(disp), c("label", "group", "stat_label", ".page"))
  unpinned <- tabular::tabular(
    disp,
    titles = arpillar:::.rtf_titles(obj),
    footnotes = arpillar:::.rtf_footnotes(obj)
  )
  unpinned <- arpillar:::.apply_cols(unpinned, arms)
  unpinned <- tabular::headers(unpinned, "Treatment Group" = arms)
  .numeric_widths <- function(spec) {
    w <- suppressWarnings(vapply(
      tabular::as_grid(spec)@metadata$cols,
      function(cs) suppressWarnings(as.numeric(cs@width)),
      numeric(1)
    ))
    w[!is.na(w)]
  }
  w0 <- .numeric_widths(unpinned)
  expect_gt(sum(w0), arpillar:::.RTF_PRINTABLE_IN) # the fixture DOES overflow

  # Both of tabular's own signals surface through render_rtf -- the
  # grid-resolution warning and the backend's off-page warning -- and the
  # pinning pass adds no third warning of its own.
  out <- file.path(dir, "wide.rtf")
  w <- testthat::capture_warnings(render_rtf(ard, obj, out))
  expect_length(w, 2L)
  expect_match(w, "exceed the available content width", all = FALSE)
  expect_match(w, "wider than the printable area", all = FALSE)
  w1 <- suppressWarnings(.numeric_widths(suppressWarnings(render_spec(
    ard,
    obj
  ))))
  expect_equal(w1, w0, tolerance = 1e-8)
})

test_that("the tabular grid keeps exposing resolved numeric widths (upgrade tripwire)", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  spec <- render_spec(build_ard(con, obj), obj)
  cols <- tabular::as_grid(spec)@metadata$cols

  # .pin_col_widths() reads `cols[[nm]]@width` as resolved inches; if a
  # tabular upgrade moves this surface, fail HERE, not as a wrap in Word.
  # The `group` stub carries usage = "group" (rendered as a header row,
  # not a visible cell column), so its width is intentionally "auto".
  # Only visible columns need a numeric width to pin.
  expect_gte(length(cols), 3L)
  visible <- Filter(function(cs) !identical(cs@usage, "group"), cols)
  expect_true(all(vapply(
    visible,
    function(cs) is.numeric(cs@width) && !is.na(cs@width) && cs@width > 0,
    logical(1)
  )))
})

# ---- options$stats: measure statistic selection -----------------------------

test_that("options$stats filters and orders the measure statistic rows", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  obj <- S7::set_props(obj, options = list(stats = c("Median", "n")))
  disp <- render_display(build_ard(con, obj), obj)

  # Every Age-block row's `stat_label`, in emitted order. Group headers
  # and the between-block blank are now emitted by tabular at render
  # time (not carried in the display frame), so no header / spacer
  # entries appear here.
  age_rows <- disp$stat_label[disp$group == "Age (years)"]
  # Exactly the selected rows, in the OPTION's order (Median before n).
  expect_identical(age_rows, c("Median", "n"))
})

test_that("an unknown stats label is ignored, never an error", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  obj <- S7::set_props(obj, options = list(stats = c("Median", "Mode")))
  disp <- render_display(build_ard(con, obj), obj)
  age_rows <- disp$stat_label[disp$group == "Age (years)"]
  expect_identical(age_rows, "Median")

  # All-unknown (or empty) falls back to the full default block.
  none <- S7::set_props(obj, options = list(stats = "Mode"))
  disp2 <- render_display(build_ard(con, none), none)
  expect_true(all(
    c("n", "Mean (SD)", "Median", "Q1, Q3", "Min, Max") %in%
      disp2$stat_label
  ))
})

test_that("absent stats renders the full default block (golden-stable)", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  ard <- build_ard(con, obj)
  base <- render_display(ard, obj)
  full <- S7::set_props(
    obj,
    options = list(stats = c("n", "Mean (SD)", "Median", "Q1, Q3", "Min, Max"))
  )
  # The explicit full default and the absent option render IDENTICALLY --
  # the default-elision arframe applies can never change the bytes.
  expect_identical(render_display(build_ard(con, full), full), base)
})

# ---- layout options (.LAYOUT_SCHEMA consumers) ------------------------------

test_that("a layout-free object attaches NO preset (legacy byte path)", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  spec <- render_spec(build_ard(con, obj), obj)
  # No preset on the spec: the emit renders under the tabular factory
  # defaults, byte-identical to the pre-layout engine (the goldens pin it).
  expect_null(spec@preset)
})

test_that("geometry options land on the spec's preset", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- S7::set_props(
    .demo_object(),
    options = list(
      orientation = "portrait",
      paper = "a4",
      margins = c(1, 0.75, 1, 0.75),
      font_family = "sans",
      font_size = 8,
      width_mode = "window"
    )
  )
  spec <- render_spec(build_ard(con, obj), obj)
  expect_identical(spec@preset@orientation, "portrait")
  expect_identical(spec@preset@paper_size, "a4")
  expect_identical(as.numeric(spec@preset@margins), c(1, 0.75, 1, 0.75))
  expect_identical(spec@preset@font_family, "sans")
  expect_identical(as.numeric(spec@preset@font_size), 8)
  expect_identical(spec@preset@width_mode, "window")
})

test_that("printable width follows paper, orientation, and margins", {
  obj <- .demo_object()
  # Defaults reproduce the historic letter-landscape constant.
  expect_identical(arpillar:::.printable_width_in(obj), 9.0)
  # Portrait A4 with 0.75in left/right margins: 8.27 - 1.5 = 6.77.
  o2 <- S7::set_props(
    obj,
    options = list(
      orientation = "portrait",
      paper = "a4",
      margins = c(1, 0.75, 1, 0.75)
    )
  )
  expect_equal(arpillar:::.printable_width_in(o2), 6.77)
  # A malformed margins vector falls back to the 1in default (forgiving).
  o3 <- S7::set_props(obj, options = list(margins = c(1, 2)))
  expect_identical(arpillar:::.printable_width_in(o3), 9.0)
})

test_that("pinned widths fit the printable page under the tightest geometry", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- S7::set_props(
    .demo_object(),
    options = list(orientation = "portrait", paper = "a4", font_size = 8)
  )
  spec <- render_spec(build_ard(con, obj), obj)
  grid <- tabular::as_grid(spec)
  # Drop "auto" (grouped) widths -- they contribute no fixed inches.
  widths <- vapply(
    grid@metadata$cols,
    function(cs) suppressWarnings(as.numeric(cs@width)),
    numeric(1)
  )
  widths <- widths[!is.na(widths)]
  expect_lte(sum(widths), arpillar:::.printable_width_in(obj))
})

test_that("header_n stamps the population N under each arm header", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- S7::set_props(.demo_object(), options = list(header_n = "(N={n})"))
  ard <- build_ard(con, obj)
  labs <- arpillar:::.header_n_labels(as.data.frame(ard), obj, c("A", "B"))
  # Population N per arm is 4 (8 subjects, 2 arms) -- NOT AGE's non-missing
  # 3: the max-over-N scan picks the category denominator (population base).
  expect_identical(labs[["A"]], "A\n(N=4)")
  expect_identical(labs[["B"]], "B\n(N=4)")

  # The labels ride the rendered grid's arm col_specs.
  spec <- render_spec(ard, obj)
  grid <- tabular::as_grid(spec)
  grid_labs <- vapply(grid@metadata$cols, function(cs) cs@label, character(1))
  expect_in(c("A\n(N=4)", "B\n(N=4)"), grid_labs)
})

test_that("header_n is forgiving: an arm with no N keeps its bare label", {
  obj <- S7::set_props(.demo_object(), options = list(header_n = "(N={n})"))
  d <- data.frame(stat_name = character(0))
  d$group1_level <- list()
  d$stat <- list()
  labs <- arpillar:::.header_n_labels(d, obj, c("A", "B"))
  expect_identical(unname(labs), c("A", "B"))
})

test_that(".rtf_titles appends options$titles after the main title", {
  obj <- S7::set_props(
    .demo_object(),
    options = list(number = "14.1.1", titles = c("Title 2", "", NA, "Title 3"))
  )
  expect_identical(
    arpillar:::.rtf_titles(obj),
    c("Table 14.1.1", "Demographics", "Title 2", "Title 3")
  )
})

test_that("a render-time band token aborts: the deterministic-emit guard", {
  obj <- S7::set_props(
    .demo_object(),
    options = list(pagefoot = list(left = "Program: x.R", right = "{datetime}"))
  )
  expect_error(
    arpillar:::.band_opt(obj, "pagefoot"),
    class = "arpillar_error_input"
  )
  expect_snapshot(error = TRUE, arpillar:::.band_opt(obj, "pagefoot"))
})

test_that("band strings keep the deterministic page tokens", {
  obj <- S7::set_props(
    .demo_object(),
    options = list(
      pagehead = list(
        left = "Protocol: XYZ-1001",
        center = "Draft",
        right = "Page {page} of {npages}"
      )
    )
  )
  band <- arpillar:::.band_opt(obj, "pagehead")
  expect_identical(band$right, "Page {page} of {npages}")
})

# ---- data_item@levels (order / include / display-as / expected) -------------

test_that("empty levels metadata is the identity (golden-stable)", {
  obs <- c("F", "M")
  expect_identical(
    arpillar:::.resolve_levels(obs, list()),
    list(values = obs, display = obs)
  )
})

test_that(".resolve_levels orders, excludes, recodes, and adds expected rows", {
  meta <- list(
    list(value = "M", display = "Male"),
    list(value = "U", expected = TRUE),
    list(value = "F", include = FALSE)
  )
  lv <- arpillar:::.resolve_levels(c("F", "M"), meta)
  # M leads (declared order), F is excluded, U renders though unobserved.
  expect_identical(lv$values, c("M", "U"))
  expect_identical(lv$display, c("Male", "U"))

  # A declared-but-unobserved level WITHOUT expected never renders.
  lv2 <- arpillar:::.resolve_levels(c("F", "M"), list(list(value = "X")))
  expect_false("X" %in% lv2$values)
  # Observed-but-undeclared levels follow the declared block in ARD order.
  lv3 <- arpillar:::.resolve_levels(
    c("F", "M", "OTHER"),
    list(list(value = "M"))
  )
  expect_identical(lv3$values, c("M", "F", "OTHER"))
})

test_that("level exclusion never moves the other levels' percentages", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  base_obj <- .demo_object()
  ard <- build_ard(con, base_obj)
  base <- render_display(ard, base_obj)
  f_row <- base[trimws(base$label) == "F", ]

  drop_m <- object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    title = "Demographics",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(
            name = "SEX",
            role_type = "category",
            levels = list(list(value = "M", include = FALSE))
          )
        )
      )
    )
  )
  d2 <- render_display(build_ard(con, drop_m), drop_m)
  expect_false(any(trimws(d2$label) == "M"))
  # F's cells are IDENTICAL: percent denominators are the arm population
  # N, never the displayed-level sum.
  f2 <- d2[trimws(d2$label) == "F", ]
  expect_identical(f2$A, f_row$A)
  expect_identical(f2$B, f_row$B)
})

test_that("an expected level renders as a zero row on real cells", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(
            name = "SEX",
            role_type = "category",
            levels = list(
              list(value = "F"),
              list(value = "M"),
              list(value = "UNDIFFERENTIATED", expected = TRUE)
            )
          )
        )
      )
    )
  )
  d <- render_display(build_ard(con, obj), obj)
  u <- d[d$stat_label == "UNDIFFERENTIATED", ]
  expect_identical(nrow(u), 1L)
  expect_match(u$A, "^0")
})

# ---- GROUP ADVANCED: arm order, arm recode, Total column --------------------

test_that("treatment @levels reorders and recodes arms; Total pins last", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    options = list(total = TRUE, header_n = "(N={n})"),
    roles = list(
      role(
        slot = "treatment",
        items = list(data_item(
          name = "TRT01P",
          levels = list(
            list(value = "B", display = "Drug B"),
            list(value = "A")
          )
        ))
      ),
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
  disp <- render_display(ard, obj)
  # Declared order (B before A), pooled Total pinned last.
  expect_identical(names(disp), c("group", "stat_label", "B", "A", "Total"))
  # Pooled Total n for AGE = 7 (S03 is NA in the fixture) -- pooling
  # respects missingness.
  n_row <- disp[disp$stat_label == "n", ]
  expect_identical(n_row$Total, "7")

  labs <- arpillar:::.header_n_labels(
    as.data.frame(ard),
    obj,
    c("B", "A", "Total")
  )
  expect_identical(labs[["B"]], "Drug B\n(N=4)")
  expect_identical(labs[["Total"]], "Total\n(N=8)")
})

test_that("arm exclusion drops the column; metadata never synthesizes an arm", {
  obs <- c("A", "B")
  # include = FALSE drops B.
  expect_identical(
    arpillar:::.apply_arm_levels(obs, list(list(value = "B", include = FALSE))),
    "A"
  )
  # expected = TRUE on an unobserved arm is IGNORED (no all-zero columns).
  expect_identical(
    arpillar:::.apply_arm_levels(obs, list(list(value = "C", expected = TRUE))),
    obs
  )
  # Metadata that would leave zero arms falls back to the observed set.
  expect_identical(
    arpillar:::.apply_arm_levels(
      obs,
      list(
        list(value = "A", include = FALSE),
        list(value = "B", include = FALSE)
      )
    ),
    obs
  )
})

test_that("total = TRUE pools the occurrence denominator too", {
  # The occurrence Total needs BOTH frames pooled (event + population);
  # exercise through the public seam on a minimal AE fixture.
  dir <- withr::local_tempdir()
  adsl <- data.frame(
    USUBJID = sprintf("S%02d", 1:6),
    TRT01P = rep(c("A", "B"), 3),
    stringsAsFactors = FALSE
  )
  adae <- data.frame(
    USUBJID = c("S01", "S01", "S02", "S03", "S04"),
    TRT01P = c("A", "A", "B", "A", "B"),
    AEDECOD = c("Nausea", "Nausea", "Nausea", "Headache", "Nausea"),
    stringsAsFactors = FALSE
  )
  p1 <- file.path(dir, "adsl.parquet")
  p2 <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(adsl, p1)
  nanoparquet::write_parquet(adae, p2)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", p1)
  register_dataset(con, "ADAE", p2)

  obj <- object(
    id = "ae1",
    type = "occurrence",
    dataset = "ADAE",
    options = list(population = "ADSL", total = TRUE),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(slot = "hierarchy", items = list(data_item(name = "AEDECOD")))
    )
  )
  disp <- render_display(build_ard(con, obj), obj)
  # Occurrence keeps the legacy single-`label` stub shape (SOC header rows
  # carry their own n(pct) that a synthesised group-header could not).
  expect_identical(names(disp), c("label", "A", "B", "Total"))
  # Nausea: S01 + S02 + S04 = 3 subjects of 6 -> "3 (50.0)" pooled.
  nausea <- disp[disp$label == "Nausea", ]
  expect_match(nausea$Total, "^3")
})

# ---- spanning headers (options$spans) ---------------------------------------

test_that(".spans_opt normalizes bands and drops junk forgivingly", {
  obj <- S7::set_props(
    .demo_object(),
    options = list(
      spans = list(
        list(label = "Active", cols = c("B", "NOPE")),
        list(label = "", cols = "A"), # blank label -> dropped
        list(label = "Empty", cols = "ZZZ"), # no known cols -> dropped
        "not-a-list"
      )
    )
  )
  sp <- arpillar:::.spans_opt(obj, arms = c("A", "B"))
  expect_length(sp, 1L)
  expect_identical(sp[[1]], list(label = "Active", cols = "B"))
  # Nothing valid -> NULL -> the caller falls back to the default band.
  none <- S7::set_props(
    .demo_object(),
    options = list(spans = list(list(label = "", cols = character(0))))
  )
  expect_null(arpillar:::.spans_opt(none, arms = c("A", "B")))
})

test_that("no spans renders NO band (2026-07-04 default flip)", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  spec <- render_spec(build_ard(con, obj), obj)
  f <- file.path(dir, "default_band.rtf")
  tabular::emit(spec, f, format = "rtf")
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
  # No spans set = NO band (2026-07-04): the old implicit "Treatment
  # Group" band was a fabricated header the spec never asked for.
  expect_no_match(txt, "Treatment Group", fixed = TRUE)
})

test_that("options$spans replaces the default band in the emitted RTF", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- S7::set_props(
    .demo_object(),
    options = list(spans = list(list(label = "Study Arms", cols = c("A", "B"))))
  )
  spec <- render_spec(build_ard(con, obj), obj)
  f <- file.path(dir, "custom_band.rtf")
  tabular::emit(spec, f, format = "rtf")
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_match(txt, "Study Arms", fixed = TRUE)
  expect_no_match(txt, "Treatment Group", fixed = TRUE)
})

# ---- page-by / per-page N / banner / panels ---------------------------------

.pageby_adsl <- function(dir) {
  # NA-free (the .write_adsl NA rows draw a cards removal warning under a
  # two-variable .by).
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:8),
    TRT01P = c("A", "B", "A", "B", "A", "B", "A", "B"),
    AGE = c(30, 40, 50, 60, 55, 33, 44, 51),
    SEX = c("M", "F", "M", "F", "F", "M", "M", "F"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl_pb.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.pageby_object <- function() {
  object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    options = list(
      page_by = "SEX",
      page_n = "headers",
      page_banner = "Sex: {SEX}"
    ),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(data_item(name = "AGE", role_type = "measure"))
      )
    )
  )
}

test_that("page_by stacks one wide block per level with a .page column", {
  dir <- withr::local_tempdir()
  pq <- .pageby_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .pageby_object()
  disp <- render_display(build_ard(con, obj), obj)
  expect_true(".page" %in% names(disp))
  expect_setequal(unique(disp$.page), c("F", "M"))
  # Same column set on every page (arms computed on the FULL ARD).
  expect_identical(
    setdiff(names(disp), c("group", "stat_label", ".page")),
    c("A", "B")
  )
})

test_that("the page-by RTF carries left-aligned banners and per-page Ns", {
  dir <- withr::local_tempdir()
  pq <- .pageby_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .pageby_object()
  ard <- build_ard(con, obj)
  f1 <- file.path(dir, "pb1.rtf")
  f2 <- file.path(dir, "pb2.rtf")
  render_rtf(ard, obj, f1)
  render_rtf(ard, obj, f2)
  expect_identical(
    readBin(f1, "raw", file.info(f1)$size),
    readBin(f2, "raw", file.info(f2)$size)
  )
  txt <- paste(readLines(f1, warn = FALSE), collapse = "\n")
  expect_match(txt, "Sex: F", fixed = TRUE)
  expect_match(txt, "Sex: M", fixed = TRUE)
  # The banner is LEFT-aligned in RTF (user decision 2026-07-05,
  # supersedes the 2026-07-04 right-align variance): \ql on the banner
  # paragraph. HTML/canvas centers via CSS; both come from the same
  # arpillar path leaving alignment NA and letting each backend default.
  expect_match(txt, "\\ql {\\b Sex:", fixed = TRUE)
  # Per-page arm header Ns.
  expect_match(txt, "(N=", fixed = TRUE)

  golden <- file.path(dir, "pageby.rtf")
  render_rtf(ard, obj, golden)
  expect_snapshot_file(
    golden,
    name = "pageby.rtf",
    compare = compare_file_binary
  )
})

test_that("panels > 1 attaches pagination; 1/absent leaves the spec alone", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object()
  ard <- build_ard(con, obj)
  base <- render_spec(ard, obj)
  p2 <- S7::set_props(obj, options = list(panels = 2L))
  spec2 <- render_spec(ard, p2)
  expect_identical(spec2@pagination@panels, 2L)
  expect_null(base@pagination)
})

test_that("paging by a summarized variable drops its row block, not the render", {
  # Regression (live repro): page_by = SEX while SEX is ALSO a summarize
  # item made cards abort on the duplicated column. The page split now
  # removes the variable's own rows (submission convention).
  dir <- withr::local_tempdir()
  pq <- .pageby_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    options = list(page_by = "SEX"),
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
  disp <- render_display(build_ard(con, obj), obj)
  expect_true(".page" %in% names(disp))
  # SEX is the page-by variable and must not be emitted as a row block.
  expect_false(any(grepl("^SEX", disp$group)))
  expect_false(any(disp$stat_label %in% c("F", "M")))

  # Paging by the ONLY summarize variable is a clear classed error.
  lone <- object(
    id = "t2",
    type = "summary",
    dataset = "ADSL",
    options = list(page_by = "SEX"),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(data_item(name = "SEX", role_type = "category"))
      )
    )
  )
  expect_error(build_ard(con, lone), class = "arpillar_error_input")
})

test_that("a non-contiguous span is dropped, never an aborted render", {
  # Live repro: a band over arms A and C with B between them made tabular
  # abort at grid time. Forgiving contract: the band drops (default band
  # fallback); the fix is reordering arms in the treatment levels editor.
  obj <- S7::set_props(
    .demo_object(),
    options = list(spans = list(list(label = "Ends", cols = c("A", "C"))))
  )
  expect_null(arpillar:::.spans_opt(obj, arms = c("A", "B", "C")))
  # Contiguous after an arm reorder: kept, and cols normalize to arm order.
  sp <- arpillar:::.spans_opt(
    S7::set_props(
      .demo_object(),
      options = list(spans = list(list(label = "Ends", cols = c("C", "A"))))
    ),
    arms = c("B", "A", "C")
  )
  expect_identical(sp[[1]]$cols, c("A", "C"))
})

# ---- issue 2: the Setup arm decode relabels the OUTPUT column headers -------
# `theme$treatment$arms` (Setup > Treatment value->label) was written but read
# by nobody on the render path, so decoded labels never reached the columns.
# `.merge_arm_display` makes it the STUDY DEFAULT; a per-output Roles level
# display still wins; an empty theme is inert (byte-identical baseline).

test_that(".theme_arm_decode normalizes Setup arms; blank value/label dropped", {
  theme <- list(
    treatment = list(
      arms = list(
        list(value = "A", label = "Arm Alpha"),
        list(value = "B", label = "Arm Beta"),
        list(value = "C", label = ""), # blank label -> no recode
        list(value = "", label = "x") # blank value -> dropped
      )
    )
  )
  dec <- arpillar:::.theme_arm_decode(theme)
  expect_equal(length(dec), 2L)
  expect_equal(dec[[1]], list(value = "A", display = "Arm Alpha"))
  # No treatment block at all -> empty (the golden-safe path).
  expect_equal(arpillar:::.theme_arm_decode(list()), list())
})

test_that(".merge_arm_display: per-output display wins, study fills, empty inert", {
  role_meta <- list(
    list(value = "A", display = "Custom A"), # per-output override
    list(value = "B", display = NULL) # present, no override
  )
  theme <- list(
    treatment = list(
      arms = list(
        list(value = "A", label = "Study A"),
        list(value = "B", label = "Study B"),
        list(value = "C", label = "Study C") # study-only value -> appended
      )
    )
  )
  m <- arpillar:::.merge_arm_display(role_meta, theme)
  disp <- function(v) arpillar:::.meta_display(m, v)
  expect_equal(disp("A"), "Custom A") # per-output wins
  expect_equal(disp("B"), "Study B") # study fills the blank
  expect_equal(disp("C"), "Study C") # study-only arm added
  expect_equal(disp("Z"), "Z") # neither -> raw value
  # Empty theme is inert: role_meta returned verbatim.
  expect_identical(arpillar:::.merge_arm_display(role_meta, list()), role_meta)
})

test_that("arm column headers use the Setup arm decode when no per-output override", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- .demo_object() # TRT01P, arms A/B, NO per-output level display
  d <- as.data.frame(build_ard(con, obj))

  # Baseline: empty theme -> NULL labels -> tabular renders the raw arm values.
  expect_null(arpillar:::.header_n_labels(d, obj, c("A", "B"), list()))

  # With the Setup arm decode, the columns relabel to the study labels.
  theme <- list(
    treatment = list(
      arms = list(
        list(value = "A", label = "Active"),
        list(value = "B", label = "Placebo")
      )
    )
  )
  labs <- arpillar:::.header_n_labels(d, obj, c("A", "B"), theme)
  expect_equal(labs[["A"]], "Active")
  expect_equal(labs[["B"]], "Placebo")
})
