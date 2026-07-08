# Functional theme-resolution tests: the study `theme` (Setup) acts as the
# default for a render-site option, and a per-output `options` value overrides
# it. test-golden_strip.R pins the BYTE-identity of the empty-theme leg; this
# file pins that a POPULATED theme actually changes the render (the "connect
# Setup to the report" contract), and that the per-output override still wins.

.rt_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:8),
    TRT01P = rep(c("A", "B"), 4),
    AGE = c(30, 40, 50, 60, 55, 33, 44, 51),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.rt_object <- function(options = list()) {
  object(
    id = "rt1",
    type = "summary",
    dataset = "ADSL",
    title = "Resolve",
    footnotes = "Resolve.",
    options = utils::modifyList(
      list(number = "1.1", number_label = "Table", source = "Source: rt"),
      options
    ),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", label = "Age", role_type = "measure")
        )
      )
    )
  )
}

.rt_render_txt <- function(con, obj, theme = list()) {
  ard <- build_ard(con, obj)
  f <- withr::local_tempfile(fileext = ".rtf")
  render_rtf(ard, obj, f, theme = theme)
  paste(readLines(f, warn = FALSE), collapse = "\n")
}

test_that("header-N resolves from theme$arm, gated by show_header_n; per-output wins", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  .rt_adsl(dir)
  con <- engine_open()
  on.exit(engine_close(con))
  register_dataset(con, "ADSL", file.path(dir, "adsl.parquet"))

  # (a) empty theme + no option -> NO N line (engine default; golden-strip byte)
  expect_no_match(.rt_render_txt(con, .rt_object()), "(N=", fixed = TRUE)

  # (b) theme supplies the template -> the (N=x) line appears (study default)
  th <- list(arm = list(header_n_format = "(N={n})"))
  expect_match(.rt_render_txt(con, .rt_object(), th), "(N=", fixed = TRUE)

  # (c) show_header_n = FALSE suppresses it even with a format present
  th_off <- list(arm = list(header_n_format = "(N={n})", show_header_n = FALSE))
  expect_no_match(
    .rt_render_txt(con, .rt_object(), th_off),
    "(N=",
    fixed = TRUE
  )

  # (d) a per-output options$header_n stands on its own (override / no theme)
  expect_match(
    .rt_render_txt(con, .rt_object(list(header_n = "(N={n})"))),
    "(N=",
    fixed = TRUE
  )
})

test_that("continuous stat rows resolve from theme$summaries$continuous", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  .rt_adsl(dir)
  con <- engine_open()
  on.exit(engine_close(con))
  register_dataset(con, "ADSL", file.path(dir, "adsl.parquet"))

  # default (empty theme) -> the full .MEASURE_ROWS block, incl. Min, Max
  full <- .rt_render_txt(con, .rt_object())
  expect_match(full, "Min, Max", fixed = TRUE)

  # study theme (Setup > Summaries) restricts the row set to n + Mean (SD)
  th <- list(
    summaries = list(
      continuous = list(
        list(label = "n", stats = "n"),
        list(label = "Mean (SD)", stats = c("mean", "sd"))
      )
    )
  )
  restricted <- .rt_render_txt(con, .rt_object(), th)
  expect_match(restricted, "Mean (SD)", fixed = TRUE)
  expect_no_match(restricted, "Min, Max", fixed = TRUE)
  expect_no_match(restricted, "Median", fixed = TRUE)
})

test_that("granular decimals resolve: per-stat absolute + per-variable base", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  .rt_adsl(dir)
  con <- engine_open()
  on.exit(engine_close(con))
  register_dataset(con, "ADSL", file.path(dir, "adsl.parquet"))

  # default base (d = 1): no cell carries 3 decimals (sd is the deepest, 2 dp)
  r_def <- .rt_render_txt(con, .rt_object())
  expect_no_match(r_def, "\\.[0-9]{3}")

  # per-stat absolute: sd -> 3 dp makes a 3-decimal number appear
  r_sd <- .rt_render_txt(con, .rt_object(), list(decimals = list(sd = 3L)))
  expect_match(r_sd, "\\.[0-9]{3}")

  # per-variable base: V|AGE = 2 renders AGE's min (30) at 2 dp ("30.00"),
  # which the 1-dp default ("30.0") never produces
  r_var <- .rt_render_txt(
    con,
    .rt_object(),
    list(decimals = list("V|AGE" = 2L))
  )
  expect_match(r_var, "30.00", fixed = TRUE)
  expect_no_match(r_def, "30.00", fixed = TRUE)
})

test_that("theme$decimals_by (arframe Setup register) drives per-variable dp", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  .rt_adsl(dir)
  con <- engine_open()
  on.exit(engine_close(con))
  register_dataset(con, "ADSL", file.path(dir, "adsl.parquet"))

  # arframe's Setup > Summaries writes a RULE LIST (`names` already encoded
  # `V|<col>`, one shared `dp`), NOT the inline `theme$decimals$["V|AGE"]` key.
  # The render must honour that shape identically -- this is the "connect
  # Setup's decimals table to the paper" wiring the register was dead without.
  r_by <- .rt_render_txt(
    con,
    .rt_object(),
    list(decimals_by = list(list(names = "V|AGE", dp = 2L)))
  )
  expect_match(r_by, "30.00", fixed = TRUE)

  # Empty register -> byte-identical to the default leg (golden-safe pass).
  r_def <- .rt_render_txt(con, .rt_object())
  expect_no_match(r_def, "30.00", fixed = TRUE)

  # A malformed rule (no `names`) must be skipped, never abort the render.
  expect_no_error(.rt_render_txt(
    con,
    .rt_object(),
    list(decimals_by = list(list(dp = 2L)))
  ))
})

test_that("an incomplete summaries row (no stat picked yet) never aborts the render", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  .rt_adsl(dir)
  con <- engine_open()
  on.exit(engine_close(con))
  register_dataset(con, "ADSL", file.path(dir, "adsl.parquet"))

  # Setup's "+ Add statistic row" commits a row with EMPTY `stats` before the
  # user picks a statistic; switching to the paper must NOT crash (regression:
  # an empty `parts` raised "subscript out of bounds" in .fmt_measure_cell,
  # surfaced live once the screen seam began honouring report@theme).
  # A lone empty row falls back to the default measure block.
  expect_no_error(
    only_empty <- .rt_render_txt(
      con,
      .rt_object(),
      list(
        summaries = list(
          continuous = list(
            list(label = "", stats = character(0))
          )
        )
      )
    )
  )
  expect_match(only_empty, "Median", fixed = TRUE)

  # A good row + an incomplete row: the good row renders, the empty one drops.
  expect_no_error(
    mixed <- .rt_render_txt(
      con,
      .rt_object(),
      list(
        summaries = list(
          continuous = list(
            list(label = "Mean", stats = "mean"),
            list(label = "", stats = character(0))
          )
        )
      )
    )
  )
  expect_match(mixed, "Age", fixed = TRUE)
})

test_that("a Setup summaries row selecting an extended atom renders its value", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  .rt_adsl(dir)
  con <- engine_open()
  on.exit(engine_close(con))
  register_dataset(con, "ADSL", file.path(dir, "adsl.parquet"))

  # Setup > Summaries can now select an atom cards never computed by default
  # (geomean); the render must SHOW its value, not a blank cell. .rt_adsl AGE is
  # c(30,40,50,60,55,33,44,51) with arm A = c(30,50,55,44); geomean(A) = 43.649,
  # rendered at the 1-dp base -> "43.6". This is the atom -> stat_name -> display
  # path end to end -- the vocabulary was DEAD (NA cell) before the extension.
  # Two rows so the stat labels render as their own leaves (tabular collapses a
  # single-stat group's label into the item header row).
  txt <- .rt_render_txt(
    con,
    .rt_object(),
    list(
      summaries = list(
        continuous = list(
          list(label = "Mean", stats = "mean"),
          list(label = "Geometric Mean", stats = "geomean")
        )
      )
    )
  )
  expect_match(txt, "Geometric Mean", fixed = TRUE)
  expect_match(txt, "43.6", fixed = TRUE)
})
