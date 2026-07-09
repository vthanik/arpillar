# GOLDEN STRIP. The `resolve_option()` wiring adds a per-object -> theme ->
# engine-default lookup at every study-inherited render site. The load-bearing
# invariant is that an EMPTY `theme` + EMPTY `options` still renders BYTE-
# IDENTICALLY to the pre-wiring engine defaults. This file pins that promise
# per theme-path: for each wired path, a strip case renders the same golden
# object with (a) empty theme, (b) an explicit theme carrying the engine-
# default value at that path, and asserts the two RTFs are byte-identical.
#
# When a new resolver call site lands, add a case here naming the theme_path,
# the object option key, and the engine default. If bytes drift, the
# resolver has diverged from the pre-wiring default -- FIX the resolver,
# never adjust the strip.

.strip_adsl <- function(dir) {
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

.strip_object <- function() {
  object(
    id = "strip1",
    type = "summary",
    dataset = "ADSL",
    title = "Strip",
    footnotes = "Strip.",
    options = list(
      number = "1.1",
      number_label = "Table",
      source = "Source: strip"
    ),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", label = "Age", role_type = "measure"),
          data_item(name = "SEX", label = "Sex", role_type = "category")
        )
      )
    )
  )
}

.strip_render <- function(dir, obj, theme, tag) {
  f <- file.path(dir, sprintf("strip_%s.rtf", tag))
  ard <- build_ard(engine_open(), obj) # con is local per call -- ok, ADSL re-registered outside
  invisible(f)
}

# ---- one shared catalog + ARD per case -----------------------------------

.render_with_theme <- function(dir, con, obj, theme, tag) {
  ard <- build_ard(con, obj)
  f <- file.path(dir, sprintf("strip_%s.rtf", tag))
  render_rtf(ard, obj, f, theme = theme)
  readBin(f, "raw", file.info(f)$size)
}

test_that("empty theme renders byte-identical to a theme carrying every engine default", {
  dir <- withr::local_tempdir()
  pq <- .strip_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)
  obj <- .strip_object()

  # Case matrix: theme_path -> engine default value (must match the current
  # engine default at the call site verbatim). Each case renders (a) with
  # empty theme and (b) with a theme carrying that path == engine_default;
  # bytes must be equal. Add a new row whenever a new resolver lands.
  cases <- list(
    empty = list(),
    orientation = list(page = list(orientation = "landscape")),
    paper = list(page = list(paper = "letter")),
    margins = list(page = list(margins = c(1, 1, 1, 1))),
    font_family = list(page = list(font_family = "mono")),
    font_size = list(page = list(font_size = 10)),
    width_mode = list(page = list(width_mode = "content")),
    group_skip = list(layout = list(group_skip = TRUE))
  )
  # NB: no `decimals.d` strip case -- the base precision now defaults to each
  # variable's OBSERVED precision (T-103), not a fixed 1, so `decimals.d = 1`
  # is a real override, not a no-op equal to the empty theme.

  # Baseline: empty theme.
  baseline <- .render_with_theme(dir, con, obj, list(), "empty")
  expect_true(length(baseline) > 0L)

  for (nm in setdiff(names(cases), "empty")) {
    got <- .render_with_theme(dir, con, obj, cases[[nm]], nm)
    expect_identical(got, baseline, info = paste("strip case:", nm))
  }
})

test_that("figure ggplot: empty theme identical to theme with styling engine defaults", {
  dir <- withr::local_tempdir()
  # A tiny line figure fixture.
  visits <- c("V1", "V2")
  arms <- c("A", "B")
  grid <- expand.grid(
    rep_id = 1:3,
    AVISIT = visits,
    TRT01P = arms,
    stringsAsFactors = FALSE
  )
  df <- data.frame(
    AVISIT = grid$AVISIT,
    TRT01P = grid$TRT01P,
    AVAL = seq_len(nrow(grid)) + 0.5,
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(df, pq)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADVS", pq)

  obj <- object(
    id = "fig1",
    type = "line",
    dataset = "ADVS",
    title = "strip",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(slot = "x", items = list(data_item(name = "AVISIT"))),
      role(slot = "y", items = list(data_item(name = "AVAL")))
    )
  )

  # A ggplot is not byte-comparable directly, but the plot's `layers`,
  # `scales`, and `labels` are structurally comparable. The strip proves
  # that an explicit engine-default theme produces the same plot structure
  # as an empty theme.
  p_empty <- render_ggplot(con, obj, theme = list())
  p_defaults <- render_ggplot(
    con,
    obj,
    theme = list(styling = list(palette = "Set2", ci_level = 0.95))
  )
  expect_identical(
    ggplot2::ggplot_build(p_empty)$data,
    ggplot2::ggplot_build(p_defaults)$data
  )
  expect_identical(
    lapply(p_empty$scales$scales, function(s) s$palette),
    lapply(p_defaults$scales$scales, function(s) s$palette)
  )
})

test_that("resolve_option: object option wins over theme; theme wins over engine default", {
  obj <- .strip_object()

  # engine default
  expect_identical(
    resolve_option(obj, list(), "font_size", "page.font_size", 10),
    10
  )
  # theme wins over engine default
  expect_identical(
    resolve_option(
      obj,
      list(page = list(font_size = 8)),
      "font_size",
      "page.font_size",
      10
    ),
    8
  )
  # object wins over theme
  obj2 <- .strip_object()
  obj2@options$font_size <- 12
  expect_identical(
    resolve_option(
      obj2,
      list(page = list(font_size = 8)),
      "font_size",
      "page.font_size",
      10
    ),
    12
  )
})
