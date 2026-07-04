# Structural + round-trip tests for the figure PAPER rasterizer,
# render_figure_rtf(). We do NOT byte-golden the embedded PNG raster (not
# reproducible across libpng / platform -- hardening report section 6, delta 4);
# instead we assert the RTF is valid and carries an embedded image, and that the
# paper path consumes the SAME ggplot as the screen path (the round-trip).

.rtf_advs <- function(dir) {
  df <- data.frame(
    AVISIT = rep(c("Week 1", "Week 2"), each = 6),
    TRT01P = rep(c("A", "B"), 6),
    AVAL = c(10, 12, 11, 13, 9, 14, 15, 17, 16, 18, 14, 19),
    # CNSR: 0 = event, 1 = censored -- carried so the km leg has an event var.
    CNSR = c(0, 0, 1, 0, 0, 1, 0, 0, 1, 0, 0, 1),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.rtf_fig_object <- function(type) {
  if (type == "km") {
    return(object(
      id = "r_km",
      type = "km",
      dataset = "ADVS",
      title = "Kaplan-Meier of Time to Event",
      footnotes = "Safety Population.",
      roles = list(
        role(
          slot = "time",
          items = list(data_item(
            name = "AVAL",
            label = "Time",
            role_type = "measure"
          ))
        ),
        role(slot = "censor", items = list(data_item(name = "CNSR"))),
        role(slot = "group", items = list(data_item(name = "TRT01P")))
      )
    ))
  }
  object(
    id = paste0("r_", type),
    type = type,
    dataset = "ADVS",
    title = "Mean AVAL by Visit",
    footnotes = "Safety Population.",
    roles = list(
      role(slot = "x", items = list(data_item(name = "AVISIT"))),
      role(
        slot = "y",
        items = list(data_item(
          name = "AVAL",
          label = "Value",
          role_type = "measure"
        ))
      ),
      role(slot = "group", items = list(data_item(name = "TRT01P")))
    )
  )
}

.rtf_fig_con <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  pq <- .rtf_advs(dir)
  con <- engine_open()
  withr::defer(engine_close(con), envir = parent.frame())
  register_dataset(con, "ADVS", pq)
  con
}

test_that("render_figure_rtf writes a valid RTF with an embedded image", {
  con <- .rtf_fig_con()
  dir <- withr::local_tempdir()
  out <- file.path(dir, "line.rtf")

  ret <- render_figure_rtf(con, .rtf_fig_object("line"), out)
  expect_identical(ret, out)
  expect_true(file.exists(out))
  expect_gt(file.info(out)$size, 0)

  raw <- readBin(out, "raw", file.info(out)$size)
  head_txt <- rawToChar(raw[seq_len(min(length(raw), 16L))])
  expect_true(startsWith(head_txt, "{\\rtf1"))

  full <- rawToChar(raw)
  # An RTF-embedded image opens a \pict group; tabular emits a PNG blip.
  expect_true(grepl("\\pict", full, fixed = TRUE))
  expect_true(grepl("\\pngblip", full, fixed = TRUE))
})

test_that("the box figure also rasterizes to a valid image-bearing RTF", {
  con <- .rtf_fig_con()
  dir <- withr::local_tempdir()
  out <- file.path(dir, "box.rtf")
  render_figure_rtf(con, .rtf_fig_object("box"), out)

  full <- rawToChar(readBin(out, "raw", file.info(out)$size))
  expect_true(startsWith(full, "{\\rtf1"))
  expect_true(grepl("\\pict", full, fixed = TRUE))
})

test_that("the km figure (a patchwork) rasterizes to a valid image RTF", {
  con <- .rtf_fig_con()
  dir <- withr::local_tempdir()
  out <- file.path(dir, "km.rtf")

  # A km with risk_table on returns a patchwork; tabular::figure() must accept
  # it directly (verified: no grob wrap needed) and embed a PNG.
  ret <- render_figure_rtf(con, .rtf_fig_object("km"), out)
  expect_identical(ret, out)
  expect_true(file.exists(out))
  expect_gt(file.info(out)$size, 0)

  full <- rawToChar(readBin(out, "raw", file.info(out)$size))
  expect_true(startsWith(full, "{\\rtf1"))
  expect_true(grepl("\\pict", full, fixed = TRUE))
  expect_true(grepl("\\pngblip", full, fixed = TRUE))
})

test_that("the km paper path feeds tabular the same patchwork it screen-builds", {
  # The round-trip proof for km: intercept tabular::figure to capture the exact
  # composed patchwork the paper path hands it, then compare that captured
  # object's underlying patches to what render_ggplot() builds for the same
  # object. A patchwork's patches index via `[[`; each patch's built data is a
  # stable equality surface (its closures are not).
  con <- .rtf_fig_con()
  obj <- .rtf_fig_object("km")

  captured <- NULL
  real_figure <- tabular::figure
  local_mocked_bindings(
    figure = function(plot, ...) {
      captured <<- plot
      real_figure(plot, ...)
    },
    .package = "tabular"
  )

  out <- file.path(withr::local_tempdir(), "km-roundtrip.rtf")
  render_figure_rtf(con, obj, out)
  expect_true(file.exists(out))
  expect_s3_class(captured, "patchwork")

  screen <- render_ggplot(con, obj)
  # Both patches (curve, at-risk table) build to identical data -- one composed
  # plot, two rasterizers.
  expect_equal(
    ggplot2::ggplot_build(captured[[1]])$data,
    ggplot2::ggplot_build(screen[[1]])$data
  )
  expect_equal(
    ggplot2::ggplot_build(captured[[2]])$data,
    ggplot2::ggplot_build(screen[[2]])$data
  )
})

test_that("render_ggplot is deterministic -- two builds are identical", {
  con <- .rtf_fig_con()
  obj <- .rtf_fig_object("line")
  p1 <- render_ggplot(con, obj)
  p2 <- render_ggplot(con, obj)
  # The plots' data and layer geometry are identical -- the round-trip's
  # prerequisite (the same object can feed both rasterizers reproducibly).
  b1 <- ggplot2::ggplot_build(p1)
  b2 <- ggplot2::ggplot_build(p2)
  expect_equal(b1$data, b2$data)
})

test_that("render_figure_rtf feeds tabular the same plot render_ggplot builds", {
  # The round-trip proof: intercept tabular::figure to capture the exact plot
  # the paper path hands it, then compare that captured plot to what
  # render_ggplot() builds for the same object. If render_figure_rtf ever
  # constructed its own second plot, the captured object would differ and this
  # fails. (We mock only the external tabular::figure, never our own function,
  # so the proof rests on the real render_figure_rtf control flow.)
  con <- .rtf_fig_con()
  obj <- .rtf_fig_object("line")

  captured <- NULL
  # Grab the REAL figure() up front; the mock delegates to this saved reference
  # (calling tabular::figure inside the mock would re-enter the mock itself and
  # recurse infinitely, since the mock rebinds that very name).
  real_figure <- tabular::figure
  local_mocked_bindings(
    figure = function(plot, ...) {
      captured <<- plot
      real_figure(plot, ...)
    },
    .package = "tabular"
  )

  out <- file.path(withr::local_tempdir(), "roundtrip.rtf")
  render_figure_rtf(con, obj, out)
  expect_true(file.exists(out))

  # The plot tabular received is byte-for-byte the plot render_ggplot builds
  # for the same object -- one plot, two rasterizers.
  screen <- render_ggplot(con, obj)
  expect_equal(
    ggplot2::ggplot_build(captured)$data,
    ggplot2::ggplot_build(screen)$data
  )
})

test_that("the figure RTF shares the table title-block and source contract", {
  # Pure helper contract -- no ggplot render needed. Figures get the same
  # number line + title + population subtitle the table leg emits, and the
  # verbatim options$source rides the footnotes; with neither footnotes nor
  # source the figure keeps its no-footer NULL default.
  obj <- object(
    id = "f1",
    type = "line",
    dataset = "ADVS",
    title = "Mean AVAL by Visit",
    footnotes = "Safety Population.",
    options = list(
      number = "14.2.1",
      number_label = "Figure",
      source = "Source: ADVS - arframe 0.0.0.9000 - 2026-07-03"
    )
  )
  # Titles carry number + title only -- the footnote is a footnote, never
  # a promoted title line (2026-07-04).
  expect_identical(
    arpillar:::.rtf_titles(obj, placeholder = NULL),
    c("Figure 14.2.1", "Mean AVAL by Visit")
  )
  expect_identical(
    arpillar:::.fig_footnotes(obj),
    c("Safety Population.", "Source: ADVS - arframe 0.0.0.9000 - 2026-07-03")
  )

  bare <- object(id = "f2", type = "line", dataset = "ADVS", title = "T")
  expect_null(arpillar:::.fig_footnotes(bare))
})
