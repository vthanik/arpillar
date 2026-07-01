# Unit tests for the figure screen rasterizer, render_ggplot(). No 'tabular',
# no vdiffr -- these assert the ggplot object's STRUCTURE (class, built-data
# geometry, finite error bars) and the role guards. The visual oracle is the
# vdiffr golden (test-golden-figures.R); the RTF path is test-figure-rtf.R.

# A small ADVS-like fixture: AVISIT (3 visits) x TRT01P (2 arms), AVAL numeric.
# Every (visit, arm) cell has >= 2 rows so the sample sd -- and thus the CI -- is
# always defined (n < 2 would collapse the bar, which a separate test covers).
.fig_advs <- function(dir) {
  visits <- c("Week 1", "Week 2", "Week 4")
  arms <- c("A", "B")
  grid <- expand.grid(
    rep_id = 1:4,
    AVISIT = visits,
    TRT01P = arms,
    stringsAsFactors = FALSE
  )
  # A visit- and arm-dependent mean plus a little spread, deterministic.
  vnum <- match(grid$AVISIT, visits)
  anum <- match(grid$TRT01P, arms)
  df <- data.frame(
    USUBJID = sprintf("S%03d", seq_len(nrow(grid))),
    AVISIT = grid$AVISIT,
    TRT01P = grid$TRT01P,
    AVAL = 10 + 3 * vnum + 2 * anum + grid$rep_id,
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.fig_object <- function(type, options = list()) {
  object(
    id = paste0("f_", type),
    type = type,
    dataset = "ADVS",
    title = "AVAL by Visit",
    options = options,
    roles = list(
      role(slot = "x", items = list(data_item(name = "AVISIT"))),
      role(
        slot = "y",
        items = list(
          data_item(
            name = "AVAL",
            label = "Value (units)",
            role_type = "measure"
          )
        )
      ),
      role(slot = "group", items = list(data_item(name = "TRT01P")))
    )
  )
}

.fig_con <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  pq <- .fig_advs(dir)
  con <- engine_open()
  withr::defer(engine_close(con), envir = parent.frame())
  register_dataset(con, "ADVS", pq)
  con
}

test_that("render_ggplot returns a ggplot for type = line", {
  con <- .fig_con()
  p <- render_ggplot(con, .fig_object("line"))
  expect_s3_class(p, "ggplot")
  expect_s3_class(p, "gg")
})

test_that("render_ggplot returns a ggplot for type = box", {
  con <- .fig_con()
  p <- render_ggplot(con, .fig_object("box"))
  expect_s3_class(p, "ggplot")
  expect_s3_class(p, "gg")
})

test_that("line plot has one point per (x level x arm) and finite error bars", {
  con <- .fig_con()
  p <- render_ggplot(con, .fig_object("line"))
  built <- ggplot2::ggplot_build(p)

  # Layers are errorbar, line, point (in add order). Find the point + errorbar
  # layers by their computed columns rather than a positional guess.
  layers <- built$data
  point_layer <- Filter(
    function(d) {
      !is.null(d$shape) && !("ymin" %in% names(d)) && "y" %in% names(d)
    },
    layers
  )[[1]]
  # 3 visits x 2 arms = 6 plotted means.
  expect_identical(nrow(point_layer), 6L)

  eb_layer <- Filter(function(d) all(c("ymin", "ymax") %in% names(d)), layers)[[
    1
  ]]
  expect_identical(nrow(eb_layer), 6L)
  expect_true(all(is.finite(eb_layer$ymin)))
  expect_true(all(is.finite(eb_layer$ymax)))
  # A real interval: each cell has > 1 row so the bar has positive width.
  expect_true(all(eb_layer$ymax >= eb_layer$ymin))
  expect_true(any(eb_layer$ymax > eb_layer$ymin))
})

test_that("x axis is discrete (a factor) even for the line leg", {
  con <- .fig_con()
  p <- render_ggplot(con, .fig_object("line"))
  # The panel x scale is discrete for a factor axis.
  built <- ggplot2::ggplot_build(p)
  expect_true(built$layout$panel_scales_x[[1]]$is_discrete())
})

test_that("x_order option reorders the discrete x axis", {
  con <- .fig_con()
  p <- render_ggplot(
    con,
    .fig_object(
      "line",
      options = list(x_order = c("Week 4", "Week 2", "Week 1"))
    )
  )
  built <- ggplot2::ggplot_build(p)
  expect_identical(
    built$layout$panel_scales_x[[1]]$get_limits(),
    c("Week 4", "Week 2", "Week 1")
  )
})

test_that("mean_diamond adds an extra layer to the box plot", {
  con <- .fig_con()
  plain <- render_ggplot(con, .fig_object("box"))
  diamond <- render_ggplot(
    con,
    .fig_object("box", options = list(mean_diamond = TRUE))
  )
  expect_identical(length(diamond$layers), length(plain$layers) + 1L)
})

test_that("a missing x/y/group role aborts with class arpillar_error_input", {
  con <- .fig_con()

  no_group <- object(
    id = "bad",
    type = "line",
    dataset = "ADVS",
    roles = list(
      role(slot = "x", items = list(data_item(name = "AVISIT"))),
      role(
        slot = "y",
        items = list(data_item(name = "AVAL", role_type = "measure"))
      )
    )
  )
  expect_error(
    render_ggplot(con, no_group),
    class = "arpillar_error_input"
  )

  no_x <- object(
    id = "bad2",
    type = "box",
    dataset = "ADVS",
    roles = list(
      role(
        slot = "y",
        items = list(data_item(name = "AVAL", role_type = "measure"))
      ),
      role(slot = "group", items = list(data_item(name = "TRT01P")))
    )
  )
  expect_error(
    render_ggplot(con, no_x),
    class = "arpillar_error_input"
  )
})

test_that("an unsupported figure type aborts with class arpillar_error_input", {
  con <- .fig_con()
  bad <- object(
    id = "b",
    type = "scatter",
    dataset = "ADVS",
    roles = list(
      role(slot = "x", items = list(data_item(name = "AVISIT"))),
      role(
        slot = "y",
        items = list(data_item(name = "AVAL", role_type = "measure"))
      ),
      role(slot = "group", items = list(data_item(name = "TRT01P")))
    )
  )
  expect_error(render_ggplot(con, bad), class = "arpillar_error_input")
})
