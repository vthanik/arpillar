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

# ---- Kaplan-Meier ---------------------------------------------------------

# A small ADTTE-like fixture: USUBJID, TRT01P (2 arms), AVAL (time, with a
# spread), CNSR (mostly 0 = event, some 1 = censored). Deterministic values so
# the survfit is stable.
.km_adtte <- function(dir) {
  arms <- rep(c("Drug", "Placebo"), each = 15)
  # A spread of event times per arm; Placebo events a touch earlier.
  drug_time <- c(3, 5, 8, 8, 12, 15, 18, 22, 25, 30, 33, 40, 44, 50, 60)
  placebo_time <- c(2, 4, 6, 7, 9, 11, 14, 17, 20, 24, 28, 32, 38, 45, 55)
  # CNSR: a handful of censored (1) subjects per arm, the rest events (0).
  drug_cnsr <- c(0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1)
  placebo_cnsr <- c(0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0)
  df <- data.frame(
    USUBJID = sprintf("S%03d", seq_len(30)),
    TRT01P = arms,
    AVAL = c(drug_time, placebo_time),
    CNSR = c(drug_cnsr, placebo_cnsr),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adtte.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.km_object <- function(options = list(), drop = character(0)) {
  slots <- list(
    time = role(
      slot = "time",
      items = list(data_item(
        name = "AVAL",
        label = "Time to Event (days)",
        role_type = "measure"
      ))
    ),
    censor = role(slot = "censor", items = list(data_item(name = "CNSR"))),
    group = role(slot = "group", items = list(data_item(name = "TRT01P")))
  )
  slots[drop] <- NULL
  object(
    id = "km1",
    type = "km",
    dataset = "ADTTE",
    title = "Kaplan-Meier of Time to Event",
    options = options,
    roles = unname(slots)
  )
}

.km_con <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  pq <- .km_adtte(dir)
  con <- engine_open()
  withr::defer(engine_close(con), envir = parent.frame())
  register_dataset(con, "ADTTE", pq)
  con
}

test_that("render_ggplot returns a patchwork for type = km (risk_table on)", {
  con <- .km_con()
  p <- render_ggplot(con, .km_object())
  # risk_table default TRUE composes the curve over the at-risk table.
  expect_s3_class(p, "patchwork")
})

test_that("risk_table = FALSE returns a bare (non-patchwork) ggplot", {
  con <- .km_con()
  p <- render_ggplot(con, .km_object(options = list(risk_table = FALSE)))
  expect_s3_class(p, "ggplot")
  expect_false(inherits(p, "patchwork"))
})

test_that("the tidy survfit steps have the expected strata, monotone surv", {
  con <- .km_con()
  raw <- arpillar:::.project_km(
    con,
    .km_object(),
    arpillar:::.km_roles(.km_object())
  )
  fit <- arpillar:::.km_fit(raw, 0)
  steps <- arpillar:::.km_steps(fit)

  expect_setequal(unique(steps$strata), c("Drug", "Placebo"))
  # Survival is monotone non-increasing within each stratum.
  by_strata <- split(steps$surv, steps$strata)
  for (s in by_strata) {
    expect_true(all(diff(s) <= 1e-9))
  }
  # Survival stays within [0, 1].
  expect_true(all(steps$surv >= 0 & steps$surv <= 1))
})

test_that("event_value flips which rows count as events", {
  con <- .km_con()
  raw <- arpillar:::.project_km(
    con,
    .km_object(),
    arpillar:::.km_roles(.km_object())
  )
  # CNSR: default event_value = 0 -> events are the CNSR == 0 rows; flipping to
  # event_value = 1 makes the censored rows the events. The two are complements.
  events_0 <- sum(raw$censor == 0L)
  events_1 <- sum(raw$censor == 1L)
  expect_gt(events_0, 0L)
  expect_gt(events_1, 0L)
  expect_identical(events_0 + events_1, nrow(raw))

  fit0 <- arpillar:::.km_fit(raw, 0)
  fit1 <- arpillar:::.km_fit(raw, 1)
  # survfit's n.event is a double; compare the total event count to the raw
  # 0/1 census under each event_value.
  expect_identical(as.integer(sum(fit0$n.event)), events_0)
  expect_identical(as.integer(sum(fit1$n.event)), events_1)
})

test_that("censor_marks and ci add layers to the km curve", {
  con <- .km_con()
  bare <- render_ggplot(
    con,
    .km_object(options = list(risk_table = FALSE, censor_marks = FALSE))
  )
  marked <- render_ggplot(
    con,
    .km_object(options = list(risk_table = FALSE, censor_marks = TRUE))
  )
  banded <- render_ggplot(
    con,
    .km_object(
      options = list(
        risk_table = FALSE,
        censor_marks = FALSE,
        ci = TRUE
      )
    )
  )
  # censor_marks adds one geom_point layer; ci adds two geom_step (lower/upper).
  expect_identical(length(marked$layers), length(bare$layers) + 1L)
  expect_identical(length(banded$layers), length(bare$layers) + 2L)
})

test_that("a missing time/censor/group km role aborts arpillar_error_input", {
  con <- .km_con()
  expect_error(
    render_ggplot(con, .km_object(drop = "time")),
    class = "arpillar_error_input"
  )
  expect_error(
    render_ggplot(con, .km_object(drop = "censor")),
    class = "arpillar_error_input"
  )
  expect_error(
    render_ggplot(con, .km_object(drop = "group")),
    class = "arpillar_error_input"
  )
})
