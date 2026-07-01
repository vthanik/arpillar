# GOLDEN GATE (figures): the vdiffr SVG oracle for the SCREEN render.
#
# Unlike the RTF table golden (a byte-identical raster), a figure golden is a
# VECTOR SVG of the ggplot -- vdiffr renders the plot to SVG and diffs it against
# a committed doppelganger. This is the visual oracle for `render_ggplot()`: a
# later change that alters the plot's geometry, scales, or theme fails here.
#
# We do NOT byte-golden the PNG raster the RTF path embeds (hardening report
# section 6, delta 4): a PNG is not reproducible across libpng / platform, so a
# raster byte-golden would flake. The SVG is the reproducible visual contract;
# the RTF path is guarded structurally in test-figure-rtf.R.
#
# vdiffr is a Suggests; skip cleanly where it is absent (e.g. a stripped CI).

# A FIXED figure fixture -- deterministic values so the SVG is stable and
# hand-checkable. Two arms, three visits, an arm- and visit-dependent mean with
# a small, fixed spread (so the CI has visible, stable width).
.golden_advs <- function(dir) {
  visits <- c("Week 1", "Week 2", "Week 4")
  arms <- c("Drug", "Placebo")
  grid <- expand.grid(
    rep_id = 1:5,
    AVISIT = visits,
    TRT01P = arms,
    stringsAsFactors = FALSE
  )
  vnum <- match(grid$AVISIT, visits)
  anum <- match(grid$TRT01P, arms)
  # rep_id centred so the per-cell spread is symmetric and fixed.
  df <- data.frame(
    AVISIT = grid$AVISIT,
    TRT01P = grid$TRT01P,
    AVAL = 20 + 4 * vnum - 3 * (anum - 1) + (grid$rep_id - 3),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.golden_fig_object <- function(type) {
  object(
    id = paste0("g_", type),
    type = type,
    dataset = "ADVS",
    title = if (type == "line") {
      "Mean (95% CI) of AVAL by Visit"
    } else {
      "Distribution of AVAL by Visit"
    },
    options = if (type == "box") list(mean_diamond = TRUE) else list(),
    roles = list(
      role(slot = "x", items = list(data_item(name = "AVISIT"))),
      role(
        slot = "y",
        items = list(
          data_item(
            name = "AVAL",
            label = "AVAL (units)",
            role_type = "measure"
          )
        )
      ),
      role(slot = "group", items = list(data_item(name = "TRT01P")))
    )
  )
}

.golden_fig_con <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  pq <- .golden_advs(dir)
  con <- engine_open()
  withr::defer(engine_close(con), envir = parent.frame())
  register_dataset(con, "ADVS", pq)
  con
}

test_that("mean-ci line figure matches its vdiffr SVG golden", {
  skip_if_not_installed("vdiffr")
  con <- .golden_fig_con()
  p <- render_ggplot(con, .golden_fig_object("line"))
  vdiffr::expect_doppelganger("mean-ci-line", p)
})

test_that("grouped box figure matches its vdiffr SVG golden", {
  skip_if_not_installed("vdiffr")
  con <- .golden_fig_con()
  p <- render_ggplot(con, .golden_fig_object("box"))
  vdiffr::expect_doppelganger("grouped-box", p)
})

# ---- Kaplan-Meier golden --------------------------------------------------

# A FIXED ADTTE-like fixture -- deterministic times / censoring so the survfit,
# the step curve, and the at-risk table are stable and hand-checkable. Two arms,
# a clean separation (Placebo events earlier), a few censored subjects per arm.
.golden_adtte <- function(dir) {
  arms <- rep(c("Drug", "Placebo"), each = 12)
  drug_time <- c(4, 7, 10, 10, 16, 20, 24, 30, 36, 42, 50, 60)
  placebo_time <- c(2, 5, 6, 8, 11, 14, 18, 22, 27, 33, 40, 48)
  drug_cnsr <- c(0, 0, 1, 0, 0, 0, 1, 0, 0, 1, 0, 0)
  placebo_cnsr <- c(0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0)
  df <- data.frame(
    TRT01P = arms,
    AVAL = c(drug_time, placebo_time),
    CNSR = c(drug_cnsr, placebo_cnsr),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adtte.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.golden_km_con <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  pq <- .golden_adtte(dir)
  con <- engine_open()
  withr::defer(engine_close(con), envir = parent.frame())
  register_dataset(con, "ADTTE", pq)
  con
}

.golden_km_object <- function() {
  object(
    id = "g_km",
    type = "km",
    dataset = "ADTTE",
    title = "Kaplan-Meier of Time to Event",
    roles = list(
      role(
        slot = "time",
        items = list(data_item(
          name = "AVAL",
          label = "Time to Event (days)",
          role_type = "measure"
        ))
      ),
      role(slot = "censor", items = list(data_item(name = "CNSR"))),
      role(slot = "group", items = list(data_item(name = "TRT01P")))
    )
  )
}

test_that("kaplan-meier figure matches its vdiffr SVG golden", {
  skip_if_not_installed("vdiffr")
  con <- .golden_km_con()
  p <- render_ggplot(con, .golden_km_object())
  vdiffr::expect_doppelganger("km-survival", p)
})
