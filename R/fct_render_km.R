# The Kaplan-Meier leg of the figure render seam.
#
# A "km" figure is roles-only, like line / box, but reads a DIFFERENT triple:
#   * "time"   -- the time-to-event measure (numeric).
#   * "censor" -- the censoring-status variable (e.g. CDISC CNSR).
#   * "group"  -- the arm (also accepts "treatment" / "strata").
#
# The raw (time, censor, group) rows are pushed down into DuckDB (filtered),
# `survival::survfit(Surv(time, event) ~ group)` is fitted in R, and everything
# the figure shows -- the step curve, the censor marks, the CI band, the at-risk
# table -- is derived by hand from the fit (no survminer / ggsurvfit dependency).
#
# The at-risk table is a small companion ggplot composed BELOW the curve with
# 'patchwork' at heights 4 : 1, sharing the curve's x range. `girafe(ggobj = .)`
# accepts a patchwork, and `tabular::figure()` rasterizes a patchwork directly to
# an embedded PNG -- so the SAME composed object feeds both the screen and the
# paper rasterizer, and the round-trip guarantee holds for km exactly as it does
# for line / box (one plot, two rasterizers).

# ---- .gg_km ---------------------------------------------------------------

#' The Kaplan-Meier figure: raw survival rows, survfit in R, curve + at-risk.
#'
#' Extracts the km roles (time / censor / group), pushes the three raw columns
#' down (filtered), fits `survfit()`, and builds the step curve. When
#' `options$risk_table` is TRUE, composes an at-risk table below the curve with
#' 'patchwork' and returns the `patchwork`; otherwise returns the bare curve
#' ggplot.
#' @noRd
.gg_km <- function(con, object, theme = list()) {
  roles <- .km_roles(object)
  raw <- .project_km(con, object, roles)
  fit <- .km_fit(raw, .fig_opt(object, "event_value", theme))

  steps <- .km_steps(fit)
  curve <- .gg_km_curve(steps, object, roles, theme)

  if (!isTRUE(.fig_opt(object, "risk_table", theme))) {
    return(curve)
  }
  breaks <- .km_breaks(steps, object)
  risk <- .km_risk(fit, breaks)
  table <- .gg_km_risk(risk, breaks, roles)
  .km_compose(curve, table)
}

# ---- role extraction ------------------------------------------------------

#' The time / censor / group km roles plus labels, or abort.
#'
#' Mirrors `.figure_roles` but for the km triple. `"group"` also matches a
#' `"treatment"` or `"strata"` slot. Each slot must hold exactly one item.
#' @noRd
.km_roles <- function(object) {
  time <- .one_km_item(object, "time")
  censor <- .one_km_item(object, "censor")
  group <- .one_km_item(object, c("group", "treatment", "strata"))
  list(
    time = time@name,
    censor = censor@name,
    group = group@name,
    time_label = .item_label(time),
    group_label = .item_label(group)
  )
}

#' The single data_item filling one of `slots`, or abort with a km message.
#' @noRd
.one_km_item <- function(object, slots) {
  r <- .find_role(object, slots)
  if (is.null(r) || length(r@items) == 0L) {
    cli::cli_abort(
      c(
        "Cannot render a Kaplan-Meier figure.",
        "x" = "The figure has no {.val {slots[[1L]]}} role with a variable.",
        "i" = "A KM figure needs a {.val time}, a {.val censor}, and a {.val group} role."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  if (length(r@items) != 1L) {
    cli::cli_abort(
      c(
        "Cannot render a Kaplan-Meier figure.",
        "x" = "The {.val {slots[[1L]]}} role must hold exactly one variable.",
        "i" = "It currently holds {length(r@items)}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  r@items[[1L]]
}

# ---- pushdown -------------------------------------------------------------

#' Project the three raw km columns (filtered), renamed time / censor / group.
#'
#' Same pushdown shape as `.project_raw` (the box leg): only the needed columns
#' leave DuckDB, scoped by `object@filters`, in a deterministic row order.
#' @noRd
.project_km <- function(con, object, roles) {
  entry <- .require_entry(con, object@dataset, "WORK")
  dbcon <- con@con
  qview <- DBI::dbQuoteIdentifier(dbcon, entry$view_name)
  qt <- DBI::dbQuoteIdentifier(dbcon, roles$time)
  qc <- DBI::dbQuoteIdentifier(dbcon, roles$censor)
  qg <- DBI::dbQuoteIdentifier(dbcon, roles$group)

  known <- .describe_cols(dbcon, qview)
  .require_present(
    c(roles$time, roles$censor, roles$group),
    known,
    object@dataset
  )
  where <- .filter_sql(object@filters %||% list(), known, dbcon)

  sql <- paste0(
    "SELECT ",
    qt,
    " AS time, ",
    qc,
    " AS censor, ",
    qg,
    " AS \"group\" FROM ",
    qview
  )
  if (nzchar(where)) {
    sql <- paste0(sql, " WHERE ", where)
  }
  # Deterministic row order so the survfit strata order (and thus the curve /
  # at-risk factor levels) is stable run to run.
  sql <- paste0(sql, " ORDER BY \"group\", time")
  out <- DBI::dbGetQuery(dbcon, sql)
  out$group <- as.character(out$group)
  out
}

# ---- survfit + tidy extraction --------------------------------------------

#' Fit `Surv(time, event) ~ group`, with `event = (censor == event_value)`.
#'
#' `event_value` is the censor-var value that denotes an EVENT (CDISC `CNSR`:
#' 0 = event, 1 = censored), so the default `0` flips `CNSR` into a 0/1 event
#' indicator. A `group` factor pins the stratum order to the query's row order.
#' @noRd
.km_fit <- function(raw, event_value) {
  event <- as.integer(raw$censor == event_value)
  strata <- factor(raw$group, levels = unique(raw$group))
  df <- data.frame(time = raw$time, event = event, strata = strata)
  survival::survfit(survival::Surv(time, event) ~ strata, data = df)
}

#' The tidy step data frame from a survfit object.
#'
#' `survfit` stores `time` / `surv` / `n.censor` / `lower` / `upper` as FLAT
#' vectors and `strata` as per-stratum run lengths; expand the strata by hand
#' and strip the `strata=` prefix survfit prepends. Returns one row per step per
#' stratum, in stratum then time order.
#' @noRd
.km_steps <- function(fit) {
  strata <- rep(names(fit$strata), times = fit$strata)
  data.frame(
    time = fit$time,
    surv = fit$surv,
    n.censor = fit$n.censor,
    lower = fit$lower,
    upper = fit$upper,
    strata = .km_strip(strata),
    stringsAsFactors = FALSE
  )
}

#' Per-stratum n.risk at each `break`, tidied like `.km_steps`.
#'
#' `summary(fit, times = breaks, extend = TRUE)` reports n.risk at each requested
#' time per stratum; `extend` keeps a break past the last event (n.risk 0)
#' rather than dropping it.
#' @noRd
.km_risk <- function(fit, breaks) {
  sm <- summary(fit, times = breaks, extend = TRUE)
  data.frame(
    time = sm$time,
    n.risk = sm$n.risk,
    strata = .km_strip(as.character(sm$strata)),
    stringsAsFactors = FALSE
  )
}

#' Strip the `<var>=` prefix survfit prepends to each stratum label.
#' @noRd
.km_strip <- function(x) {
  sub("^[^=]*=", "", x)
}

#' The at-risk time breaks: `options$time_breaks`, else ~5 pretty breaks.
#'
#' A user-supplied `time_breaks` wins verbatim. Absent, derive ~5 pretty breaks
#' from 0 to the last observed step time, clipped to that range so the table
#' never shows breaks past the data (a trailing all-zero column).
#' @noRd
.km_breaks <- function(steps, object) {
  tb <- object@options$time_breaks
  if (!is.null(tb) && length(tb) > 0L) {
    return(sort(unique(as.numeric(tb))))
  }
  tmax <- max(steps$time, 0)
  brk <- pretty(c(0, tmax), n = 5)
  brk[brk >= 0 & brk <= tmax]
}

# ---- the curve + risk-table ggplots ---------------------------------------

#' The survival step curve: geom_step per stratum, optional censor + CI.
#' @noRd
.gg_km_curve <- function(steps, object, roles, theme = list()) {
  steps$strata <- factor(steps$strata, levels = unique(steps$strata))

  p <- ggplot2::ggplot(
    steps,
    ggplot2::aes(
      x = .data$time,
      y = .data$surv,
      colour = .data$strata,
      group = .data$strata
    )
  )
  if (isTRUE(.fig_opt(object, "ci", theme))) {
    p <- p +
      ggplot2::geom_step(
        ggplot2::aes(y = .data$lower),
        linetype = "dashed",
        na.rm = TRUE,
        show.legend = FALSE
      ) +
      ggplot2::geom_step(
        ggplot2::aes(y = .data$upper),
        linetype = "dashed",
        na.rm = TRUE,
        show.legend = FALSE
      )
  }
  p <- p + ggplot2::geom_step(na.rm = TRUE)
  if (isTRUE(.fig_opt(object, "censor_marks", theme))) {
    p <- p +
      ggplot2::geom_point(
        data = steps[steps$n.censor > 0L, , drop = FALSE],
        shape = 3, # a "+" glyph
        size = 2,
        na.rm = TRUE,
        show.legend = FALSE
      )
  }
  p +
    ggplot2::coord_cartesian(ylim = c(0, 1)) +
    .gg_km_chrome(object, roles, theme)
}

#' The at-risk companion table: n.risk as a text grid, arms as rows.
#'
#' Arms are ordered top-to-bottom to match the legend (reverse the factor so the
#' first arm sits on the top row). The x scale is the union of the curve's step
#' times and the breaks, so the columns align under the curve.
#' @noRd
.gg_km_risk <- function(risk, breaks, roles) {
  risk$strata <- factor(risk$strata, levels = rev(unique(risk$strata)))

  ggplot2::ggplot(
    risk,
    ggplot2::aes(x = .data$time, y = .data$strata, label = .data$n.risk)
  ) +
    ggplot2::geom_text(size = 3) +
    ggplot2::scale_x_continuous(limits = range(c(0, breaks))) +
    ggplot2::labs(x = NULL, y = NULL, title = "Number at risk") +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 10)
    )
}

#' Compose the curve over the at-risk table (patchwork, heights 4 : 1).
#'
#' Uses `patchwork::wrap_plots()` rather than the `/` operator: the operator's
#' dispatch is only registered when 'patchwork' is ATTACHED, but this package
#' only Imports it (namespace-loaded), so `wrap_plots()` is the attach-free path
#' to the same single-column, 4 : 1 stack.
#' @noRd
.km_compose <- function(curve, table) {
  patchwork::wrap_plots(curve, table, ncol = 1, heights = c(4, 1))
}

#' The km curve chrome: labels, ColorBrewer palette, minimal theme, legend.
#'
#' Parallels `.gg_chrome` but for the km axes (time on x, survival probability
#' on y) and always a colour scale. The x label comes from `options$x_label`
#' else the time role label; the y label from `options$y_label` else
#' "Survival probability".
#' @noRd
.gg_km_chrome <- function(object, roles, theme = list()) {
  list(
    ggplot2::scale_colour_brewer(palette = .fig_opt(object, "palette", theme)),
    ggplot2::labs(
      x = .axis_label(object, "x_label", roles$time_label),
      y = .axis_label(object, "y_label", "Survival probability"),
      colour = roles$group_label,
      title = if (nzchar(object@title)) object@title else NULL
    ),
    ggplot2::theme_minimal(base_size = 11),
    ggplot2::theme(
      legend.position = .fig_opt(object, "legend_position", theme),
      panel.grid.minor = ggplot2::element_blank()
    )
  )
}
