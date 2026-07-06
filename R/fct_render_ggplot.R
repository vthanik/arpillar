# The figure render leg of the seam -- the SCREEN and PAPER rasterizers.
#
# `build_ard()` / `render_display()` (the table leg) turn an object into a
# cards ARD then a wide RTF table. A FIGURE object skips the ARD leg entirely:
# it is roles-only (x / y / group), its plot data is pushed down into DuckDB,
# and the single ggplot it produces feeds BOTH rasterizers:
#   * `render_ggplot(con, object)` -- the SCREEN render: a bare ggplot object.
#     On screen this same object is wrapped by ggiraph for interactivity; the
#     vdiffr golden is its visual oracle.
#   * `render_figure_rtf(con, object, path)` -- the PAPER render: the SAME
#     ggplot, handed to `tabular::figure()` -> `emit()` as an embedded PNG in an
#     RTF file.
#
# The round-trip guarantee (hardening report section 6, delta 4): a figure has
# two rasterizers, and "screen == paper" holds ONLY if the identical ggplot
# object feeds both. So `render_figure_rtf` does NOT build its own plot -- it
# calls `render_ggplot` and pipes the result straight through figure -> emit.
# The figure golden is the vdiffr SVG (the visual oracle); the RTF path is
# guarded structurally (valid RTF + an embedded image marker), NOT by a
# byte-identical raster (a PNG raster is not reproducible across libpng /
# platform, so a byte-golden there would be a flake).
#
# Plot-data pushdown (column visibility, slice 1b). Both figure types pull only
# the x / y / group columns, scoped by `object@filters`:
#   * "line" pushes the AGGREGATION down -- SELECT x, group, AVG(y),
#     STDDEV_SAMP(y), COUNT(y) GROUP BY x, group -- and the mean +/- interval is
#     computed in R from mean / sd / n. Only the per-cell summary crosses into R.
#   * "box" needs the raw distribution, so it projects the three raw columns
#     (filtered) and lets ggplot compute the box statistics.
#   * "km" needs the raw event history, so it projects the three raw columns
#     (time / censor / group, filtered) and fits `survival::survfit()` in R; the
#     step curve, the censor marks, and the at-risk table are all derived from
#     the fit. The at-risk table is composed BELOW the curve with 'patchwork'
#     (heights 4 : 1). See `fct_render_km.R`.
#
# The x axis is ALWAYS discrete (a visit / category axis). Numeric visit codes
# would otherwise sort as a continuous scale; forcing a factor keeps the given
# (or `x_order`) order.

#' @importFrom rlang %||% .data
NULL

# ---- figure option defaults -----------------------------------------------
#
# Documented defaults for `object@options`. A figure option absent from the
# object falls back here. `error_type` / `ci_level` drive the interval math;
# the rest are chrome.
.FIG_DEFAULTS <- list(
  error_type = "ci", # "ci" | "se" | "sd"
  ci_level = 0.95, # confidence level for error_type = "ci"
  legend_position = "bottom",
  palette = "Set2", # a ColorBrewer qualitative palette name
  mean_diamond = FALSE, # box only: overlay a mean marker per box
  # km only:
  event_value = 0, # the censor-var value that denotes an EVENT (CDISC CNSR:
  # 1 = censored, 0 = event)
  ci = FALSE, # overlay a step CI band per stratum
  risk_table = TRUE, # compose an at-risk table below the curve
  censor_marks = TRUE # mark censoring times with a "+" glyph
)

# ---- render_ggplot --------------------------------------------------------

#' Render a figure object to a ggplot (the screen rasterizer)
#'
#' The figure leg of the render seam. Given a catalog and a roles-only figure
#' [object], push the plot data down into DuckDB and build a single ggplot,
#' dispatching on `object@type`. The returned object is the SCREEN render (on
#' screen it is wrapped by 'ggiraph' for interactivity) AND the exact object
#' [render_figure_rtf()] hands to 'tabular' for the paper render -- so screen and
#' paper never diverge.
#'
#' @details
#' **Roles.** A `"line"` / `"box"` figure reads three slots: `"x"` (the discrete
#' category / visit axis), `"y"` (the numeric measure), and `"group"` (or
#' `"treatment"`, the colour / grouping arm). A `"km"` figure reads `"time"`
#' (the time-to-event measure), `"censor"` (the censoring-status variable, e.g.
#' `CNSR`), and `"group"` (or `"treatment"` / `"strata"`, the arm). All three
#' slots are required; a missing one aborts with class `arpillar_error_input`.
#'
#' **Pushdown.** `type = "line"` pushes the aggregation down -- `AVG(y)`,
#' `STDDEV_SAMP(y)`, `COUNT(y)` grouped by x and group -- and computes the mean
#' +/- interval in R. `type = "box"` and `type = "km"` project their raw columns
#' (filtered): box lets ggplot compute the box statistics; km fits
#' `survival::survfit()` in R. Only the needed columns leave DuckDB, scoped by
#' `object@filters`.
#'
#' **Kaplan-Meier.** `type = "km"` builds `event = as.integer(censor ==
#' event_value)` (`options$event_value`, default `0` per CDISC `CNSR`), fits
#' `Surv(time, event) ~ group`, and draws a `geom_step` survival curve per arm.
#' `options$censor_marks` (default `TRUE`) marks censoring times; `options$ci`
#' (default `FALSE`) overlays the survfit CI band; `options$risk_table` (default
#' `TRUE`) composes an at-risk table below the curve with 'patchwork' (heights
#' 4 : 1), returning a `patchwork` object rather than a bare ggplot.
#'
#' **Interval.** For `type = "line"`, `options$error_type` selects the interval:
#' `"ci"` = mean +/- `qt(1 - (1 - ci_level) / 2, n - 1) * sd / sqrt(n)`, `"se"` =
#' mean +/- `sd / sqrt(n)`, `"sd"` = mean +/- `sd`. A group / visit cell with
#' `n < 2` (undefined sample sd) collapses the interval to the point.
#'
#' **Discrete x.** The x axis is always a factor. `options$x_order` (a character
#' vector of x levels) sets the axis order; absent, the levels fall in the
#' query's deterministic order (rows are sorted by x then group).
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param object *A configured figure output.* `<object>: required`. `type` is
#'   `"line"` (mean +/- CI), `"box"` (grouped box), or `"km"` (Kaplan-Meier).
#'   Binds a `dataset` and exposes `"x"` / `"y"` / `"group"` (line, box) or
#'   `"time"` / `"censor"` / `"group"` (km) roles.
#' @param theme *Study-level defaults.* `<list>: default `list()``. Consulted
#'   for `styling.palette` (ColorBrewer name) and `styling.ci_level` when the
#'   output does not carry its own.
#'
#' @return *`<ggplot>` or `<patchwork>`.* One plot object -- the screen render,
#'   and the same object [render_figure_rtf()] rasterizes to paper. A `"km"`
#'   figure with `risk_table = TRUE` returns a `patchwork` (curve over at-risk
#'   table); every other case returns a bare `ggplot`.
#'
#' @examples
#' # ---- Example 1: a mean +/- CI line over visits ----
#' #
#' # AVAL by AVISIT, two arms. The plot data is aggregated in DuckDB; the 95% CI
#' # is computed in R. The result is a bare ggplot -- print it to see the figure.
#' df <- data.frame(
#'   AVISIT = rep(c("Week 1", "Week 2"), each = 6),
#'   TRT01P = rep(c("A", "B"), 6),
#'   AVAL = c(10, 12, 11, 13, 9, 14, 15, 17, 16, 18, 14, 19),
#'   stringsAsFactors = FALSE
#' )
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADVS", pq)
#' obj <- object(
#'   id = "f1", type = "line", dataset = "ADVS",
#'   title = "Mean AVAL by Visit",
#'   roles = list(
#'     role(slot = "x", items = list(data_item(name = "AVISIT"))),
#'     role(slot = "y", items = list(
#'       data_item(name = "AVAL", label = "Value", role_type = "measure")
#'     )),
#'     role(slot = "group", items = list(data_item(name = "TRT01P")))
#'   )
#' )
#' p <- render_ggplot(con, obj)
#' class(p)
#'
#' # ---- Example 2: a grouped box with a mean diamond ----
#' #
#' # The same catalog and roles, `type = "box"`, pulling the raw rows so ggplot
#' # draws the distribution; `mean_diamond = TRUE` overlays a per-box mean marker.
#' obj_box <- object(
#'   id = "f2", type = "box", dataset = "ADVS",
#'   title = "AVAL Distribution by Visit",
#'   options = list(mean_diamond = TRUE),
#'   roles = list(
#'     role(slot = "x", items = list(data_item(name = "AVISIT"))),
#'     role(slot = "y", items = list(
#'       data_item(name = "AVAL", label = "Value", role_type = "measure")
#'     )),
#'     role(slot = "group", items = list(data_item(name = "TRT01P")))
#'   )
#' )
#' p_box <- render_ggplot(con, obj_box)
#' class(p_box)
#' engine_close(con)
#'
#' @seealso [render_figure_rtf()] for the paper render of the same ggplot;
#'   [build_ard()] for the table leg of the seam.
#' @export
render_ggplot <- function(con, object, theme = list()) {
  .check_catalog(con)
  .check_object(object)

  # KM reads time / censor / group roles (not x / y / group), so it extracts
  # its own roles inside `.gg_km`; line / box share the x / y / group triple.
  # The x / y / group roles are extracted EAGERLY here (not as a lazy switch
  # argument) so a missing role aborts before any leg -- forcing the promise
  # deeper (inside `.agg_mean`) would surface the abort through a DBI method's
  # argument evaluation and mask its class.
  if (object@type %in% c("line", "box")) {
    roles <- .figure_roles(object)
    return(switch(
      object@type,
      line = .gg_line(con, object, roles, theme),
      box = .gg_box(con, object, roles, theme)
    ))
  }
  if (identical(object@type, "km")) {
    return(.gg_km(con, object, theme))
  }
  cli::cli_abort(
    c(
      "Cannot render a figure for this output.",
      "x" = "Unsupported figure {.arg type} {.val {object@type}}.",
      "i" = "This leg handles {.val line}, {.val box}, and {.val km}."
    ),
    class = "arpillar_error_input",
    call = rlang::caller_env()
  )
}

# ---- line: mean +/- interval ----------------------------------------------

#' The mean +/- interval line plot: aggregate in DuckDB, interval in R.
#' @noRd
.gg_line <- function(con, object, roles, theme = list()) {
  agg <- .agg_mean(con, object, roles)
  agg$x <- .discrete_x(agg$x, object)
  agg <- .add_interval(
    agg,
    .fig_opt(object, "error_type", theme),
    .fig_opt(object, "ci_level", theme)
  )

  ggplot2::ggplot(
    agg,
    ggplot2::aes(
      x = .data$x,
      y = .data$mean,
      colour = .data$group,
      group = .data$group
    )
  ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data$lo, ymax = .data$hi),
      width = 0.15,
      na.rm = TRUE
    ) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::geom_point(size = 2, na.rm = TRUE) +
    .gg_chrome(object, roles, theme = theme)
}

#' The pushed-down per-cell aggregate: AVG / STDDEV_SAMP / COUNT by x, group.
#'
#' Returns a data frame with columns `x`, `group`, `mean`, `sd`, `n` -- one row
#' per (x level, group level). `STDDEV_SAMP` is `NA` for a single-observation
#' cell; the interval math folds that to a zero-width bar.
#' @noRd
.agg_mean <- function(con, object, roles) {
  entry <- .require_entry(con, object@dataset, "WORK")
  dbcon <- con@con
  qview <- DBI::dbQuoteIdentifier(dbcon, entry$view_name)
  qx <- DBI::dbQuoteIdentifier(dbcon, roles$x)
  qy <- DBI::dbQuoteIdentifier(dbcon, roles$y)
  qg <- DBI::dbQuoteIdentifier(dbcon, roles$group)

  known <- .describe_cols(dbcon, qview)
  .require_present(c(roles$x, roles$y, roles$group), known, object@dataset)
  where <- .filter_sql(object@filters %||% list(), known, dbcon)

  sql <- paste0(
    "SELECT ",
    qx,
    " AS x, ",
    qg,
    " AS \"group\", ",
    "AVG(",
    qy,
    ") AS mean, ",
    "STDDEV_SAMP(",
    qy,
    ") AS sd, ",
    "COUNT(",
    qy,
    ") AS n ",
    "FROM ",
    qview
  )
  if (nzchar(where)) {
    sql <- paste0(sql, " WHERE ", where)
  }
  # ORDER BY makes the row order (and thus the absent-x_order factor levels)
  # deterministic -- a bare hash-aggregate GROUP BY may permute rows run to run.
  sql <- paste0(sql, " GROUP BY x, \"group\" ORDER BY x, \"group\"")
  out <- DBI::dbGetQuery(dbcon, sql)
  out$x <- as.character(out$x)
  out$group <- as.character(out$group)
  out
}

#' Add `lo` / `hi` interval columns to the aggregate per `error_type`.
#'
#' ci = mean +/- qt(1 - (1 - ci_level) / 2, n - 1) * sd / sqrt(n);
#' se = mean +/- sd / sqrt(n); sd = mean +/- sd. A cell with n < 2 or a missing
#' sd has no defined spread -- its half-width is 0, so lo = hi = mean.
#' @noRd
.add_interval <- function(agg, error_type, ci_level) {
  n <- agg$n
  sd <- agg$sd
  se <- sd / sqrt(n)
  half <- switch(
    error_type,
    se = se,
    sd = sd,
    # default "ci"
    stats::qt(1 - (1 - ci_level) / 2, df = pmax(n - 1, 1)) * se
  )
  half[!is.finite(half) | n < 2L] <- 0
  agg$lo <- agg$mean - half
  agg$hi <- agg$mean + half
  agg
}

# ---- box: raw distribution ------------------------------------------------

#' The grouped box plot: raw (x, y, group) rows, ggplot computes the stats.
#' @noRd
.gg_box <- function(con, object, roles, theme = list()) {
  raw <- .project_raw(con, object, roles)
  raw$x <- .discrete_x(raw$x, object)
  raw$group <- as.character(raw$group)

  p <- ggplot2::ggplot(
    raw,
    ggplot2::aes(x = .data$x, y = .data$y, fill = .data$group)
  ) +
    ggplot2::geom_boxplot(
      position = ggplot2::position_dodge(width = 0.8),
      outlier.size = 0.8,
      na.rm = TRUE
    )
  if (isTRUE(.fig_opt(object, "mean_diamond", theme))) {
    p <- p +
      ggplot2::stat_summary(
        fun = mean,
        geom = "point",
        shape = 23,
        size = 2.2,
        colour = "black",
        ggplot2::aes(fill = .data$group),
        position = ggplot2::position_dodge(width = 0.8),
        na.rm = TRUE,
        show.legend = FALSE
      )
  }
  p + .gg_chrome(object, roles, fill = TRUE, theme = theme)
}

#' Project the three raw plot columns (filtered), renamed x / y / group.
#' @noRd
.project_raw <- function(con, object, roles) {
  entry <- .require_entry(con, object@dataset, "WORK")
  dbcon <- con@con
  qview <- DBI::dbQuoteIdentifier(dbcon, entry$view_name)
  qx <- DBI::dbQuoteIdentifier(dbcon, roles$x)
  qy <- DBI::dbQuoteIdentifier(dbcon, roles$y)
  qg <- DBI::dbQuoteIdentifier(dbcon, roles$group)

  known <- .describe_cols(dbcon, qview)
  .require_present(c(roles$x, roles$y, roles$group), known, object@dataset)
  where <- .filter_sql(object@filters %||% list(), known, dbcon)

  sql <- paste0(
    "SELECT ",
    qx,
    " AS x, ",
    qy,
    " AS y, ",
    qg,
    " AS \"group\" FROM ",
    qview
  )
  if (nzchar(where)) {
    sql <- paste0(sql, " WHERE ", where)
  }
  # Deterministic row order so the absent-x_order factor levels are stable
  # (an unordered view scan may permute rows run to run).
  sql <- paste0(sql, " ORDER BY x, \"group\"")
  out <- DBI::dbGetQuery(dbcon, sql)
  out$x <- as.character(out$x)
  out
}

# ---- shared chrome --------------------------------------------------------

#' The shared figure chrome: labels, ColorBrewer palette, minimal theme, legend.
#'
#' `fill = TRUE` colours a fill scale (box); the default colours a colour scale
#' (line). Only the grouping aesthetic actually mapped gets a legend label --
#' labelling the unused one draws an "Ignoring unknown labels" warning. Axis
#' labels come from `options$x_label` / `options$y_label`, else the x / y role
#' item labels, else the variable names.
#' @noRd
.gg_chrome <- function(object, roles, fill = FALSE, theme = list()) {
  scale <- if (fill) {
    ggplot2::scale_fill_brewer(palette = .fig_opt(object, "palette", theme))
  } else {
    ggplot2::scale_colour_brewer(palette = .fig_opt(object, "palette", theme))
  }
  group_lab <- if (fill) {
    list(fill = roles$group_label)
  } else {
    list(colour = roles$group_label)
  }
  labs <- c(
    list(
      x = .axis_label(object, "x_label", roles$x_label),
      y = .axis_label(object, "y_label", roles$y_label),
      title = if (nzchar(object@title)) object@title else NULL
    ),
    group_lab
  )
  list(
    scale,
    do.call(ggplot2::labs, labs),
    ggplot2::theme_minimal(base_size = 11),
    ggplot2::theme(
      legend.position = .fig_opt(object, "legend_position", theme),
      panel.grid.minor = ggplot2::element_blank()
    )
  )
}

#' An axis label: the option override, else the role item's label, else "".
#' @noRd
.axis_label <- function(object, opt, role_label) {
  ov <- object@options[[opt]]
  if (!is.null(ov) && length(ov) == 1L && nzchar(ov)) {
    return(as.character(ov))
  }
  role_label
}

# ---- render_figure_rtf ----------------------------------------------------

#' Render a figure to RTF through 'tabular' (the paper rasterizer)
#'
#' Rasterize a figure [object] to an RTF file. This is the PAPER leg: it calls
#' [render_ggplot()] for the plot and hands that EXACT ggplot to
#' `tabular::figure()` -> `emit()`, which embeds it as a PNG in the RTF. It never
#' builds its own plot, so the paper render and the screen render are guaranteed
#' identical (the round-trip: one ggplot, two rasterizers).
#'
#' @details
#' **Same object, two rasterizers.** `render_figure_rtf(con, obj, p)` is exactly
#' `render_ggplot(con, obj)` piped through `figure()` and `emit()`. There is no
#' second plot construction, so a figure can never drift between screen and
#' paper (hardening report section 6, delta 4).
#'
#' **No raster byte-golden.** A PNG raster is not reproducible across libpng /
#' platform, so the RTF is verified structurally (valid `{\rtf1` header, an
#' embedded image marker) -- never by a byte-identical image. The figure's visual
#' oracle is the vdiffr SVG golden of [render_ggplot()].
#'
#' @param con *The catalog.* `<catalog>: required`. From [engine_open()].
#' @param object *A configured figure output.* `<object>: required`. As for
#'   [render_ggplot()]; supplies the plot, the `title`, and any `footnotes`.
#' @param path *Destination RTF path.* `<character(1)>: required`. Must end in
#'   `.rtf`; the parent directory must exist.
#' @param theme *Study-level defaults.* `<list>: default `list()``. Passed
#'   to [render_ggplot()] for palette / ci_level, and threaded into the
#'   'tabular' preset so figures pick up Setup's page chrome.
#'
#' @return *`<character(1)>`.* The `path`, invisibly.
#'
#' @examples
#' # ---- Example 1: render a mean +/- CI line figure to RTF ----
#' #
#' # The paper leg: one ggplot from `render_ggplot()`, embedded as a PNG in an
#' # RTF. The screen render (Example above) and this paper render are the same
#' # plot object.
#' df <- data.frame(
#'   AVISIT = rep(c("Week 1", "Week 2"), each = 6),
#'   TRT01P = rep(c("A", "B"), 6),
#'   AVAL = c(10, 12, 11, 13, 9, 14, 15, 17, 16, 18, 14, 19),
#'   stringsAsFactors = FALSE
#' )
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADVS", pq)
#' obj <- object(
#'   id = "f1", type = "line", dataset = "ADVS",
#'   title = "Mean AVAL by Visit", footnotes = "Safety Population.",
#'   roles = list(
#'     role(slot = "x", items = list(data_item(name = "AVISIT"))),
#'     role(slot = "y", items = list(
#'       data_item(name = "AVAL", label = "Value", role_type = "measure")
#'     )),
#'     role(slot = "group", items = list(data_item(name = "TRT01P")))
#'   )
#' )
#' out <- tempfile(fileext = ".rtf")
#' render_figure_rtf(con, obj, out)
#' file.exists(out)
#' engine_close(con)
#'
#' @seealso [render_ggplot()] for the screen render this reuses; [render_rtf()]
#'   for the table leg.
#' @export
render_figure_rtf <- function(con, object, path, theme = list()) {
  .check_catalog(con)
  .check_object(object)
  .check_rtf_path(path)

  # The round-trip: build the plot ONCE, then pipe it to paper. No second plot.
  plot <- render_ggplot(con, object, theme)
  fig <- tabular::figure(
    plot,
    titles = .rtf_titles(object, placeholder = NULL),
    footnotes = .fig_footnotes(object)
  )
  # Study-inherited page chrome (orientation, margins, running header/footer)
  # applies to figures too. `.apply_preset()` returns the spec unchanged when
  # theme + options carry no knobs -- byte-safe for the existing figure-rtf
  # tests (which set no chrome).
  fig <- .apply_preset(fig, object, theme)
  tabular::emit(fig, path, format = "rtf")
  invisible(path)
}

#' Footnote lines for a figure -- the object's footnotes plus the verbatim
#' `options$source` line when present -- or NULL when there is neither (the
#' figure leg keeps its no-footer default; only tables force one for the
#' byte-determinism contract).
#' @noRd
.fig_footnotes <- function(object) {
  fns <- object@footnotes
  out <- c(as.character(fns), .rtf_source(object))
  if (length(out) == 0L) {
    return(NULL)
  }
  out
}

# ---- role extraction ------------------------------------------------------

#' The x / y / group figure roles plus their labels, or abort.
#'
#' Returns a list with `x`, `y`, `group` (variable names) and `x_label`,
#' `y_label`, `group_label` (display labels, falling back to the name). Each of
#' the three slots must hold exactly one item.
#' @noRd
.figure_roles <- function(object) {
  x <- .one_role_item(object, "x")
  y <- .one_role_item(object, "y")
  g <- .one_role_item(object, c("group", "treatment"))
  list(
    x = x@name,
    y = y@name,
    group = g@name,
    x_label = .item_label(x),
    y_label = .item_label(y),
    group_label = .item_label(g)
  )
}

#' The single data_item filling one of `slots`, or abort with a figure message.
#' @noRd
.one_role_item <- function(object, slots) {
  r <- .find_role(object, slots)
  if (is.null(r) || length(r@items) == 0L) {
    cli::cli_abort(
      c(
        "Cannot render a figure.",
        "x" = "The figure has no {.val {slots[[1L]]}} role with a variable.",
        "i" = "A figure needs an {.val x}, a {.val y}, and a {.val group} role."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  if (length(r@items) != 1L) {
    cli::cli_abort(
      c(
        "Cannot render a figure.",
        "x" = "The {.val {slots[[1L]]}} role must hold exactly one variable.",
        "i" = "It currently holds {length(r@items)}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env(2L)
    )
  }
  r@items[[1L]]
}

# ---- small helpers --------------------------------------------------------

#' A figure option: object override wins; else theme `styling.<key>` for
#' the study-inherited keys (`palette`, `ci_level`); else the documented
#' `.FIG_DEFAULTS[[key]]`.
#' @noRd
.fig_opt <- function(object, key, theme = list()) {
  theme_path <- switch(
    key,
    palette  = "styling.palette",
    ci_level = "styling.ci_level",
    ""
  )
  v <- resolve_option(object, theme, key, theme_path, .FIG_DEFAULTS[[key]])
  v
}

#' Coerce the x column to a factor, honouring `options$x_order` when present.
#'
#' `x_order` is a character vector of x levels giving the axis order; any level
#' present in the data but absent from `x_order` is appended (in the query's
#' order) so the plot never silently drops a visit. Absent, the query's
#' deterministic (sorted x-then-group) order wins.
#' @noRd
.discrete_x <- function(x, object) {
  x <- as.character(x)
  ord <- object@options$x_order
  if (is.null(ord) || length(ord) == 0L) {
    return(factor(x, levels = unique(x)))
  }
  ord <- as.character(ord)
  levels <- c(ord, setdiff(unique(x), ord))
  factor(x, levels = levels)
}

#' The column names of a view (from DESCRIBE), for role / filter validation.
#' @noRd
.describe_cols <- function(dbcon, qview) {
  DBI::dbGetQuery(
    dbcon,
    paste0("DESCRIBE SELECT * FROM ", qview)
  )$column_name
}
