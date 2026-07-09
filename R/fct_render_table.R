# Stage 2 of the two-stage render seam: the DISPLAY stage.
#
# `build_ard()` (fct_render_ard.R) produced a long 'cards' ARD -- one row per
# variable x arm x statistic. This stage turns that ARD into a WIDE display
# `data.frame` (treatment arms become columns, each variable's statistics become
# rows) and then renders that frame to RTF through 'tabular'.
#
# The two functions split on purity:
#   * `render_display(ard, object)` -- PURE arpillar, NO 'tabular'. A pure
#     function of (ard, object@options): given the same ARD and the same display
#     options it returns the same wide frame. This is the cacheable display
#     stage -- a decimals-only edit re-runs THIS, never the DuckDB collect +
#     ARD build. Unit-testable with no 'tabular' and no DuckDB.
#   * `render_rtf(ard, object, path)` -- feeds that frame through 'tabular'
#     (`cols()`/`col_spec()`/`headers()`/`tabular()` -> `emit()`) to a byte-
#     deterministic RTF file. This crosses the GOLDEN GATE.
#
# Display-frame column contract (pinned here; downstream shapers key on these
# literal names -- hardening report section 5, line 120):
#   * "group"      -- the variable's group label ("Age", "Sex, n (%)", ...).
#                     Repeated on every row of the same block. Rendered as
#                     the tabular::col_spec(usage = "group",
#                     group_display = "header_row") header row above each
#                     block, so backends get real group semantics (auto
#                     indent + auto blank-line between groups) instead of
#                     hardcoded padding + spacer rows.
#   * "stat_label" -- the visible stub column: the leaf label
#                     ("n", "Mean (SD)", "F", "WHITE", ...). No leading
#                     spaces; tabular indents leaves via group_display.
#   * one column per treatment arm, named by the arm LEVEL literal ("A", "B",
#     ...) in the arms' ARD appearance order.
# Row contract (order preserved from the summarize role):
#   * a measure contributes its statistic rows ("Mean (SD)", "Median",
#     "Min, Max"), each with group = item label ("Age"). Tabular renders
#     "Age" as the group header row above them.
#   * a category contributes one row per level in the level's ARD appearance
#     order ("F", "M"), each with group = "<item label>, n (%)".
#   * an occurrence PT row carries its enclosing SOC as `group`; a flat
#     (PT-only) occurrence uses the item label as the single group.
#
# There is NO Total column at this stage. Total is a later concern (summary
# relabels cards' pooled arm, crosstab synthesizes it -- hardening report
# constraint 8); Stage 1d is arms-only demographics.
#
# Determinism (the golden-gate prerequisite). 'tabular's footnoted RTF backend
# embeds NO date/time -- probed byte-identical across two separate R sessions
# with no timestamp control word (`\yr`/`\creatim`/...) or literal year in the
# output. So NO timestamp freezing is required; the golden test still guards it
# with a double-render `expect_identical`.

# ---- display options ------------------------------------------------------

# Default decimal places for a measure's raw value. Per-stat rules derive from
# it: mean at `d`, sd at `d + 1`, min/max/median/q1/q3 at `d`; a percentage is
# always 1 dp. Overridable via `object@options$decimals` (a single integer).
.DECIMALS_DEFAULT <- 1L

# The measure statistics shown, in display order, with their row labels. Mean
# and SD collapse into one "Mean (SD)" row; Q1/Q3 and Min/Max pair up too. This
# is the demographics-canonical continuous block.
.MEASURE_ROWS <- list(
  list(label = "n", parts = "N"),
  list(label = "Mean (SD)", parts = c("mean", "sd")),
  list(label = "Median", parts = "median"),
  list(label = "Q1, Q3", parts = c("p25", "p75")),
  list(label = "Min, Max", parts = c("min", "max"))
)

# ---- render_display -------------------------------------------------------

#' Pivot an ARD into a wide display frame (the display stage)
#'
#' The second stage of the render seam: turn the long 'cards' ARD from
#' [build_ard()] into a WIDE display `data.frame` -- treatment arms as columns,
#' each variable's statistics as rows -- with every cell formatted to its
#' display precision. This is a pure function of the ARD and the object's
#' display `options`; it touches no database and does not depend on 'tabular',
#' so a display-only edit (decimals, which stats) re-runs only this stage.
#'
#' @details
#' **Column contract.** The first column is `label` (the stub: row labels with
#' leading spaces marking indent). Each remaining column is one treatment arm,
#' named by the arm level literal (`"A"`, `"B"`, ...) in the order the arms
#' appear in the ARD.
#'
#' **Row contract.** Rows follow the summarize-role order. A measure emits a
#' variable-name header row followed by `Mean (SD)`, `Median`, `Q1, Q3`,
#' `Min, Max`. A category emits a variable-name header row followed by one row
#' per level (in the level's ARD appearance order), each cell `"n (pct)"`.
#' `options$stats` (a character vector of measure row labels, e.g.
#' `c("n", "Median")`) selects and ORDERS the measure statistic rows; unset
#' or unrecognized means the full default block -- a display option never
#' aborts a render.
#'
#' **Precision.** `options$decimals` (a single integer, default 1) sets the base
#' precision `d`: mean at `d`, sd at `d + 1`, median / quartiles / min / max at
#' `d`; a percentage is always 1 dp; a count is an integer. These are the
#' documented demographics defaults; a later slice adds per-stat overrides.
#'
#' @param ard *The Analysis Results Data.* `<card>: required`. The long ARD from
#'   [build_ard()] for a `type = "summary"` object.
#' @param object *The configured output.* `<object>: required`. Read for its
#'   `roles` (variable labels, summarize order) and `options` (precision). Must
#'   be the same object [build_ard()] consumed.
#' @param theme *Study-level defaults.* `<list>: default `list()``. Setup's
#'   theme block; consulted by [resolve_option()] when the output does not
#'   set a display option locally. An empty theme falls through to engine
#'   defaults, byte-identical to the pre-theme render leg.
#'
#' @return *`<data.frame>`.* A wide display frame: a `label` stub column plus one
#'   column per arm. Feed it to [render_rtf()] (via 'tabular') or inspect it
#'   directly.
#'
#' @examples
#' # ---- Example 1: a demographics summary display frame ----
#' #
#' # AGE (a measure) and SEX (a category), split by two arms. The pure display
#' # stage needs only the ARD and the object -- no database, no 'tabular'.
#' df <- data.frame(
#'   USUBJID = sprintf("S%02d", 1:6),
#'   TRT01P = c("A", "B", "A", "B", "A", "B"),
#'   AGE = c(30, 40, 50, 60, 55, 33),
#'   SEX = c("M", "F", "M", "F", "F", "M"),
#'   stringsAsFactors = FALSE
#' )
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' obj <- object(
#'   id = "t1", type = "summary", dataset = "ADSL",
#'   title = "Demographics",
#'   roles = list(
#'     role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
#'     role(slot = "summarize", items = list(
#'       data_item(name = "AGE", label = "Age (years)", role_type = "measure"),
#'       data_item(name = "SEX", label = "Sex", role_type = "category")
#'     ))
#'   )
#' )
#' disp <- render_display(build_ard(con, obj), obj)
#' disp
#' engine_close(con)
#'
#' @seealso [build_ard()] for the ARD stage that feeds this; [render_rtf()] for
#'   the 'tabular' render of the frame this returns.
#' @export
render_display <- function(ard, object, theme = list()) {
  .check_object(object)
  d <- as.data.frame(ard)
  # `as.data.frame` drops the stamped `arm_var` attr; carry it forward so
  # downstream helpers see it.
  attr(d, "arm_var") <- attr(ard, "arm_var")

  if (object@type == "occurrence") {
    return(.occurrence_display(d, object, theme))
  }

  # build_ard stamps the resolved arm var on the ARD -- read it so
  # render_display sees the same column name build_ard grouped by.
  arm_var <- attr(d, "arm_var") %||% .arm_var(object)
  arms <- .apply_arm_levels(.arm_levels(d, arm_var), .arm_item_levels(object))
  pb <- .page_by_opt(object)
  # Mirror build_ard(): the page-by / by variables have no row block of their
  # own (they are `.by` splits, not summarized columns).
  items <- .drop_page_by_item(.summarize_items(object), pb)
  by_items <- .by_items(object)
  by_vars <- vapply(by_items, function(it) it@name, character(1))
  items <- .drop_by_items(items, by_vars)
  decimals <- .decimals_opt(object, theme)
  # The per-variable observed precision (build_ard's stamp) is the T-103 base
  # when no explicit study/output/variable dp override is set.
  decimals$observed <- attr(ard, "obs_precision") %||% list()
  stats <- .stats_opt(object, theme)
  cat_rules <- .cat_rules_opt(theme)

  # Build the row blocks in summarize order, then rbind into one frame.
  # Each block emits (group, stat_label, <arm cells>) rows; tabular's
  # col_spec(usage = "group", group_display = "header_row", group_skip =)
  # on the `group` column at `.apply_cols()` time handles the group
  # header rows AND the blank spacer between blocks -- so we neither
  # emit a synthetic header row nor interleave blanks here.
  build_wide <- function(dd) {
    blocks <- lapply(items, function(it) {
      .display_block(dd, it, arms, decimals, stats, cat_rules)
    })
    out <- do.call(rbind, c(blocks, list(stringsAsFactors = FALSE)))
    rownames(out) <- NULL
    out
  }

  # Statistics-as-columns (Capability 2): each measure becomes a spanned column
  # GROUP (Value | Percent Change ...) with stats as columns and arms as the
  # outer spanner tier; rows are the by-level combinations (or a single row when
  # no `by`). A DISPLAY pivot only -- same ARD. Falls through to the rows path
  # when no measure is present. Default "rows" -> this branch is skipped ->
  # byte-identical.
  if (identical(.chr1_opt(object, "stat_layout"), "columns")) {
    scf <- .stat_columns_frame(
      d,
      object,
      items,
      arms,
      decimals,
      stats,
      by_items
    )
    if (!is.null(scf)) {
      return(scf)
    }
  }

  # Nested `by` (Capability 1): one wide block per by-level combination, each
  # tagged with its `.by1..byN` group columns -- tabular renders them as nested
  # header-row bands (Parameter > Visit > ...). Mutually exclusive with page_by
  # (build_ard guards), so group positions are clean. Empty `by` skips this.
  if (length(by_vars) > 0L) {
    return(.by_nested_frame(d, by_items, items, build_wide))
  }

  # page_by (HEAVY): one wide block per page level, stacked with a
  # trailing `.page` column -- render_spec()'s subgroup application
  # partitions on it (tabular auto-hides it). Arm columns are computed on
  # the FULL ARD so every page carries the same column set.
  pages <- if (is.null(pb)) character(0) else .page_values(d)
  if (length(pages) == 0L) {
    return(build_wide(d))
  }
  out <- do.call(
    rbind,
    c(
      lapply(pages, function(p) {
        w <- build_wide(.page_slice(d, p))
        w$.page <- p
        w
      }),
      list(stringsAsFactors = FALSE)
    )
  )
  rownames(out) <- NULL
  out
}

# ---- page-by helpers -------------------------------------------------------

#' The second grouping level (`group2_level`, the page-by variable) as a
#' plain character vector, NA where absent.
#' @noRd
.g2_chr <- function(d) {
  if (!"group2_level" %in% names(d)) {
    return(rep(NA_character_, nrow(d)))
  }
  vapply(
    d$group2_level,
    function(x) if (length(x)) as.character(x[[1L]]) else NA_character_,
    character(1)
  )
}

#' The page-by level values in ARD appearance order.
#' @noRd
.page_values <- function(d) {
  g <- .g2_chr(d)
  unique(g[!is.na(g)])
}

#' The ARD rows belonging to one page-by level.
#' @noRd
.page_slice <- function(d, p) {
  g <- .g2_chr(d)
  d[!is.na(g) & g == p, , drop = FALSE]
}

# ---- nested `by` helpers ---------------------------------------------------

#' Unwrap any cards group column (`group2`, `group3_level`, ...) -- a list
#' column of length-1 vectors -- to a plain character vector, NA where absent.
#' @noRd
.grp_lvl_chr <- function(d, col) {
  if (!col %in% names(d)) {
    return(rep(NA_character_, nrow(d)))
  }
  vapply(
    d[[col]],
    function(x) if (length(x)) as.character(x[[1L]]) else NA_character_,
    character(1)
  )
}

#' Which `groupK_level` column carries the `by` variable `bv`? cards numbers
#' `.by` grouping positionally (arm = group1, then page_by, then each `by`
#' var), so a page_by shifts the `by` vars' positions -- resolve by the group
#' NAME column instead. `NA` when the var is not a grouping column.
#' @noRd
.by_level_col <- function(d, bv) {
  k <- 2L
  repeat {
    name_col <- paste0("group", k)
    if (!name_col %in% names(d)) {
      return(NA_character_)
    }
    nm <- .grp_lvl_chr(d, name_col)
    if (any(!is.na(nm) & nm == bv)) {
      return(paste0("group", k, "_level"))
    }
    k <- k + 1L
  }
}

#' The ordered, nested list of `by`-level combinations present in the ARD, one
#' character vector per combination (length = number of `by` vars). Order is
#' NESTED APPEARANCE: outer var's first-seen order, inner var's first-seen order
#' within each outer level -- so each combination's rows form a contiguous run
#' (tabular's group engine detects run-length transitions; it does not sort).
#' @noRd
.by_combos <- function(d, by_cols) {
  cols <- lapply(by_cols, function(c) .grp_lvl_chr(d, c))
  keep <- Reduce(`&`, lapply(cols, function(v) !is.na(v)))
  cols <- lapply(cols, function(v) v[keep])
  if (length(cols[[1L]]) == 0L) {
    return(list())
  }
  key <- do.call(paste, c(cols, list(sep = "\r")))
  first <- !duplicated(key)
  uniq <- lapply(cols, function(v) v[first])
  # Rank each level by first appearance within its column, then order the
  # unique combinations lexicographically by those ranks (outer var dominant).
  ranks <- lapply(cols, function(v) match(v[first], unique(v)))
  ord <- do.call(order, ranks)
  lapply(ord, function(i) vapply(uniq, function(cc) cc[[i]], character(1)))
}

#' The ARD rows matching one `by`-level combination (all `by_cols` equal).
#' @noRd
.by_slice <- function(d, by_cols, combo) {
  sel <- rep(TRUE, nrow(d))
  for (k in seq_along(by_cols)) {
    v <- .grp_lvl_chr(d, by_cols[[k]])
    sel <- sel & !is.na(v) & v == combo[[k]]
  }
  d[sel, , drop = FALSE]
}

#' Build the nested-`by` wide frame: `build_wide()` (the summarize-item block
#' builder) run once per by-level combination, each slice tagged with reserved
#' `.by1..byN` group columns moved to the front (outer = leftmost). Carries an
#' `attr(., "by_cols")` map (frame column -> by-var label) that `render_spec()`
#' reads to configure the group columns and exclude them from the arm set.
#' @noRd
.by_nested_frame <- function(d, by_items, items, build_wide) {
  by_vars <- vapply(by_items, function(it) it@name, character(1))
  by_labels <- vapply(by_items, function(it) .item_label(it), character(1))
  by_cols <- vapply(by_vars, function(v) .by_level_col(d, v), character(1))
  combos <- .by_combos(d, by_cols)
  if (length(combos) == 0L) {
    return(build_wide(d))
  }
  frames <- lapply(combos, function(combo) {
    w <- build_wide(.by_slice(d, by_cols, combo))
    for (k in seq_along(by_vars)) {
      w[[paste0(".by", k)]] <- combo[[k]]
    }
    w
  })
  out <- do.call(rbind, c(frames, list(stringsAsFactors = FALSE)))
  # O1: a lone measure's variable label is redundant with the title under an
  # active `by` -- drop the `group` header so the stat_label leaf sits directly
  # under the by-nesting. Keep it for categories or >=2 items (the variable
  # then becomes an inner nesting level below the by vars).
  if (length(items) == 1L && items[[1L]]@role_type == "measure") {
    out$group <- NULL
  }
  by_frame_cols <- paste0(".by", seq_along(by_vars))
  out <- out[,
    c(by_frame_cols, setdiff(names(out), by_frame_cols)),
    drop = FALSE
  ]
  rownames(out) <- NULL
  attr(out, "by_cols") <- stats::setNames(by_labels, by_frame_cols)
  out
}

# ---- statistics-as-columns (Capability 2) ---------------------------------

#' Build the stats-as-columns wide frame: rows are the by-level combinations
#' (or a single row without `by`); columns are one per (arm, measure, stat),
#' ordered arm-outer so each (arm, measure) group is contiguous. Reserved names
#' `.sc_<arm>_<measure>_<stat>`. Carries `attr(., "stat_cols")` -- the nested
#' arm -> measure -> columns spanner plan + per-column stat labels -- and
#' `attr(., "by_cols")` for the row stub. Returns NULL when no measure is
#' present (caller falls back to the rows layout). Category items are ignored:
#' the column layout is a measure (Value / Change) shape.
#' @noRd
.stat_columns_frame <- function(
  d,
  object,
  items,
  arms,
  decimals,
  stats,
  by_items
) {
  measures <- Filter(function(it) it@role_type == "measure", items)
  if (length(measures) == 0L) {
    return(NULL)
  }
  by_vars <- vapply(by_items, function(it) it@name, character(1))
  by_cols <- if (length(by_vars)) {
    vapply(by_vars, function(v) .by_level_col(d, v), character(1))
  } else {
    character(0)
  }
  combos <- if (length(by_vars)) .by_combos(d, by_cols) else list(character(0))
  if (length(combos) == 0L) {
    combos <- list(character(0))
  }

  # Column plan: arm (outer) -> measure (spanner) -> stat (leaf column).
  cn <- function(ai, mi, si) sprintf(".sc_%d_%d_%d", ai, mi, si)
  col_names <- character(0)
  col_labels <- character(0)
  spanner <- list()
  for (ai in seq_along(arms)) {
    m_groups <- list()
    for (mi in seq_along(measures)) {
      m_cols <- vapply(
        seq_along(stats),
        function(si) cn(ai, mi, si),
        character(1)
      )
      col_names <- c(col_names, m_cols)
      col_labels <- c(
        col_labels,
        vapply(stats, function(s) s$label, character(1))
      )
      m_groups[[.item_label(measures[[mi]])]] <- m_cols
    }
    spanner[[arms[[ai]]]] <- m_groups
  }

  # One row per by-combination: fill every (arm, measure, stat) cell.
  rows <- lapply(combos, function(combo) {
    dc <- if (length(by_cols)) .by_slice(d, by_cols, combo) else d
    cells <- stats::setNames(
      as.list(rep(NA_character_, length(col_names))),
      col_names
    )
    for (ai in seq_along(arms)) {
      for (mi in seq_along(measures)) {
        it <- measures[[mi]]
        vd <- dc[dc$variable == it@name, ]
        for (si in seq_along(stats)) {
          cells[[cn(ai, mi, si)]] <- .fmt_measure_cell(
            vd,
            arms[[ai]],
            stats[[si]]$parts,
            decimals,
            it@name
          )
        }
      }
    }
    r <- as.data.frame(cells, stringsAsFactors = FALSE, check.names = FALSE)
    for (k in seq_along(by_vars)) {
      r[[paste0(".by", k)]] <- combo[[k]]
    }
    r
  })
  out <- do.call(rbind, c(rows, list(stringsAsFactors = FALSE)))
  by_frame_cols <- if (length(by_vars)) {
    paste0(".by", seq_along(by_vars))
  } else {
    character(0)
  }
  out <- out[, c(by_frame_cols, col_names), drop = FALSE]
  rownames(out) <- NULL
  if (length(by_vars)) {
    attr(out, "by_cols") <- stats::setNames(
      vapply(by_items, function(it) .item_label(it), character(1)),
      by_frame_cols
    )
  }
  attr(out, "stat_cols") <- list(
    spanner = spanner,
    col_labels = stats::setNames(col_labels, col_names)
  )
  out
}

# ---- per-item display blocks ----------------------------------------------

#' One item's rows: a header row plus its statistic / level rows.
#' @noRd
.display_block <- function(
  d,
  it,
  arms,
  decimals,
  stats = .MEASURE_ROWS,
  cat_rules = NULL
) {
  if (it@role_type == "measure") {
    return(.measure_block(d, it, arms, decimals, stats))
  }
  .category_block(d, it, arms, decimals, cat_rules)
}

#' A measure block: `options$stats`-selected statistic rows (default
#' Mean (SD) / Median / Q1,Q3 / Min,Max), each tagged with the item's
#' label as `group` so tabular emits "Age" as the group-header row and
#' indents the stat leaves under it.
#' @noRd
.measure_block <- function(d, it, arms, decimals, stats = .MEASURE_ROWS) {
  vd <- d[d$variable == it@name, ]
  group_lab <- .item_label(it)
  rows <- lapply(stats, function(spec) {
    cells <- vapply(
      arms,
      function(a) {
        .fmt_measure_cell(vd, a, spec$parts, decimals, it@name)
      },
      character(1)
    )
    .row(group_lab, spec$label, cells, arms)
  })
  do.call(rbind, c(rows, list(stringsAsFactors = FALSE)))
}

#' A length-1 non-empty character `x`, else `default`. Guards a theme-carried
#' enum from NULL / NA / "" before it reaches a `switch()`.
#' @noRd
.chr_or <- function(x, default) {
  if (is.null(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    default
  } else {
    as.character(x)
  }
}

#' The resolved categorical display rules (Setup > Summaries > Categorical):
#' `header_stat` ("n" non-missing / "total_n" incl. missing / "none"),
#' `level_format` ("n" / "pct" / "n_pct"), `show_missing` ("auto" -- a Missing
#' row only when a variable has missing / "always" / "never"), and
#' `missing_label`. Engine defaults: no header row, "n (%)" levels, and
#' `show_missing = "never"` -- the Missing row is opt-in (Setup > Summaries,
#' or per output), NOT shown by default even when a variable has missing
#' values. `header_stat = "none"` and `level_format = "n_pct"` complete the
#' baseline block.
#' @noRd
.cat_rules_opt <- function(theme = list()) {
  cr <- .theme_at(theme, "summaries.categorical")
  if (!is.list(cr)) {
    cr <- list()
  }
  list(
    header_stat = .chr_or(cr$header_stat, "none"),
    level_format = .chr_or(cr$level_format, "n_pct"),
    show_missing = .chr_or(cr$show_missing, "never"),
    missing_label = .chr_or(cr$missing_label, "Missing")
  )
}

#' Per-arm non-missing count (sum of level `n`) and denominator `N` (the
#' population base, constant across levels) for one categorical variable.
#' @noRd
.cat_arm_counts <- function(vd, arm, levels) {
  ns <- vapply(
    levels,
    function(l) {
      v <- .stat_value_level(vd, arm, l, "n")
      if (is.na(v)) 0 else v
    },
    numeric(1)
  )
  total <- NA_real_
  for (l in levels) {
    v <- .stat_value_level(vd, arm, l, "N")
    if (!is.na(v)) {
      total <- v
      break
    }
  }
  list(nonmiss = sum(ns), total = total)
}

#' The optional header count row: non-missing `n` (`header_stat = "n"`) or the
#' denominator `N` (`"total_n"`) per arm. NULL for `"none"`.
#' @noRd
.cat_header_row <- function(vd, arms, levels, group_lab, header_stat) {
  if (!header_stat %in% c("n", "total_n")) {
    return(NULL)
  }
  cells <- vapply(
    arms,
    function(a) {
      cc <- .cat_arm_counts(vd, a, levels)
      val <- if (identical(header_stat, "total_n")) cc$total else cc$nonmiss
      if (is.na(val)) "0" else .num_precision(val, 0L)
    },
    character(1)
  )
  .row(group_lab, "n", cells, arms)
}

#' The optional Missing row: `N - sum(level n)` per arm, formatted per
#' `level_format`. NULL for `"never"`, or for `"auto"` when no arm has missing.
#' @noRd
.cat_missing_row <- function(
  vd,
  arms,
  levels,
  group_lab,
  pct_dp,
  fmt,
  show_missing,
  missing_label
) {
  if (identical(show_missing, "never")) {
    return(NULL)
  }
  counts <- lapply(arms, function(a) .cat_arm_counts(vd, a, levels))
  miss <- vapply(
    counts,
    function(cc) {
      if (is.na(cc$total)) NA_real_ else cc$total - cc$nonmiss
    },
    numeric(1)
  )
  if (identical(show_missing, "auto") && !any(!is.na(miss) & miss > 0)) {
    return(NULL)
  }
  cells <- vapply(
    seq_along(arms),
    function(i) {
      cc <- counts[[i]]
      m <- if (is.na(cc$total)) 0 else cc$total - cc$nonmiss
      p <- if (is.na(cc$total) || cc$total == 0) 0 else m / cc$total * 100
      n_txt <- .num_precision(m, 0L)
      p_txt <- .num_precision(p, pct_dp)
      switch(fmt, n = n_txt, pct = p_txt, paste0(n_txt, " (", p_txt, ")"))
    },
    character(1)
  )
  .row(group_lab, missing_label, cells, arms)
}

#' The reserved sentinel `value` marking the synthetic "Missing" level in a
#' `data_item@levels` list. It is NOT a data level -- it is a per-variable
#' override of the study `show_missing` rule, edited in the Roles LEVELS pane
#' (arframe) as one more level with an include checkbox. Kept in sync with
#' arframe's `.MISSING_LEVEL_VALUE`.
#' @noRd
.MISSING_LEVEL_VALUE <- "__ARF_MISSING__"

#' Per-variable Missing override read from a `data_item@levels` list. Returns
#' `TRUE` (force the Missing row ON, regardless of the study rule), `FALSE`
#' (force it OFF), or `NA` (no synthetic entry -- fall through to the study
#' `show_missing` rule). `include = TRUE`/absent -> on; `include = FALSE` -> off.
#' @noRd
.item_missing_override <- function(meta) {
  for (m in meta) {
    if (identical(as.character(m$value), .MISSING_LEVEL_VALUE)) {
      return(!isFALSE(m$include))
    }
  }
  NA
}

#' A category block: an optional header count row, one row per level formatted
#' per `level_format`, and an optional Missing row -- all tagged with
#' "<item label><suffix>" as `group` so tabular emits that as the group header
#' and indents the leaves. Shaped by the item's `@levels` metadata (order /
#' include / display-as / expected zero rows); with no metadata this is the
#' historic ARD appearance order. `cat_rules` (Setup > Summaries > Categorical)
#' drives the header row, level format, and Missing row; an absent rule set
#' reproduces the historic "n (%)" block.
#' @noRd
.category_block <- function(d, it, arms, decimals = NULL, cat_rules = NULL) {
  vd <- d[d$variable == it@name, ]
  levels <- .level_order(vd)
  lv <- .resolve_levels(levels, it@levels)
  fmt <- .chr_or(cat_rules$level_format, "n_pct")
  suffix <- switch(fmt, n = ", n", pct = ", %", ", n (%)")
  group_lab <- paste0(.item_label(it), suffix)
  # Percentage dp: theme$decimals$pct (Setup > Decimals), else 1 dp.
  pct_dp <- suppressWarnings(as.integer(decimals$per$pct))
  if (length(pct_dp) != 1L || is.na(pct_dp)) {
    pct_dp <- 1L
  }
  head_row <- .cat_header_row(
    vd,
    arms,
    levels,
    group_lab,
    .chr_or(cat_rules$header_stat, "none")
  )
  rows <- lapply(seq_along(lv$values), function(j) {
    cells <- vapply(
      arms,
      function(a) .fmt_count_cell(vd, a, lv$values[[j]], pct_dp, fmt),
      character(1)
    )
    .row(group_lab, lv$display[[j]], cells, arms)
  })
  # Per-variable Missing override (a synthetic LEVELS entry) wins over the study
  # rule; absent -> the study `show_missing` (Setup > Summaries).
  override <- .item_missing_override(it@levels)
  show_missing <- if (!is.na(override)) {
    if (override) "always" else "never"
  } else {
    .chr_or(cat_rules$show_missing, "never")
  }
  miss_row <- .cat_missing_row(
    vd,
    arms,
    levels,
    group_lab,
    pct_dp,
    fmt,
    show_missing,
    .chr_or(cat_rules$missing_label, "Missing")
  )
  blocks <- Filter(Negate(is.null), c(list(head_row), rows, list(miss_row)))
  do.call(rbind, c(blocks, list(stringsAsFactors = FALSE)))
}

#' Apply `data_item@levels` metadata to the observed level set: the
#' declared entries lead in metadata order (dropping `include = FALSE`
#' ones, and keeping an unobserved entry only when `expected = TRUE` -- it
#' renders as a zero row); observed-but-undeclared levels follow in their
#' ARD appearance order. Returns parallel `values` (the data literals the
#' cell lookup keys on) and `display` (the paper labels, `display` recode
#' or the literal).
#' @noRd
.resolve_levels <- function(observed, meta) {
  # The synthetic Missing sentinel is a show_missing override, never a data
  # level -- strip it before resolving the observed level set.
  meta <- Filter(
    function(m) !identical(as.character(m$value), .MISSING_LEVEL_VALUE),
    meta
  )
  if (length(meta) == 0L) {
    return(list(values = observed, display = observed))
  }
  vals <- vapply(meta, function(m) as.character(m$value), character(1))
  keep <- !vapply(meta, function(m) isFALSE(m$include), logical(1))
  expected <- vapply(meta, function(m) isTRUE(m$expected), logical(1))
  declared <- vals[keep & (vals %in% observed | expected)]
  extra <- setdiff(observed, vals)
  values <- c(declared, extra)
  display <- vapply(
    values,
    function(v) {
      i <- match(v, vals)
      if (!is.na(i)) {
        dsp <- meta[[i]]$display
        if (!is.null(dsp) && length(dsp) == 1L && !is.na(dsp) && nzchar(dsp)) {
          return(as.character(dsp))
        }
      }
      v
    },
    character(1)
  )
  list(values = values, display = unname(display))
}

# ---- occurrence display (SOC>PT AE incidence) ------------------------------
#
# An occurrence display frame has the SAME column contract as summary/crosstab
# (a `label` stub + one column per arm) but a DIFFERENT row shape: a top-level
# (SOC) header row followed by its own indented (PT) children -- indent is
# baked into `label` as literal leading spaces, matching the existing
# category-block idiom (arpillar's contract, not tabular's native
# `col_spec(usage = "group")` grouping; see fct_render_ard.R's hierarchy notes).
# v1 supports 1 level (PT only, flat) or 2 levels (SOC>PT); N-level nesting is
# rejected upstream by `.hierarchy_items()`.

# The cards `over_variables` bucket in an occurrence ARD: one row per arm
# holding distinct subjects with >=1 event (the "any adverse event" count).
.OCC_OVERALL_VAR <- "..ard_hierarchical_overall.."

#' The `overall_row` option: show the "any adverse event" overall row. ON by
#' default (a standard AE-table row); any non-FALSE value is on. Read at BOTH
#' the ARD stage (gates the `over_variables` bucket) and the display stage.
#' @noRd
.occ_overall_opt <- function(object) {
  !identical(object@options$overall_row, FALSE)
}

#' The `overall_label` option: the overall row's stub text. Defaults to the
#' standard "Subjects with any adverse event"; a sponsor may reword it.
#' @noRd
.occ_overall_label_opt <- function(object) {
  v <- object@options$overall_label
  if (is.null(v) || length(v) != 1L || is.na(v) || !nzchar(v)) {
    return("Subjects with any adverse event")
  }
  as.character(v)[[1L]]
}

#' The occurrence display: an optional "any adverse event" overall row, then a
#' SOC header row + indented PT rows per arm.
#' @noRd
.occurrence_display <- function(d, object, theme = list()) {
  arm_var <- attr(d, "arm_var") %||% .arm_var(object)
  arms <- .apply_arm_levels(
    .occ_arm_levels(d, arm_var),
    .arm_item_levels(object)
  )
  hier_items <- .hierarchy_items(object)
  hier_vars <- vapply(hier_items, function(it) it@name, character(1))
  sort_mode <- .hier_sort_opt(object)

  soc_blocks <- if (length(hier_vars) == 1L) {
    list(.occ_flat_block(d, hier_vars[[1L]], arms, sort_mode))
  } else {
    .occ_nested_block(d, hier_vars[[1L]], hier_vars[[2L]], arms, sort_mode)
  }
  # The "any adverse event" overall row is its OWN block, so the shared
  # group_skip spacer separates it from the first SOC exactly as it separates
  # the SOC blocks from each other -- not bolted on after .skip_blocks has run.
  overall <- .occ_overall_block(d, object, arms)
  blocks <- c(if (is.null(overall)) NULL else list(overall), soc_blocks)
  blocks <- .skip_blocks(blocks, arms, .group_skip_opt(object, theme))
  do.call(rbind, c(blocks, list(stringsAsFactors = FALSE)))
}

#' The "Subjects with any adverse event" overall block: one top-level
#' (unindented) row of distinct subjects with >=1 event per arm, formatted like
#' a SOC row. Returns NULL when `overall_row` is off, or when the ARD carries no
#' `over_variables` bucket (an occurrence ARD built before this option, or empty
#' event data) -- so the caller simply omits the block, never losing the body.
#' Returned as its OWN block so the shared group_skip spacer separates it from
#' the first SOC (see `.occurrence_display()`).
#' @noRd
.occ_overall_block <- function(d, object, arms) {
  if (!.occ_overall_opt(object)) {
    return(NULL)
  }
  ov <- d[d$variable == .OCC_OVERALL_VAR, ]
  if (nrow(ov) == 0L) {
    return(NULL)
  }
  cells <- vapply(arms, function(a) .fmt_count_cell(ov, a, NULL), character(1))
  .row_flat(.occ_overall_label_opt(object), cells, arms)
}

#' A 1-level (PT-only) occurrence block: every row at the same depth,
#' single `label` stub column (SOC parent absent, so tabular's group_display
#' has nothing to key on -- keep the legacy flat frame shape here).
#' @noRd
.occ_flat_block <- function(d, pt_var, arms, sort_mode) {
  vd <- d[d$variable == pt_var, ]
  levels <- .occ_ordered_levels(vd, arms, sort_mode)
  rows <- lapply(levels, function(lv) {
    cells <- vapply(arms, function(a) .fmt_count_cell(vd, a, lv), character(1))
    .row_flat(lv, cells, arms)
  })
  do.call(rbind, c(rows, list(stringsAsFactors = FALSE)))
}

#' The 2-level (SOC>PT) occurrence blocks: a LIST of per-SOC block frames, each
#' a header row per SOC with its own indented PT children immediately beneath.
#' The caller (`.occurrence_display()`) interleaves group_skip spacers and
#' rbinds, so the overall "any event" block shares the SAME spacer mechanism.
#'
#' The SOC that a PT belongs to is NOT expressed as a column on the ARD's
#' hierarchical rows in a way `.fmt_count_cell()`/`.occ_ordered_levels()` can
#' key on directly (they match by PT NAME + arm only) -- so each SOC's PT
#' rows are sliced out of `pt_d` by `group2_level == soc` (the enclosing SOC
#' `.occ_parent_map()` already reads) before formatting or ordering. This
#' keeps a PT that legitimately recurs under two SOCs (rare in MedDRA, but not
#' impossible) rendering as an independent child row -- with its own per-SOC
#' n(%) -- under EACH parent, instead of colliding on the shared PT name.
#' @noRd
.occ_nested_block <- function(d, soc_var, pt_var, arms, sort_mode) {
  soc_d <- d[d$variable == soc_var, ]
  pt_d <- d[d$variable == pt_var, ]
  parent <- .occ_parent_map(d, soc_var, pt_var)

  socs <- .occ_ordered_levels(soc_d, arms, sort_mode)
  blocks <- lapply(socs, function(soc) {
    soc_cells <- vapply(
      arms,
      function(a) .fmt_count_cell(soc_d, a, soc),
      character(1)
    )
    header <- .row_flat(soc, soc_cells, arms)

    pts <- parent$pt[parent$soc == soc]
    soc_pt_d <- pt_d[.occ_level_in(pt_d, pts) & .occ_group2_is(pt_d, soc), ]
    pts <- .occ_ordered_levels(soc_pt_d, arms, sort_mode, pts)
    pt_rows <- lapply(pts, function(pt) {
      cells <- vapply(
        arms,
        function(a) .fmt_count_cell(soc_pt_d, a, pt),
        character(1)
      )
      .row_flat(paste0("  ", pt), cells, arms)
    })
    do.call(rbind, c(list(header), pt_rows, list(stringsAsFactors = FALSE)))
  })
  blocks
}

#' The child (SOC, PT) pairs, derived from the ARD's own hierarchical rows.
#'
#' Every hierarchical-context row for the leaf variable carries `group2`/
#' `group2_level` -- the enclosing SOC -- alongside its own `variable_level`
#' (the PT). Keyed by the (soc, pt) PAIR, not the PT name alone: a PT string
#' that legitimately occurs under two different SOCs (rare in MedDRA, since a
#' PT normally has one primary SOC, but not guaranteed) must produce TWO
#' entries here, one per SOC -- deduping by PT name alone would silently drop
#' the second SOC's child row.
#' @noRd
.occ_parent_map <- function(d, soc_var, pt_var) {
  pt_hier <- d[d$variable == pt_var & d$context == "hierarchical", ]
  pt <- .occ_unwrap(pt_hier$variable_level)
  soc <- .occ_unwrap(pt_hier$group2_level)
  keep <- !is.na(pt) & !is.na(soc)
  pairs <- data.frame(soc = soc[keep], pt = pt[keep], stringsAsFactors = FALSE)
  pairs[!duplicated(pairs), ]
}

#' Logical index of `vd` rows whose `group2_level` (the enclosing SOC) is `soc`.
#' @noRd
.occ_group2_is <- function(vd, soc) {
  g2 <- .occ_unwrap(vd$group2_level)
  ok <- g2 == soc
  ok[is.na(ok)] <- FALSE
  ok
}

#' Levels in ARD appearance order, re-ordered by `sort_mode`.
#'
#' `"freq"` (default) ranks by descending pooled (all-arm) incidence count,
#' alphabetical tiebreak for a deterministic golden. `"alpha"` ranks
#' alphabetically. `only` restricts to a given subset (preserving `sort_mode`
#' ranking) -- used for a SOC's own PT children.
#' @noRd
.occ_ordered_levels <- function(vd, arms, sort_mode, only = NULL) {
  levels <- if (is.null(only)) .level_order(vd) else only
  if (length(levels) <= 1L) {
    return(levels)
  }
  if (identical(sort_mode, "alpha")) {
    return(levels[order(levels)])
  }
  mag <- vapply(levels, function(lv) .occ_pooled_n(vd, arms, lv), double(1))
  levels[order(-mag, levels)]
}

#' The pooled (summed-across-arms) subject count `n` at one hierarchy level.
#'
#' A sort key only -- occurrence does not synthesize a rendered Total column
#' (matching the existing arms-only display-frame contract).
#' @noRd
.occ_pooled_n <- function(vd, arms, level) {
  sum(vapply(
    arms,
    function(a) {
      n <- .stat_value_level(vd, a, level, "n")
      if (is.na(n)) 0 else n
    },
    double(1)
  ))
}

#' Logical index of `vd` rows whose `variable_level` is one of `levels`.
#' @noRd
.occ_level_in <- function(vd, levels) {
  lv <- .occ_unwrap(vd$variable_level)
  ok <- lv %in% levels
  ok[is.na(ok)] <- FALSE
  ok
}

#' Treatment arm levels for a HIERARCHICAL ard_stack_hierarchical() ARD.
#'
#' Different shape from `.arm_levels()`: the by-var univariate rows on a
#' hierarchical ARD carry the arm as `variable == arm_var` /
#' `variable_level`, NOT `group1 == arm_var` (that column is unused/NA on
#' those rows) -- `.arm_levels()` would silently return character(0) here.
#' @noRd
.occ_arm_levels <- function(d, arm_var) {
  ad <- d[!is.na(d$variable) & d$variable == arm_var, ]
  lv <- .occ_unwrap(ad$variable_level)
  lv <- lv[!is.na(lv)]
  lv[!duplicated(lv)]
}

#' Unwrap a cards list column (each element a length-<=1 value) to character.
#' @noRd
.occ_unwrap <- function(x) {
  vapply(
    x,
    function(v) if (length(v)) as.character(v[[1L]]) else NA_character_,
    character(1)
  )
}

#' The `hier_sort` display option: `"freq"` (default) or `"alpha"`.
#' @noRd
.hier_sort_opt <- function(object) {
  s <- object@options$hier_sort
  if (is.null(s) || length(s) != 1L || is.na(s) || !s %in% c("freq", "alpha")) {
    return("freq")
  }
  s
}

# ---- cell formatting ------------------------------------------------------

#' Format a measure cell: one part -> the value; two parts -> "v1 (v2)".
#'
#' `parts` names the ARD `stat_name`s to combine. A single "N" renders as an
#' integer; a single continuous stat at its per-stat precision; a two-part
#' `c("mean", "sd")` as "mean (sd)"; `c("p25", "p75")` / `c("min", "max")` as
#' "lo, hi". An absent stat renders "NA" so a mis-keyed ARD is visible, never
#' silently blank.
#' @noRd
.fmt_measure_cell <- function(vd, arm, parts, decimals, variable = NULL) {
  # Defensive: a stat-less spec renders an empty cell rather than indexing an
  # empty vector (`.rows_to_measure` already drops such rows upstream).
  if (length(parts) == 0L) {
    return("")
  }
  vals <- vapply(
    parts,
    function(p) {
      .num_precision(.stat_value(vd, arm, p), .stat_dp(p, variable, decimals))
    },
    character(1)
  )
  if (length(parts) == 1L) {
    return(vals[[1L]])
  }
  if (identical(parts, c("mean", "sd"))) {
    return(paste0(vals[[1L]], " (", vals[[2L]], ")"))
  }
  # Q1,Q3 and Min,Max: comma-separated pair.
  paste0(vals[[1L]], ", ", vals[[2L]])
}

#' Format a category cell for one level x arm: "n (pct)" with pct at 1 dp.
#'
#' A level absent from an arm (never observed there) counts as zero: "0 (0.0)".
#' @noRd
.fmt_count_cell <- function(vd, arm, level, pct_dp = 1L, fmt = "n_pct") {
  # `level = NULL` -> the single arm-keyed count (the overall "any event" row
  # carries no variable_level); otherwise the per-level count.
  n <- if (is.null(level)) {
    .stat_value(vd, arm, "n")
  } else {
    .stat_value_level(vd, arm, level, "n")
  }
  p <- if (is.null(level)) {
    .stat_value(vd, arm, "p")
  } else {
    .stat_value_level(vd, arm, level, "p")
  }
  n_txt <- if (is.na(n)) "0" else .num_precision(n, 0L)
  p_txt <- if (is.na(p)) {
    .num_precision(0, pct_dp)
  } else {
    .num_precision(p * 100, pct_dp)
  }
  switch(fmt, n = n_txt, pct = p_txt, paste0(n_txt, " (", p_txt, ")"))
}

#' Format a numeric to a fixed number of decimals, ASCII, no thousands sep.
#'
#' `NA` (a missing stat) renders "NA". Uses `formatC(format = "f")` so the
#' output is locale-independent and deterministic (no scientific notation, no
#' grouping mark).
#' @noRd
.num_precision <- function(x, dp) {
  if (length(x) == 0L || is.na(x)) {
    return("NA")
  }
  formatC(x, format = "f", digits = dp, big.mark = "")
}

# ---- ARD value lookup -----------------------------------------------------

#' The scalar value of one stat for one arm of a (single-variable) ARD slice.
#'
#' `vd` is already filtered to one variable. Match on arm (`group1_level`, a
#' cards list column) and `stat_name`; return `NA_real_` when absent.
#' @noRd
.stat_value <- function(vd, arm, stat_name) {
  hit <- .arm_rows(vd, arm) & vd$stat_name == stat_name
  .pull_stat(vd$stat[hit])
}

#' The value of one stat for one arm AND one categorical level.
#' @noRd
.stat_value_level <- function(vd, arm, level, stat_name) {
  lv <- vapply(
    vd$variable_level,
    function(x) if (length(x)) as.character(x[[1L]]) else NA_character_,
    character(1)
  )
  hit <- .arm_rows(vd, arm) & lv == level & vd$stat_name == stat_name
  hit[is.na(hit)] <- FALSE
  .pull_stat(vd$stat[hit])
}

#' Logical index of the rows of `vd` belonging to `arm`.
#'
#' `group1_level` is a cards list column (each element a length-1 value); unlist
#' to compare.
#' @noRd
.arm_rows <- function(vd, arm) {
  lvl <- vapply(
    vd$group1_level,
    function(x) if (length(x)) as.character(x[[1L]]) else NA_character_,
    character(1)
  )
  ok <- lvl == arm
  ok[is.na(ok)] <- FALSE
  ok
}

#' Unwrap a length-<=1 selection of the cards `stat` list column to a scalar.
#' @noRd
.pull_stat <- function(sel) {
  if (length(sel) == 0L) {
    return(NA_real_)
  }
  v <- sel[[1L]]
  if (length(v) == 0L || is.null(v)) {
    return(NA_real_)
  }
  as.numeric(v[[1L]])
}

# ---- level / arm ordering -------------------------------------------------

#' Categorical level labels in ARD appearance order (deduplicated).
#' @noRd
.level_order <- function(vd) {
  lv <- vapply(
    vd$variable_level,
    function(x) if (length(x)) as.character(x[[1L]]) else NA_character_,
    character(1)
  )
  lv <- lv[!is.na(lv)]
  lv[!duplicated(lv)]
}

#' Treatment arm level labels in ARD appearance order (deduplicated).
#' @noRd
.arm_levels <- function(d, arm_var) {
  ad <- d[!is.na(d$group1) & d$group1 == arm_var, ]
  lv <- vapply(
    ad$group1_level,
    function(x) if (length(x)) as.character(x[[1L]]) else NA_character_,
    character(1)
  )
  lv <- lv[!is.na(lv)]
  lv[!duplicated(lv)]
}

# ---- small builders -------------------------------------------------------

#' A one-row display data.frame: `group` + `stat_label` stub columns plus
#' one cell per arm. Used by the SUMMARY path (measure + category blocks);
#' the OCCURRENCE path keeps the legacy single-column `.row_flat()` shape
#' so its SOC header row can carry the SOC-total incidence counts (which
#' the synthesised `group_display = "header_row"` header cannot).
#'
#' Arm columns are named by the arm level literal so the wide frame's column
#' names ARE the arm levels (the pinned display-frame contract).
#' @noRd
.row <- function(group, stat, cells, arms) {
  out <- data.frame(
    group = group,
    stat_label = stat,
    stringsAsFactors = FALSE
  )
  for (i in seq_along(arms)) {
    out[[arms[[i]]]] <- cells[[i]]
  }
  out
}

#' The legacy single-column `.row()`: one `label` stub column plus one
#' cell per arm. Kept for the OCCURRENCE path where the SOC header row
#' carries its own incidence counts (a leaf-only frame plus a group-only
#' synthesised header would lose those). Not used by the summary path.
#' @noRd
.row_flat <- function(label, cells, arms) {
  out <- data.frame(label = label, stringsAsFactors = FALSE)
  for (i in seq_along(arms)) {
    out[[arms[[i]]]] <- cells[[i]]
  }
  out
}

#' Interleave a blank spacer row between OCCURRENCE display blocks --
#' the `group_skip` layout option (default ON) for occurrence tables
#' only. Summary blocks get their between-block spacer from tabular's
#' col_spec(group_skip = TRUE) at render time. Kept here for occurrence,
#' whose single-`label`-column frame does not carry group semantics.
#' @noRd
.skip_blocks <- function(blocks, arms, on) {
  if (!isTRUE(on) || length(blocks) <= 1L) {
    return(blocks)
  }
  blank <- .row_flat("", rep("", length(arms)), arms)
  out <- vector("list", 2L * length(blocks) - 1L)
  for (i in seq_along(blocks)) {
    out[[2L * i - 1L]] <- blocks[[i]]
    if (i < length(blocks)) {
      out[[2L * i]] <- blank
    }
  }
  out
}

#' The `group_skip` layout option: TRUE unless explicitly disabled.
#' Setup `theme$layout$group_skip` acts as the study default; per-output
#' `options$group_skip = FALSE` still wins.
#' @noRd
.group_skip_opt <- function(object, theme = list()) {
  !identical(
    resolve_option(object, theme, "group_skip", "layout.group_skip", TRUE),
    FALSE
  )
}

#' An item's display label, falling back to the source variable name.
#' @noRd
.item_label <- function(it) {
  if (nzchar(it@label)) it@label else it@name
}

# Map an engine measure `stat_name` to its per-stat field in theme$decimals.
.STAT_TO_DEC <- c(
  N = "n",
  mean = "mean",
  sd = "sd",
  median = "median",
  min = "min",
  max = "max"
)

#' The T-103 precision derivation for one stat off a base precision `d` (the
#' variable's observed / collected decimal precision). Per the Global TLG
#' requirement T-103: `N` -> 0; extremes (`min`/`max`/`sum`) -> `d`; spread
#' (`sd`/`se`/`var`/`geosd`/`geose`) -> `d + 2`; everything else (mean, median,
#' quantiles, IQR, geometric mean, CI bounds, CV) -> `d + 1`.
#' @noRd
.derive_dp <- function(stat_name, d) {
  d <- as.integer(d)
  switch(
    stat_name,
    N = 0L,
    min = ,
    max = ,
    sum = d,
    sd = ,
    se = ,
    var = ,
    geosd = ,
    geose = d + 2L,
    d + 1L
  )
}

#' The decimal count for one measure statistic of one variable.
#'
#' Resolution, most specific first:
#'   1. Per-VARIABLE base `theme$decimals[["V|<var>"]]` / `[["P|<var>"]]` (the
#'      Setup Decimals-by-variable table): that variable's own base drives the
#'      derivation (`.derive_dp`), so it wins over a study-wide per-stat rule.
#'   2. Per-STAT absolute `theme$decimals$<field>` (n/mean/sd/median/min/max):
#'      a study-wide fixed dp for that statistic.
#'   3. The base precision `d` through `.derive_dp` (T-103 offsets): an explicit
#'      study/output base `dec$base` wins; else the variable's OBSERVED precision
#'      (`dec$observed[[variable]]`, stamped by `build_ard`); else the fallback.
#' A percentage's dp is handled in `.fmt_count_cell` (theme$decimals$pct).
#' @noRd
.stat_dp <- function(stat_name, variable, dec) {
  if (!is.null(variable)) {
    vk <- dec$by_var[[paste0("V|", variable)]] %||%
      dec$by_var[[paste0("P|", variable)]]
    vi <- suppressWarnings(as.integer(vk))
    if (length(vi) == 1L && !is.na(vi)) {
      return(.derive_dp(stat_name, vi))
    }
  }
  field <- unname(.STAT_TO_DEC[stat_name])
  if (!is.na(field)) {
    a <- suppressWarnings(as.integer(dec$per[[field]]))
    if (length(a) == 1L && !is.na(a)) {
      return(a)
    }
  }
  d <- dec$base
  if (is.null(d) && !is.null(variable)) {
    ov <- suppressWarnings(as.integer(dec$observed[[variable]]))
    if (length(ov) == 1L && !is.na(ov)) {
      d <- ov
    }
  }
  if (is.null(d)) {
    d <- .DECIMALS_DEFAULT
  }
  .derive_dp(stat_name, d)
}

#' Flatten arframe's "decimals by variable" register (`theme$decimals_by`, the
#' Setup > Summaries table) into the flat `V|<col>` / `P|<param>` -> integer-dp
#' map that `.stat_dp()` keys on.
#'
#' Each rule is `list(names = c("V|AGE", "P|WEIGHTBL"), dp)` sharing one dp
#' across its already-encoded names; a later rule wins a key collision. A
#' malformed rule (no `names`, or a non-integer `dp`) is skipped, never an
#' abort -- a display register must not break a render. Empty register ->
#' empty map, so the render stays byte-identical to the pre-wiring leg.
#'
#' ponytail: reads the stored `names` shape only; a truly-legacy single-`name`
#' rule isn't re-encoded here -- arframe migrates `name` -> `names` on any edit.
#' @noRd
.flatten_decimals_by <- function(theme) {
  rules <- .theme_at(theme, "decimals_by")
  if (!is.list(rules) || length(rules) == 0L) {
    return(list())
  }
  out <- list()
  for (rl in rules) {
    if (!is.list(rl)) {
      next
    }
    nms <- as.character(rl$names %||% character(0))
    dp <- suppressWarnings(as.integer(rl$dp))
    if (length(nms) == 0L || length(dp) != 1L || is.na(dp)) {
      next
    }
    for (nm in nms) {
      out[[nm]] <- dp
    }
  }
  out
}

#' The resolved decimals context: a base precision plus the granular study
#' overrides (Setup > Decimals).
#'
#' Returns `list(base, per, by_var)`: `base` is the per-output / study base
#' `d` (object `options$decimals`, else `theme$decimals$d`, else
#' `.DECIMALS_DEFAULT`); `per` is the per-stat absolute map
#' (n/pct/mean/sd/median/min/max) off `theme$decimals`; `by_var` is the
#' per-variable / per-parameter base map (`V|<col>` / `P|<param>` keys),
#' merged from the arframe Setup register `theme$decimals_by` (the live write
#' path, `.flatten_decimals_by()`) over any legacy `V|`/`P|` keys carried
#' inline on `theme$decimals`. `.stat_dp()` and `.fmt_count_cell()` consume
#' these. An absent granular map leaves `per`/`by_var` empty, so the render
#' falls through to the base derivation, byte-identical to the pre-granular leg.
#' @noRd
.decimals_opt <- function(object, theme = list()) {
  d <- resolve_option(object, theme, "decimals", "decimals.d", NULL)
  # NULL (not the fallback) when unset, so `.stat_dp()` can fall through to the
  # variable's observed precision before the hardcoded default.
  base <- if (is.null(d) || length(d) != 1L || is.na(d)) {
    NULL
  } else {
    as.integer(d)
  }
  dec <- .theme_at(theme, "decimals")
  if (!is.list(dec)) {
    dec <- list()
  }
  per <- dec[intersect(
    names(dec),
    c("n", "pct", "mean", "sd", "median", "min", "max")
  )]
  by_var <- utils::modifyList(
    dec[grepl("^[VP]\\|", names(dec))],
    .flatten_decimals_by(theme)
  )
  list(base = base, per = per, by_var = by_var)
}

#' The extended continuous-statistic functions -- arframe's Setup > Summaries
#' vocabulary beyond cards' default eight.
#'
#' Spliced onto `cards::continuous_summary_fns()` in `.summary_call()` so the
#' ARD carries every atom a study might select; the display stage picks which
#' to show. The default eight (N/mean/sd/median/p25/p75/min/max) stay cards-
#' verbatim -- these only ADD, so an unchanged output renders byte-identically
#' (test-golden_strip.R). Each function's LIST NAME is the engine `stat_name`
#' the display keys on; `.ATOM_TO_STAT` maps the few atoms whose name differs.
#'
#' Conventions: `na.rm = TRUE` throughout (matching cards' defaults); spread /
#' error / CI denominators use the NON-missing count; percentiles use
#' `type = 2` (SAS-compatible), matching cards' own p25/p75. `lclm`/`uclm` are
#' the two-sided 95% t-interval of the mean (no theme knob feeds these yet; a
#' SAP-driven level is future work). The geometric family is the standard
#' log-domain PK form (geomean = back-transformed mean-log; geoCV% =
#' `100*sqrt(exp(sd(log)^2)-1)`) and needs positive data -- a non-positive
#' value yields NaN, an honest "undefined" signal rather than a wrong number.
#' @noRd
.cont_extra_fns <- function() {
  nn <- function(x) sum(!is.na(x))
  tcrit <- function(x) stats::qt(0.975, nn(x) - 1L)
  qn <- function(x, p) unname(stats::quantile(x, p, na.rm = TRUE, type = 2))
  list(
    sum = function(x) sum(x, na.rm = TRUE),
    se = function(x) stats::sd(x, na.rm = TRUE) / sqrt(nn(x)),
    cv = function(x) 100 * stats::sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE),
    var = function(x) stats::var(x, na.rm = TRUE),
    iqr = function(x) qn(x, 0.75) - qn(x, 0.25),
    p1 = function(x) qn(x, 0.01),
    p5 = function(x) qn(x, 0.05),
    p10 = function(x) qn(x, 0.10),
    p90 = function(x) qn(x, 0.90),
    p95 = function(x) qn(x, 0.95),
    p99 = function(x) qn(x, 0.99),
    lclm = function(x) {
      mean(x, na.rm = TRUE) -
        tcrit(x) * stats::sd(x, na.rm = TRUE) / sqrt(nn(x))
    },
    uclm = function(x) {
      mean(x, na.rm = TRUE) +
        tcrit(x) * stats::sd(x, na.rm = TRUE) / sqrt(nn(x))
    },
    geomean = function(x) exp(mean(log(x), na.rm = TRUE)),
    geosd = function(x) exp(stats::sd(log(x), na.rm = TRUE)),
    geocv = function(x) 100 * sqrt(exp(stats::sd(log(x), na.rm = TRUE)^2) - 1),
    geose = function(x) exp(stats::sd(log(x), na.rm = TRUE) / sqrt(nn(x))),
    geolclm = function(x) {
      lx <- log(x)
      exp(
        mean(lx, na.rm = TRUE) -
          tcrit(x) * stats::sd(lx, na.rm = TRUE) / sqrt(nn(x))
      )
    },
    geouclm = function(x) {
      lx <- log(x)
      exp(
        mean(lx, na.rm = TRUE) +
          tcrit(x) * stats::sd(lx, na.rm = TRUE) / sqrt(nn(x))
      )
    }
  )
}

# Map arframe's continuous stat ATOMS (the Setup > Summaries vocabulary) to
# the engine `stat_name`s the ARD carries. Only the RENAMES are listed; every
# other atom (mean/sd/median/min/max and the `.cont_extra_fns()` additions --
# se/cv/var/iqr/sum/p1..p99/lclm/uclm/geo*) maps to itself via the identity
# passthrough in `.rows_to_measure()`. `qrange` is an alias of `iqr` (both the
# Q3-Q1 spread), so it shares the single `iqr` computation.
.ATOM_TO_STAT <- c(
  n = "N",
  q1 = "p25",
  q3 = "p75",
  qrange = "iqr"
)

#' Convert study continuous ROWS (`list(label, stats = <atoms>)`, the Setup
#' vocabulary) to the engine's measure-row shape (`list(label, parts =
#' <stat_name>)`). Atom -> `stat_name` via `.ATOM_TO_STAT` (identity for the
#' shared names).
#' @noRd
.rows_to_measure <- function(rows) {
  out <- lapply(rows, function(r) {
    atoms <- as.character(r$stats %||% r$parts)
    # A Setup row with no stat picked yet (`+ Add statistic row` before a
    # selection) carries empty atoms -- drop it so it renders nothing, never a
    # stat-less measure block (which indexes an empty cell vector and aborts
    # with "subscript out of bounds").
    if (length(atoms) == 0L) {
      return(NULL)
    }
    mapped <- unname(.ATOM_TO_STAT[atoms])
    parts <- ifelse(is.na(mapped), atoms, mapped)
    list(
      label = as.character(r$label %||% paste(atoms, collapse = ", ")),
      parts = parts
    )
  })
  Filter(Negate(is.null), out)
}

#' Is `rows` a usable study continuous-row list (each entry a list naming its
#' stat atoms in `stats`/`parts`)?
#' @noRd
.usable_rows <- function(rows) {
  is.list(rows) &&
    length(rows) > 0L &&
    all(vapply(
      rows,
      function(r) is.list(r) && !is.null(r$stats %||% r$parts),
      logical(1)
    ))
}

#' The measure statistic rows to render, resolved study-first.
#'
#' The row SET (labels + which ARD stats each row combines) comes from
#' `theme$summaries$continuous` (Setup > Summaries) when populated, else the
#' engine default block `.MEASURE_ROWS`. A per-output `options$stats` then
#' SELECTS a subset by label, in its own order (unknown labels dropped
#' silently; empty / all-unknown keeps the full set -- a display option never
#' aborts a render). Empty theme + no `options$stats` -> `.MEASURE_ROWS`,
#' byte-identical to the pre-theme leg (`test-golden_strip.R`).
#' @noRd
.stats_opt <- function(object, theme = list()) {
  study <- .theme_at(theme, "summaries.continuous")
  base <- if (.usable_rows(study)) .rows_to_measure(study) else .MEASURE_ROWS
  # Every study row was incomplete (dropped in `.rows_to_measure`) -> fall back
  # to the engine default rather than render an empty measure block.
  if (length(base) == 0L) {
    base <- .MEASURE_ROWS
  }
  sel <- object@options$stats
  if (is.null(sel)) {
    return(base)
  }
  labels <- vapply(base, `[[`, "", "label")
  idx <- match(as.character(sel), labels)
  idx <- idx[!is.na(idx)]
  if (length(idx) == 0L) {
    return(base)
  }
  base[idx]
}

# ---- render_spec -----------------------------------------------------------

#' Build the 'tabular' spec for an ARD (the screen == paper seam)
#'
#' Pivot the ARD to a wide display frame with [render_display()], then build
#' the 'tabular' spec that both the RTF backend and a Shiny/HTML preview render
#' from -- `cols()` / `col_spec()` (decimal alignment on the arm columns), a
#' hand-built `headers()` treatment-group banner (pivot emits no spanners), and
#' `tabular(titles =, footnotes =)`. This is the ONE spec construction shared by
#' [render_rtf()] (emits it to RTF) and any on-screen preview (renders it with
#' `htmltools::as.tags()`) -- the two surfaces never diverge because they build
#' from the same spec object.
#'
#' @details
#' **Banner built by hand.** `render_display()` produces arm columns named by
#' the arm level literal; there are no spanners in the wide frame, so the
#' `"Treatment Group"` header band is constructed here from those column names.
#'
#' **Title block mirrors the screen.** The spec's titles are the same
#' three-line block a screen preview paints: the TLF number line
#' (`"<number_label> <number>"` from `options`, when a number is set), the
#' title, and the population subtitle (the first footnote). Footnotes carry
#' every `@footnotes` line plus the verbatim `options$source` line when the
#' object has one -- the engine never stamps a date itself, so the emit stays
#' byte-deterministic.
#'
#' **Column widths are pinned.** Every visible column gets an explicit width:
#' 'tabular's own resolved autofit width plus a small slack, so a paper
#' viewer whose font metrics run slightly wide (Word substituting for the
#' embedded mono face) still fits every cell on one line instead of breaking
#' mid-cell.
#'
#' **No emit.** This function stops at the spec; it never touches a file path
#' or a backend format. [render_rtf()] is the emit leg: guard the path, call
#' this function, then `tabular::emit(spec, path, format = "rtf")`.
#'
#' @param ard *The Analysis Results Data.* `<card>: required`. From
#'   [build_ard()].
#' @param object *The configured output.* `<object>: required`. Supplies the
#'   table `title`, the display `options`, and any `footnotes`.
#' @param theme *Study-level defaults.* `<list>: default `list()``. Threaded
#'   into [render_display()] and the internal preset builder so page chrome
#'   and per-stat display keys inherit from Setup when the output does not
#'   override.
#'
#' @return *`<tabular::tabular_spec>`.* The assembled spec. Feed it to
#'   `tabular::emit()` for a file backend, or `htmltools::as.tags()` for an
#'   on-screen preview.
#'
#' @examples
#' # ---- Example 1: build a demographics spec and preview it as HTML tags ----
#' #
#' # The same spec [render_rtf()] emits to paper, previewed on screen instead.
#' df <- data.frame(
#'   USUBJID = sprintf("S%02d", 1:6),
#'   TRT01P = c("A", "B", "A", "B", "A", "B"),
#'   AGE = c(30, 40, 50, 60, 55, 33),
#'   SEX = c("M", "F", "M", "F", "F", "M"),
#'   stringsAsFactors = FALSE
#' )
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' obj <- object(
#'   id = "t1", type = "summary", dataset = "ADSL",
#'   title = "Demographics and Baseline Characteristics",
#'   roles = list(
#'     role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
#'     role(slot = "summarize", items = list(
#'       data_item(name = "AGE", label = "Age (years)", role_type = "measure"),
#'       data_item(name = "SEX", label = "Sex", role_type = "category")
#'     ))
#'   )
#' )
#' spec <- render_spec(build_ard(con, obj), obj)
#' tabular::is_tabular_spec(spec)
#' engine_close(con)
#'
#' # ---- Example 2: emit that same spec to RTF, byte-for-byte via render_rtf ----
#' #
#' # render_rtf() is `render_spec()` plus a path guard and `tabular::emit()` --
#' # emitting the spec yourself matches render_rtf()'s output exactly.
#' out <- tempfile(fileext = ".rtf")
#' tabular::emit(spec, out, format = "rtf")
#' file.exists(out)
#'
#' @seealso [render_rtf()] for the emit leg built on this spec;
#'   [render_display()] for the pure pivot this assembles from.
#' @export
render_spec <- function(ard, object, theme = list()) {
  disp <- render_display(ard, object, theme)
  # Statistics-as-columns (Capability 2) has its own tabular assembly: the data
  # columns are (arm x measure x stat), spanned arm > measure, not arm columns.
  stat_cols <- attr(disp, "stat_cols")
  if (!is.null(stat_cols)) {
    return(.render_stat_columns_spec(disp, object, theme, stat_cols))
  }
  # Nested `by` group columns (`.by1..byN`) are stub columns, not arms: exclude
  # them from the arm set alongside the other reserved stub names.
  by_cols <- attr(disp, "by_cols")
  arms <- setdiff(
    names(disp),
    c("label", "group", "stat_label", ".page", names(by_cols))
  )
  d <- as.data.frame(ard)

  spec <- tabular::tabular(
    disp,
    titles = .rtf_titles(object),
    footnotes = .rtf_footnotes(object)
  )
  # Geometry + page chrome FIRST: `.pin_col_widths()` measures autofit under
  # the spec's preset, so the preset must be attached before the pin.
  spec <- .apply_preset(spec, object, theme)
  spec <- .apply_cols(
    spec,
    arms,
    .header_n_labels(d, object, arms, theme),
    object,
    theme,
    by_cols
  )
  spec <- .apply_spans(spec, object, arms)
  spec <- .apply_subgroup(spec, object, d, disp)
  spec <- .apply_panels(spec, object)
  .pin_col_widths(spec, .printable_width_in(object, theme))
}

#' Assemble the tabular spec for a stats-as-columns frame (Capability 2): the
#' by-level stub columns, one decimal-aligned column per (arm, measure, stat)
#' labelled with its stat, and nested `arm > measure` spanning headers. The
#' by group columns come first (outer = leftmost); the stat columns follow in
#' the frame's own (arm-outer) order so each spanner band is contiguous.
#' @noRd
.render_stat_columns_spec <- function(disp, object, theme, stat_cols) {
  by_cols <- attr(disp, "by_cols")
  spec <- tabular::tabular(
    disp,
    titles = .rtf_titles(object),
    footnotes = .rtf_footnotes(object)
  )
  spec <- .apply_preset(spec, object, theme)

  skip_off <- !.group_skip_opt(object, theme)
  by_specs <- list()
  for (bn in names(by_cols)) {
    args <- list(
      usage = "group",
      group_display = "header_row",
      label = as.character(by_cols[[bn]])
    )
    if (skip_off) {
      args$group_skip <- FALSE
    }
    by_specs[[bn]] <- do.call(tabular::col_spec, args)
  }
  labels <- stat_cols$col_labels
  stat_specs <- stats::setNames(
    lapply(names(labels), function(cn) {
      tabular::col_spec(label = as.character(labels[[cn]]), align = "decimal")
    }),
    names(labels)
  )
  spec <- do.call(tabular::cols, c(list(spec), by_specs, stat_specs))

  # Nested arm > measure spanners: `headers("Placebo" = list("Value" = cols,
  # "Change" = cols), "Drug" = ...)` -- tabular nests a named-list value.
  spec <- do.call(tabular::headers, c(list(spec), stat_cols$spanner))

  spec <- .apply_panels(spec, object)
  .pin_col_widths(spec, .printable_width_in(object, theme))
}

# ---- render_rtf -----------------------------------------------------------

#' Render an ARD to a byte-deterministic RTF table (the golden gate)
#'
#' Build the 'tabular' spec with [render_spec()] and emit it to an RTF file at
#' `path` -- the emit leg of the screen == paper seam. A footnote is always
#' present, which keeps the RTF byte-deterministic (the 'tabular' RTF backend
#' embeds no timestamp).
#'
#' @details
#' **Deterministic by construction.** The 'tabular' footnoted RTF carries no
#' date/time, so two renders of the same object are byte-identical -- the golden
#' is a stable oracle with no timestamp to freeze.
#'
#' @param ard *The Analysis Results Data.* `<card>: required`. From
#'   [build_ard()].
#' @param object *The configured output.* `<object>: required`. Supplies the
#'   table `title`, the display `options`, and any `footnotes`.
#' @param path *Destination RTF path.* `<character(1)>: required`. Must end in
#'   `.rtf`; the parent directory must exist.
#' @param theme *Study-level defaults.* `<list>: default `list()``. Passed to
#'   [render_spec()] so the emitted RTF picks up Setup's page chrome and
#'   per-stat display keys.
#'
#' @return *`<character(1)>`.* The `path`, invisibly.
#'
#' @examples
#' # ---- Example 1: render demographics to RTF ----
#' #
#' # The full seam: build the ARD, then render it to a byte-deterministic RTF.
#' df <- data.frame(
#'   USUBJID = sprintf("S%02d", 1:6),
#'   TRT01P = c("A", "B", "A", "B", "A", "B"),
#'   AGE = c(30, 40, 50, 60, 55, 33),
#'   SEX = c("M", "F", "M", "F", "F", "M"),
#'   stringsAsFactors = FALSE
#' )
#' pq <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(df, pq)
#' con <- engine_open()
#' register_dataset(con, "ADSL", pq)
#' obj <- object(
#'   id = "t1", type = "summary", dataset = "ADSL",
#'   title = "Demographics and Baseline Characteristics",
#'   roles = list(
#'     role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
#'     role(slot = "summarize", items = list(
#'       data_item(name = "AGE", label = "Age (years)", role_type = "measure"),
#'       data_item(name = "SEX", label = "Sex", role_type = "category")
#'     ))
#'   )
#' )
#' out <- tempfile(fileext = ".rtf")
#' render_rtf(build_ard(con, obj), obj, out)
#' file.exists(out)
#' engine_close(con)
#'
#' @seealso [render_spec()] for the spec this emits; [render_display()] for the
#'   pure pivot underneath it; [build_ard()] for the ARD stage.
#' @export
render_rtf <- function(ard, object, path, theme = list()) {
  .check_rtf_path(path)
  spec <- render_spec(ard, object, theme)
  tabular::emit(spec, path, format = "rtf")
  invisible(path)
}

# ---- tabular wiring -------------------------------------------------------

#' Attach per-column specs: a plain stub label, decimal-aligned arm columns.
#' `labels` (from `.header_n_labels()`) overrides an arm's header text; an
#' arm absent from it keeps its level literal.
#' @noRd
.apply_cols <- function(
  spec,
  arms,
  labels = NULL,
  object = NULL,
  theme = list(),
  by_cols = NULL
) {
  arm_specs <- stats::setNames(
    lapply(arms, function(a) {
      lab <- labels[[a]] %||% a
      tabular::col_spec(label = lab, align = "decimal")
    }),
    arms
  )
  # The visible stub-column header: blank unless options$stub_label names
  # one (2026-07-04 -- e.g. "Parameter" / "System Organ Class").
  stub_lab <- if (is.null(object)) {
    ""
  } else {
    as.character(object@options$stub_label %||% "")[[1L]]
  }
  # `col_spec(group_skip)` defaults to NA, which tabular resolves to TRUE
  # under group_display = "header_row" -- so we only pass it explicitly when
  # the user turned it OFF via options$group_skip = FALSE.
  skip_off <- !is.null(object) && !.group_skip_opt(object, theme)
  group_col <- function(label) {
    args <- list(usage = "group", group_display = "header_row", label = label)
    if (skip_off) {
      args$group_skip <- FALSE
    }
    do.call(tabular::col_spec, args)
  }

  # Nested `by` (Capability 1): each `.byK` column is a header-row group column
  # labelled with its by-var label; they come first in cols() order, so
  # tabular nests them outermost-first (Parameter > Visit > ...).
  by_specs <- list()
  for (cn in names(by_cols)) {
    by_specs[[cn]] <- group_col(as.character(by_cols[[cn]]))
  }

  # Stub shapes:
  #   * SUMMARY -- (`group`, `stat_label`): `group` a header-row group column,
  #     `stat_label` the id leaf. Under an active `by` with >=2 items the
  #     variable `group` becomes the innermost band below the by columns.
  #   * BY single-measure -- (`stat_label`) only: the redundant variable
  #     `group` was dropped (O1); stat_label is the leaf under the by nesting.
  #   * OCCURRENCE -- (`label`) only. The SOC header row carries its own
  #     n(pct) cells, so keep the legacy single-column stub.
  frame_cols <- names(spec@data)
  stub_specs <- if ("group" %in% frame_cols) {
    list(
      group = group_col(""),
      stat_label = tabular::col_spec(usage = "id", label = stub_lab)
    )
  } else if ("stat_label" %in% frame_cols) {
    list(stat_label = tabular::col_spec(usage = "id", label = stub_lab))
  } else {
    list(label = tabular::col_spec(label = stub_lab))
  }
  do.call(tabular::cols, c(list(spec), by_specs, stub_specs, arm_specs))
}

# ---- layout options (the .LAYOUT_SCHEMA consumers) --------------------------

#' A forgiving scalar-choice layout option: the value when valid, else NULL
#' (the caller falls back to the schema default). A display option never
#' aborts a render -- the `.hier_sort_opt()` precedent. When `theme_path`
#' is set, a valid theme value acts as the study-level default.
#' @noRd
.choice_opt <- function(
  object,
  key,
  choices,
  theme = list(),
  theme_path = NULL
) {
  v <- resolve_option(object, theme, key, theme_path %||% "", NULL)
  if (is.null(v) || length(v) != 1L || is.na(v) || !v %in% choices) {
    return(NULL)
  }
  as.character(v)
}

#' A forgiving length-1 non-empty string option, else NULL.
#' @noRd
.chr1_opt <- function(object, key, theme = list(), theme_path = NULL) {
  v <- resolve_option(object, theme, key, theme_path %||% "", NULL)
  if (is.null(v) || length(v) != 1L || is.na(v) || !nzchar(v)) {
    return(NULL)
  }
  as.character(v)
}

#' The extra title lines from `options$titles`: a character vector with
#' blanks/NAs dropped, or NULL.
#' @noRd
.lines_opt <- function(object, key = "titles") {
  v <- object@options[[key]]
  if (is.null(v)) {
    return(NULL)
  }
  v <- as.character(v)
  v <- v[!is.na(v) & nzchar(v)]
  if (length(v) == 0L) NULL else v
}

#' Margins in inches, always length 4 (top/right/bottom/left -- the
#' 'tabular' `preset(margins =)` order). `options$margins` may be length 1
#' (all sides) or 4; theme `page.margins` acts as the study default;
#' anything else falls back to the 1in default.
#' @noRd
.margins_opt <- function(object, theme = list()) {
  raw <- resolve_option(object, theme, "margins", "page.margins", NULL)
  m <- suppressWarnings(as.numeric(raw))
  if (length(m) == 1L && !anyNA(m) && m >= 0) {
    return(rep(m, 4L))
  }
  if (length(m) == 4L && !anyNA(m) && all(m >= 0)) {
    return(m)
  }
  rep(1, 4L)
}

#' The font size option: a positive scalar (object override, else theme
#' `page.font_size`), else NULL.
#' @noRd
.font_size_opt <- function(object, theme = list()) {
  raw <- resolve_option(object, theme, "font_size", "page.font_size", NULL)
  v <- suppressWarnings(as.numeric(raw))
  if (length(v) != 1L || is.na(v) || v <= 0) {
    return(NULL)
  }
  v
}

# Engine-phase 'tabular' page-chrome tokens: these resolve AT RENDER TIME
# (Sys.time(), the calling script) and would break the byte-deterministic
# emit -- the golden gate. `{page}` / `{npages}` are backend-phase field
# codes and deterministic, so they pass through.
.BAND_FORBIDDEN_TOKENS <- c("{datetime}", "{program_path}", "{program}")

#' Normalize + validate a running-band option (`pagehead` / `pagefoot`):
#' a `list(left =, center =, right =)` of character vectors (one element
#' per band row). Returns NULL when unset/empty; ABORTS (this is the one
#' non-forgiving layout option) when a string carries a render-time token.
#' Object override wins; else theme `page.<key>`.
#' @noRd
.band_opt <- function(object, key, theme = list()) {
  b <- resolve_option(object, theme, key, paste0("page.", key), NULL)
  if (is.null(b) || !is.list(b)) {
    return(NULL)
  }
  b <- b[intersect(names(b), c("left", "center", "right"))]
  b <- lapply(b, function(v) {
    v <- as.character(v)
    v[is.na(v)] <- ""
    v
  })
  b <- b[vapply(b, function(v) any(nzchar(v)), logical(1))]
  if (length(b) == 0L) {
    return(NULL)
  }
  for (tok in .BAND_FORBIDDEN_TOKENS) {
    if (
      any(vapply(b, function(v) any(grepl(tok, v, fixed = TRUE)), logical(1)))
    ) {
      cli::cli_abort(
        c(
          "Non-deterministic token in {.arg {key}}.",
          "x" = "{.val {tok}} resolves at render time and would break the byte-deterministic emit.",
          "i" = "Stamp the literal value into the band text before rendering; only the page and npages tokens are backend-resolved and allowed."
        ),
        class = "arpillar_error_input",
        call = rlang::caller_env()
      )
    }
  }
  b
}

#' Attach the 'tabular' preset when any layout option departs from the
#' factory defaults (letter landscape, 1in margins, 10pt mono, content
#' width). With nothing set the spec is returned UNTOUCHED -- no preset
#' attached -- so a layout-free object renders byte-identically to the
#' pre-layout engine.
#' @noRd
.apply_preset <- function(spec, object, theme = list()) {
  knobs <- list()
  ori <- .choice_opt(
    object,
    "orientation",
    c("landscape", "portrait"),
    theme,
    "page.orientation"
  )
  if (!is.null(ori) && ori != "landscape") {
    knobs$orientation <- ori
  }
  paper <- .choice_opt(
    object,
    "paper",
    c("letter", "a4"),
    theme,
    "page.paper"
  )
  if (!is.null(paper) && paper != "letter") {
    knobs$paper_size <- paper
  }
  # Margins departs from default only when either object or theme sets it.
  margins_set <- !is.null(object@options$margins) ||
    !is.null(.theme_at(theme, "page.margins"))
  if (margins_set) {
    m <- .margins_opt(object, theme)
    if (!all(m == 1)) {
      knobs$margins <- m
    }
  }
  fam <- .choice_opt(
    object,
    "font_family",
    c("mono", "sans", "serif"),
    theme,
    "page.font_family"
  )
  if (!is.null(fam) && fam != "mono") {
    knobs$font_family <- fam
  }
  fs <- .font_size_opt(object, theme)
  if (!is.null(fs) && fs != 10) {
    knobs$font_size <- fs
  }
  wm <- .choice_opt(
    object,
    "width_mode",
    c("content", "window", "fixed"),
    theme,
    "page.width_mode"
  )
  if (!is.null(wm) && wm != "content") {
    knobs$width_mode <- wm
  }
  ph <- .band_opt(object, "pagehead", theme)
  if (!is.null(ph)) {
    knobs$pagehead <- ph
  }
  pf <- .band_opt(object, "pagefoot", theme)
  if (!is.null(pf)) {
    knobs$pagefoot <- pf
  }
  # `page_by`: the subgroup banner sits between title and body, so
  # tabular's default `title.below = 1` stacks with `subgroup.above = 1`
  # -> two blank lines between the title block and the banner. Collapse
  # `title.below` to 0; `subgroup.above = 1` still gives the single
  # separator the SAP calls for. No effect when `page_by` is off.
  if (!is.null(.page_by_opt(object))) {
    knobs$spacing <- list(title = c(below = 0L))
  }
  if (length(knobs) == 0L) {
    return(spec)
  }
  do.call(tabular::preset, c(list(spec), knobs))
}

# Paper dimensions in inches, portrait width x height.
.PAPER_IN <- list(letter = c(8.5, 11), a4 = c(8.27, 11.69))

#' The printable page width in inches under the object's layout options:
#' paper width for the chosen orientation less the left + right margins.
#' Defaults reproduce the historic letter-landscape constant (11 - 2 = 9.0).
#' @noRd
.printable_width_in <- function(object, theme = list()) {
  paper <- .choice_opt(
    object,
    "paper",
    c("letter", "a4"),
    theme,
    "page.paper"
  ) %||%
    "letter"
  ori <- .choice_opt(
    object,
    "orientation",
    c("landscape", "portrait"),
    theme,
    "page.orientation"
  ) %||%
    "landscape"
  m <- .margins_opt(object, theme)
  dims <- .PAPER_IN[[paper]]
  page_w <- if (identical(ori, "landscape")) dims[[2L]] else dims[[1L]]
  max(page_w - m[[2L]] - m[[4L]], 1)
}

#' Per-arm population Ns scanned from the ARD: the largest `stat_name ==
#' "N"` value each arm carries. Category denominators are the population N
#' (>= any measure's non-missing N), so the max is the population count.
#' `NA` for an arm with no N stat at all.
#' @noRd
.arm_big_ns <- function(d, arms) {
  vapply(
    arms,
    function(a) {
      hit <- .arm_rows(d, a) & d$stat_name == "N"
      vals <- vapply(d$stat[hit], function(x) .pull_stat(list(x)), numeric(1))
      vals <- vals[!is.na(vals)]
      if (length(vals) == 0L) NA_real_ else max(vals)
    },
    numeric(1)
  )
}

#' Partition the spec by the display frame's `.page` column when the
#' object carries `page_by`: one table page per level, a hard break
#' between levels, a banner line per page. Alignment is deliberately left
#' NA so each backend's default wins: RTF (and every paged backend) reads
#' NA as `"left"` (banner-anatomy default), and HTML falls back to the
#' `.tabular-subgroup td` CSS rule (`text-align: center`). `page_n =
#' "headers"` recomputes every arm's `(N=)` per page via
#' `subgroup(big_n =)`.
#' @noRd
.apply_subgroup <- function(spec, object, d, disp) {
  pb <- .page_by_opt(object)
  if (is.null(pb) || !".page" %in% names(disp)) {
    return(spec)
  }
  label <- .chr1_opt(object, "page_banner")
  label <- if (is.null(label)) {
    paste0(pb, ": {.page}")
  } else {
    # The user template names the page-by column ("Sex: {SEX}"); the
    # display frame carries it as `.page`.
    gsub(paste0("{", pb, "}"), "{.page}", label, fixed = TRUE)
  }
  big <- NULL
  mode <- .choice_opt(object, "page_n", c("off", "headers")) %||% "off"
  if (identical(mode, "headers")) {
    big <- .page_big_ns(
      d,
      setdiff(names(disp), c("label", "group", "stat_label", ".page"))
    )
  }
  # Route the user's `header_n` template to the per-subgroup (N=x) too.
  # A leading "\n" separates the (N=x) cell from the arm-name row on the
  # paged backends. When the user sets no template, omit the arg entirely
  # so `tabular::subgroup()`'s own `big_n_fmt` default ("\n(N={n})") stands.
  tpl <- .chr1_opt(object, "header_n")
  sg_args <- list(spec, by = ".page", label = label, big_n = big)
  if (!is.null(tpl)) {
    sg_args$big_n_fmt <- paste0("\n", tpl)
  }
  do.call(tabular::subgroup, sg_args)
}

#' Per-page, per-arm population Ns for `subgroup(big_n =)` (long shape:
#' page level x arm x N). An arm-page combination with no N stat gets 0.
#' @noRd
.page_big_ns <- function(d, arms) {
  pages <- .page_values(d)
  do.call(
    rbind,
    lapply(pages, function(p) {
      ns <- .arm_big_ns(.page_slice(d, p), arms)
      ns[is.na(ns)] <- 0
      data.frame(
        .page = p,
        arm = names(ns),
        n = as.integer(round(ns)),
        stringsAsFactors = FALSE
      )
    })
  )
}

#' Horizontal panels via `tabular::paginate()` when `options$panels > 1`.
#' @noRd
.apply_panels <- function(spec, object) {
  p <- suppressWarnings(as.integer(object@options$panels))
  if (length(p) != 1L || is.na(p) || p <= 1L) {
    return(spec)
  }
  tabular::paginate(spec, panels = p)
}

#' Attach the column header band(s): the user's `options$spans` bands when
#' any are valid, else NO band at all (2026-07-04: the historic implicit
#' "Treatment Group" band was a fabricated header the spec never asked
#' for -- a spanning header now exists only when `options$spans` says so).
#' A span names a band `label` and the arm `cols` it covers; unknown
#' columns are dropped forgivingly (a display option never aborts a
#' render), an uncovered arm simply renders bandless.
#' @noRd
.apply_spans <- function(spec, object, arms) {
  spans <- .spans_opt(object, arms)
  if (is.null(spans)) {
    return(spec)
  }
  args <- lapply(spans, `[[`, "cols")
  names(args) <- vapply(spans, `[[`, "", "label")
  do.call(tabular::headers, c(list(spec), args))
}

#' Normalized `options$spans`: a list of `list(label, cols)` records with
#' blank labels, empty column sets, and unknown columns dropped. NULL when
#' nothing valid remains (the caller falls back to the default band).
#' @noRd
.spans_opt <- function(object, arms) {
  sp <- object@options$spans
  if (!is.list(sp) || length(sp) == 0L) {
    return(NULL)
  }
  out <- lapply(sp, function(s) {
    if (!is.list(s)) {
      return(NULL)
    }
    lab <- as.character(s$label %||% "")[[1L]]
    cols <- intersect(as.character(unlist(s$cols)), arms)
    if (is.na(lab) || !nzchar(lab) || length(cols) == 0L) {
      return(NULL)
    }
    # tabular hard-errors on a band spanning NON-CONTIGUOUS columns (an
    # intruder arm between the leaves). A display option never aborts a
    # render: drop the band instead -- the fix is reordering the arms in
    # the treatment levels editor.
    idx <- sort(match(cols, arms))
    if (length(idx) > 1L && any(diff(idx) != 1L)) {
      return(NULL)
    }
    list(label = lab, cols = arms[idx])
  })
  out <- Filter(Negate(is.null), out)
  if (length(out) == 0L) NULL else out
}

#' The treatment/group item's `@levels` metadata (arm order / include /
#' display-as), or an empty list when the role is absent or multi-item.
#' @noRd
.arm_item_levels <- function(object) {
  r <- .find_role(object, c("treatment", "group"))
  if (is.null(r) || length(r@items) != 1L) {
    return(list())
  }
  r@items[[1L]]@levels
}

#' The display recode for one level value, or the value itself.
#' @noRd
.meta_display <- function(meta, v) {
  for (m in meta) {
    if (identical(as.character(m$value), v)) {
      dsp <- m$display
      if (!is.null(dsp) && length(dsp) == 1L && !is.na(dsp) && nzchar(dsp)) {
        return(as.character(dsp))
      }
      return(v)
    }
  }
  v
}

#' Apply arm `@levels` metadata to the observed arm set: declared order
#' leads, `include = FALSE` drops an arm, an arm never observed is NEVER
#' synthesized (no all-zero arm columns -- `expected` is a category-row
#' concept), and the pooled `"Total"` arm is always pinned last. Falls
#' back to the observed set whenever metadata would leave zero arms.
#' @noRd
.apply_arm_levels <- function(observed, meta) {
  vals <- observed
  if (length(meta) > 0L) {
    lv <- .resolve_levels(observed, meta)
    vals <- lv$values[lv$values %in% observed]
    if (length(vals) == 0L) {
      vals <- observed
    }
  }
  if ("Total" %in% vals) {
    vals <- c(setdiff(vals, "Total"), "Total")
  }
  vals
}

#' The STUDY-level arm decode from `theme$treatment$arms` (Setup > Treatment),
#' normalized to the `.arm_item_levels()` shape -- a list of
#' `list(value = <chr>, display = <label>)`. Only entries with BOTH a non-empty
#' value and a non-empty label survive (a blank is no recode). An empty theme
#' (or no decode) returns `list()`, so the arm-label leg stays byte-identical
#' when Setup carries no decode -- the golden-gate invariant.
#' @noRd
.theme_arm_decode <- function(theme = list()) {
  arms <- .theme_at(theme, "treatment.arms")
  if (!is.list(arms) || length(arms) == 0L) {
    return(list())
  }
  out <- lapply(arms, function(a) {
    val <- a$value %||% a$label
    lbl <- a$label
    if (!.usable(val) || !.usable(lbl)) {
      return(NULL)
    }
    list(value = as.character(val)[[1L]], display = as.character(lbl)[[1L]])
  })
  Filter(Negate(is.null), out)
}

#' Merge the PER-OUTPUT arm role levels (which WIN) over the study-level arm
#' decode (`theme$treatment$arms`). Each per-output entry keeps its own
#' `display`; a study entry supplies a `display` only for an arm value the
#' per-output meta does not already carry with a non-empty display, and a
#' study-only value is appended. The result feeds `.meta_display()`, so a
#' per-output blank display falls back to the study label, and neither present
#' leaves the raw arm value. An empty theme decode returns `role_meta`
#' verbatim -- the baseline is untouched.
#' @noRd
.merge_arm_display <- function(role_meta, theme) {
  decode <- .theme_arm_decode(theme)
  if (length(decode) == 0L) {
    return(role_meta)
  }
  has_display <- function(m) {
    d <- m$display
    !is.null(d) && length(d) == 1L && !is.na(d) && nzchar(d)
  }
  role_vals <- vapply(
    role_meta,
    function(m) as.character(m$value %||% "")[[1L]],
    ""
  )
  merged <- role_meta
  for (dm in decode) {
    i <- match(dm$value, role_vals)
    if (is.na(i)) {
      merged <- c(merged, list(dm))
    } else if (!has_display(role_meta[[i]])) {
      merged[[i]]$display <- dm$display
    }
  }
  merged
}

#' Arm header labels: the arm's display recode (treatment `@levels`
#' metadata) plus, under the `header_n` template ("(N={n})"), a second
#' label line with `{n}` substituted by the arm's population N. NULL when
#' neither is in play; an arm whose N is unknown keeps its single-line
#' label (forgiving).
#' @noRd
.header_n_labels <- function(d, object, arms, theme = list()) {
  # Per-output Roles levels WIN; the study-level Setup arm decode
  # (theme$treatment$arms) fills any arm the output does not relabel. Empty
  # theme -> role levels verbatim -> byte-identical baseline.
  meta <- .merge_arm_display(.arm_item_levels(object), theme)
  # `header_n` is the pooled second-line Big N in the column header, the
  # `(N={n})` template. Study-level (Setup > Summaries): `arm.header_n_format`
  # supplies the template and `arm.show_header_n` gates it, each overridable
  # per output. Empty theme + no options -> NULL (no N line), byte-identical
  # to the pre-theme leg. When `page_by` is on, `.apply_subgroup()` puts a
  # per-subgroup (N=x) row under each banner (the source of truth for that
  # page); a pooled second line here would double up (and mislead: the pooled
  # N is the MAX across subgroup levels, not either subgroup's own N). Skip
  # the template read in that case -- the arm-recode labels still resolve
  # from `meta`.
  # Show the pooled (N=x) second line when the study asks for it: an explicit
  # `show_header_n = FALSE` suppresses it; an explicit `show_header_n = TRUE` OR
  # an explicit `header_n_format` enables it; page_by skips it. The template
  # defaults to "(N={n})" so `show_header_n = yes` alone (no format committed)
  # still renders the N line. Empty theme -> no line, byte-identical to the
  # pre-theme leg.
  show_n <- resolve_option(
    object,
    theme,
    "show_header_n",
    "arm.show_header_n",
    NULL
  )
  # Nested `by` has the SAME pooled-N hazard as page_by: cards computes N per
  # (arm x by-cell), never an arm marginal, so any header (N=x) would be the
  # MAX across by-cells (misleading). The per-cell N lives in the body `n`
  # row instead (matching tabular's canonical "Values over Time" layout).
  by_active <- length(.by_items(object)) > 0L
  tpl <- if (isFALSE(show_n) || !is.null(.page_by_opt(object)) || by_active) {
    NULL
  } else {
    fmt <- .chr1_opt(object, "header_n", theme, "arm.header_n_format")
    if (isTRUE(show_n) || !is.null(fmt)) fmt %||% "(N={n})" else NULL
  }
  if (length(meta) == 0L && is.null(tpl)) {
    return(NULL)
  }
  ns <- if (is.null(tpl)) NULL else .arm_big_ns(d, arms)
  labs <- vapply(
    arms,
    function(a) {
      base <- .meta_display(meta, a)
      if (is.null(tpl) || is.na(ns[[a]])) {
        return(base)
      }
      paste0(
        base,
        "\n",
        gsub("{n}", formatC(ns[[a]], format = "d"), tpl, fixed = TRUE)
      )
    },
    character(1)
  )
  stats::setNames(labs, arms)
}

# RTF geometry for the default 'tabular' preset (letter landscape, 1in
# margins, 10pt mono): the printable width pinned columns must share, and
# the slack added over tabular's exact-fit autofit width. Autofit measures
# the decimal-padded cell -- and decimal padding is NBSP, never a legal
# break point -- so a viewer whose font metrics run a hair wider (Word
# substituting Courier New for the embedded mono face) has no choice but to
# emergency-break mid-cell. The slack absorbs that metric drift.
# `.RTF_PRINTABLE_IN` is the letter-landscape default; a geometry option
# (`orientation`/`paper`/`margins`) recomputes it via `.printable_width_in()`.
.RTF_PRINTABLE_IN <- 9.0
.RTF_WIDTH_SLACK_IN <- 0.05

#' Pin every visible column to an explicit width: 'tabular's own resolved
#' autofit width plus `.RTF_WIDTH_SLACK_IN`. Fresh `col_spec()`s are built
#' (label + align + width) rather than re-using the grid's resolved specs --
#' those carry resolved-only defaults `cols()` warns about on re-entry.
#' The slack shrinks to whatever the printable area has spare, down to
#' nothing: a table 'tabular' already had to shrink to the page wraps
#' either way, and tabular's own overflow warning has fired -- pinning must
#' not push it further past the page edge. MUST run after `.apply_preset()`:
#' `as_grid()` resolves autofit under the spec's preset, so pinning first
#' would measure the wrong font/size/page.
#' @noRd
.pin_col_widths <- function(spec, printable_in = .RTF_PRINTABLE_IN) {
  grid <- tabular::as_grid(spec)
  cols <- grid@metadata$cols
  widths <- vapply(
    cols,
    function(cs) {
      w <- cs@width
      if (length(w) != 1L || !is.numeric(w) || is.na(w)) NA_real_ else w
    },
    numeric(1)
  )
  # A subgroup partition column (`.page`) is auto-hidden at ENGINE time,
  # so the grid still lists it with a non-numeric width -- skip it (and
  # anything like it); only genuinely displayed columns get pinned.
  pin <- !is.na(widths) & widths > 0
  if (!any(pin)) {
    cli::cli_abort(
      c(
        "Internal: 'tabular' no longer resolves column widths to inches.",
        "i" = "The grid metadata contract moved; update .pin_col_widths()."
      ),
      class = "arpillar_error_internal"
    )
  }
  cols <- cols[pin]
  widths <- widths[pin]
  spare <- printable_in - sum(widths)
  widths <- widths + min(.RTF_WIDTH_SLACK_IN, max(0, spare / length(widths)))
  specs <- Map(
    function(cs, w) {
      # An unset align resolves to NA on the grid's col_spec; col_spec()
      # itself accepts NULL (engine default), never NA.
      align <- cs@align
      if (length(align) != 1L || is.na(align)) {
        align <- NULL
      }
      # Do NOT re-stamp @label. Under `subgroup(big_n=)` the merged grid's
      # cols carry the FIRST sub-grid's per-page suffix ("Placebo\n(N=53)"),
      # and writing that back on spec@cols would leak that page's Big N
      # into the outer column header -- duplicating the per-page `(N=x)`
      # row emitted below the subgroup banner. The engine's cols() merge
      # preserves the existing @label when the incoming one is unset
      # (col_spec.R: .prop_is_set), so omitting `label =` pins width and
      # align without touching the label.
      tabular::col_spec(align = align, width = w)
    },
    cols,
    widths
  )
  do.call(tabular::cols, c(list(spec), specs))
}

#' Title lines for the paper leg -- the same block the screen paints: the
#' editable TLF number line (`"<number_label> <number>"` from `options`,
#' when a number is set), the title (or `placeholder` when blank), and any
#' extra `options$titles` lines (the Appendix-I "Title 2 .. Title X"
#' continuation lines). Nothing else: the old promotion of the first
#' footnote into a "population subtitle" fabricated a title line the spec
#' never carried (audit finding 2026-07-04) -- a footnote renders as a
#' footnote only. `placeholder = NULL` drops a blank title instead -- the
#' figure leg's contract.
#' @noRd
.rtf_titles <- function(object, placeholder = "Summary Table") {
  number <- as.character(object@options$number %||% "")[[1L]]
  number_label <- as.character(object@options$number_label %||% "Table")[[1L]]
  lines <- character(0)
  if (!is.na(number) && nzchar(number)) {
    lines <- c(lines, paste(number_label, number))
  }
  if (nzchar(object@title)) {
    lines <- c(lines, object@title)
  } else if (!is.null(placeholder)) {
    lines <- c(lines, placeholder)
  }
  lines <- c(lines, .lines_opt(object, "titles"))
  if (length(lines) == 0L) {
    return(NULL)
  }
  lines
}

#' Footnote lines: the object's footnotes plus the verbatim
#' `options$source` line when the object carries one -- or NULL when there
#' is neither (2026-07-04: the old "Population: all subjects." default was
#' a fabricated line the spec never carried; no footnotes = no footer,
#' matching the figure leg). The engine never stamps a date itself; a
#' caller that wants a dated source line bakes it into `options$source`
#' before rendering.
#' @noRd
.rtf_footnotes <- function(object) {
  out <- c(as.character(object@footnotes), .rtf_source(object))
  if (length(out) == 0L) {
    return(NULL)
  }
  out
}

#' The verbatim source line from `options$source`, or none.
#' @noRd
.rtf_source <- function(object) {
  src <- as.character(object@options$source %||% "")[[1L]]
  if (!is.na(src) && nzchar(src)) src else character(0)
}

# ---- guards ---------------------------------------------------------------

#' Abort unless `path` is a single string ending in .rtf.
#' @noRd
.check_rtf_path <- function(path) {
  if (
    !is.character(path) || length(path) != 1L || anyNA(path) || !nzchar(path)
  ) {
    cli::cli_abort(
      c(
        "Cannot render RTF.",
        "x" = "{.arg path} must be a single non-empty string."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  if (tolower(tools::file_ext(path)) != "rtf") {
    cli::cli_abort(
      c(
        "Cannot render RTF.",
        "x" = "{.arg path} must end in {.val .rtf}; got {.val {path}}.",
        "i" = "This stage writes only the RTF backend."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  invisible(path)
}
