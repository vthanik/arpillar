# Schema-specs for the theme list (`report@theme`). Each spec names the
# accepted keys and their expected shape at that theme block. Setup UI reads
# these to know what to expose; `.validate_theme()` rejects unknown keys with
# a did-you-mean hint. Values here are DOCUMENTATION-only -- the render leg
# reads through `resolve_option()`, which returns the engine default when a
# key is absent. Empty theme -> engine default at every site; byte-golden
# preserved.

# ponytail: spec values are placeholders; render defaults live at the call
# site (that's what preserves the byte-golden). Do not add active defaults
# here without extending test-golden_strip.R.

.SPEC_PAGE <- list(
  orientation = "landscape", # portrait | landscape
  paper = "letter", # letter | a4
  margins = c(1, 1, 1, 1), # top, right, bottom, left (in)
  font_family = "mono", # mono | sans | serif
  font_size = 10L,
  width_mode = "content", # content | window | fixed
  pagehead = list(),
  pagefoot = list()
)

.SPEC_ARM <- list(
  label = "Treatment",
  show_header_n = TRUE,
  header_n_format = "(N={n})"
)
# Estimand is PER-OUTPUT, resolved by `.estimand_mode()`: the per-output
# `options$arm_mode` toggle ("actual"/"planned") wins; else the bound analysis
# set's `basis` (`theme$populations[[id]]$basis`, seeded at Setup -- safety ->
# actual, efficacy -> planned); else the generator convention (occurrence ->
# actual, every other -> planned). There is no study-level estimand toggle.

.SPEC_LAYOUT <- list(
  header_n = TRUE,
  group_skip = TRUE
)

.SPEC_STYLING <- list(
  palette = "Set2",
  ci_level = 0.95
)

.SPEC_DECIMALS <- list(
  # Base precision -- current render leg reads this via `.decimals_opt`.
  d = 1L,
  # Per-stat absolute dp counts per Global TFL Requirements (T-103):
  #   Min / Max = raw data precision (integer default = 0)
  #   Mean / Median / Q1 / Q3 / IQR / Geomean = base + 1
  #   SD / SE = base + 2
  #   N = 0 (integer count); % = 1 (T-101)
  n = 0L,
  pct = 1L,
  mean = 1L,
  sd = 2L,
  median = 1L,
  min = 0L,
  max = 0L
)

.SPEC_SUMMARIES <- list(
  continuous = list(),
  categorical = list()
)

# Per-variable / per-parameter decimal rules -- a free-shaped register the
# arframe Setup "decimals by variable" table writes (each entry a rule
# `list(names, dp, by)`). Free-shaped like `populations`/`footnotes`: the
# validator accepts any shape and the downstream consumer owns it.
.SPEC_DECIMALS_BY <- list()

# Populations block is a free-shaped named list -- each name is a
# user-defined pop id, each value a `list(label, dataset, filter)`. The
# validator treats an empty-named spec as "accept any keys" so downstream
# consumers own the shape check. `default_population` is a TOP-level
# scalar (see whitelist in `.validate_theme`) so arframe can move it
# without hunting for a sub-path.
.SPEC_POPULATIONS <- list()

.SPEC_STUDY <- list(
  sponsor = "",
  protocol = "",
  study = "", # Setup: free-form study title
  study_id = "",
  indication = "",
  data_date = "",
  status = "draft",
  adam_dir = "",
  sdtm_dir = ""
)

# arframe writes ADaM/SDTM/subject-id/pop hooks here (not on `study`). Both
# locations are valid; consumers descend whichever the caller populated.
.SPEC_DATA <- list(
  adam_dir = "",
  sdtm_dir = "",
  pop_dataset = "ADSL",
  subject_id = "USUBJID",
  pop_treatment_var = "TRT01P"
)

# Treatment: `trtvar` / `trtvarn` name the analysis-treatment column pair,
# and `arms` is an ordered list of `list(level_n = <int>, label = <chr>)`
# rows -- the arframe Setup Treatment section writes here. This mirrors the
# treatment-setup metadata a SAS TFL pipeline keeps in a study setup file:
# the treatment-variable name, its format, and the ordered arm labels.
.SPEC_TREATMENT <- list(
  trtvar = "TRT01P",
  trtvarn = "TRT01PN",
  arms = list()
)

.SPEC_PATHS <- list(
  programs_dir = "programs",
  output_rtf_dir = "output",
  datasets_dir = "data",
  logs_dir = "logs"
)

.SPEC_PREFERENCES <- list(
  numbering_scheme = "ich",
  sponsor_style = "default"
)

# Footnote register: a keyword -> text lookup. A footnote entry starting
# with `@KEY` on any output is expanded to the registered text at render
# time; unregistered `@KEY` passes through as a literal (never silently
# dropped). Mirrors a study footnote register (the keyword -> text
# lookup a SAS TFL QC workbook keeps on its footnote sheet).
.SPEC_FOOTNOTES <- list()

.SPEC_THEME <- list(
  study = .SPEC_STUDY,
  data = .SPEC_DATA,
  treatment = .SPEC_TREATMENT,
  populations = .SPEC_POPULATIONS,
  page = .SPEC_PAGE,
  arm = .SPEC_ARM,
  layout = .SPEC_LAYOUT,
  styling = .SPEC_STYLING,
  decimals = .SPEC_DECIMALS,
  decimals_by = .SPEC_DECIMALS_BY,
  summaries = .SPEC_SUMMARIES,
  paths = .SPEC_PATHS,
  preferences = .SPEC_PREFERENCES,
  footnotes = .SPEC_FOOTNOTES
)

# Top-level scalar keys accepted alongside the named blocks. `_meta` is
# arpillar's own audit-trail slot; `default_population` is a Setup
# selector that reads from `theme$populations`.
.THEME_TOP_SCALARS <- c("_meta", "default_population")

#' Validate a theme list against `.SPEC_THEME`.
#'
#' Rejects unknown top-level blocks and unknown per-block keys with a
#' did-you-mean list; missing keys are allowed (they fall through to the
#' engine default via `resolve_option()`). A spec block whose named-list
#' is empty (`list()`) is treated as free-shaped -- accepts any keys,
#' leaves the shape check to downstream consumers (e.g. `populations`,
#' `footnotes` are user-keyed registers).
#'
#' @noRd
.validate_theme <- function(theme, call = rlang::caller_env()) {
  if (is.null(theme)) {
    return(invisible(NULL))
  }
  if (!is.list(theme)) {
    cli::cli_abort(
      "{.arg theme} must be a list.",
      class = "arpillar_error_input",
      call = call
    )
  }
  unknown <- setdiff(names(theme), c(names(.SPEC_THEME), .THEME_TOP_SCALARS))
  if (length(unknown)) {
    cli::cli_abort(
      c(
        "Unknown theme block{?s}: {.val {unknown}}.",
        "i" = "Valid: {.val {names(.SPEC_THEME)}}."
      ),
      class = "arpillar_error_input",
      call = call
    )
  }
  for (block in intersect(names(.SPEC_THEME), names(theme))) {
    v <- theme[[block]]
    if (!is.list(v)) {
      next
    }
    spec_names <- names(.SPEC_THEME[[block]])
    if (length(spec_names) == 0L) {
      # Free-shaped register (populations, footnotes) -- shape is owned
      # by the downstream consumer, not this spec.
      next
    }
    unk <- setdiff(names(v), spec_names)
    if (length(unk)) {
      cli::cli_abort(
        c(
          "Unknown {.field {block}} key{?s}: {.val {unk}}.",
          "i" = "Valid: {.val {spec_names}}."
        ),
        class = "arpillar_error_input",
        call = call
      )
    }
  }
  invisible(NULL)
}
