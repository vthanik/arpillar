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
  orientation  = "landscape",           # portrait | landscape
  paper        = "letter",              # letter | a4
  margins      = c(1, 1, 1, 1),         # top, right, bottom, left (in)
  font_family  = "mono",                # mono | sans | serif
  font_size    = 10L,
  width_mode   = "content",             # content | window | fixed
  pagehead     = list(),
  pagefoot     = list()
)

.SPEC_ARM <- list(
  label             = "Treatment",
  show_header_n     = TRUE,
  header_n_format   = "(N={n})"
)
# Estimand (`arm_mode`) is a PER-OUTPUT setting (`options$arm_mode`), not a
# study-level toggle -- safety outputs use actual treatment, efficacy planned,
# and each output picks. Generators seed the natural default (occurrence ->
# actual; every other generator -> planned).

.SPEC_LAYOUT <- list(
  header_n     = TRUE,
  group_skip   = TRUE
)

.SPEC_STYLING <- list(
  palette   = "Set2",
  ci_level  = 0.95
)

.SPEC_DECIMALS <- list(
  # Base precision -- current render leg reads this via `.decimals_opt`.
  d         = 1L,
  # Per-stat absolute dp counts per Global TFL Requirements (T-103):
  #   Min / Max = raw data precision (integer default = 0)
  #   Mean / Median / Q1 / Q3 / IQR / Geomean = base + 1
  #   SD / SE = base + 2
  #   N = 0 (integer count); % = 1 (T-101)
  n         = 0L,
  pct       = 1L,
  mean      = 1L,
  sd        = 2L,
  median    = 1L,
  min       = 0L,
  max       = 0L
)

.SPEC_SUMMARIES <- list(
  continuous     = list(),
  categorical    = list()
)

.SPEC_POPULATIONS <- list(
  default_population = NULL,
  library            = list()
)

.SPEC_STUDY <- list(
  sponsor    = "",
  protocol   = "",
  study_id   = "",
  indication = "",
  data_date  = "",
  status     = "draft",
  adam_dir   = "",
  sdtm_dir   = ""
)

.SPEC_THEME <- list(
  study        = .SPEC_STUDY,
  populations  = .SPEC_POPULATIONS,
  page         = .SPEC_PAGE,
  arm          = .SPEC_ARM,
  layout       = .SPEC_LAYOUT,
  styling      = .SPEC_STYLING,
  decimals     = .SPEC_DECIMALS,
  summaries    = .SPEC_SUMMARIES
)

#' Validate a theme list against `.SPEC_THEME`.
#'
#' Rejects unknown top-level blocks and unknown per-block keys with a
#' did-you-mean list; missing keys are allowed (they fall through to the
#' engine default via `resolve_option()`).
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
  unknown <- setdiff(names(theme), c(names(.SPEC_THEME), "_meta"))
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
    unk <- setdiff(names(v), names(.SPEC_THEME[[block]]))
    if (length(unk)) {
      cli::cli_abort(
        c(
          "Unknown {.field {block}} key{?s}: {.val {unk}}.",
          "i" = "Valid: {.val {names(.SPEC_THEME[[block]])}}."
        ),
        class = "arpillar_error_input",
        call = call
      )
    }
  }
  invisible(NULL)
}
