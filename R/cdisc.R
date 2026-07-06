# Hardcoded CDISC semantic column defaults. Same in every ADaM-compliant
# study; overriding is per-output (options$parameter_var = "PARAMCDX"),
# never study-wide. No theme dependency, no Setup exposure.

.CDISC_DEFAULTS <- list(
  subject_id     = "USUBJID",
  parameter_var  = "PARAMCD",
  aval           = "AVAL",
  avisit         = "AVISIT",
  ae_soc         = "AESOC",
  ae_pt          = "AEDECOD",
  cnsr           = "CNSR",
  trtemfl        = "TRTEMFL"
)

#' The hardcoded CDISC column name for a semantic role.
#' @noRd
.cdisc <- function(name) {
  v <- .CDISC_DEFAULTS[[name]]
  if (is.null(v)) {
    cli::cli_abort(
      c(
        "Unknown CDISC semantic {.val {name}}.",
        "i" = "Valid: {.val {names(.CDISC_DEFAULTS)}}."
      ),
      class = "arpillar_error_input",
      call = rlang::caller_env()
    )
  }
  v
}
