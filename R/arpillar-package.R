#' @keywords internal
#' @importFrom rlang %||%
"_PACKAGE"

.onLoad <- function(libname, pkgname) {
  # S7 method dispatch (print/format/as.*) only registers in an installed
  # package, never under devtools::load_all(). Register on load.
  S7::methods_register()
}
