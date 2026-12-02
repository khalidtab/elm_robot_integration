#' Open the Shiny sample picker
#'
#' Needs the `shiny` and `DT` packages. Uses the same settings as
#' [bridge_config()] (environment variables).
#' @param ... Passed to [shiny::runApp()].
#' @export
run_picker <- function(...) {
  for (p in c("shiny", "DT")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Install the '", p, "' package first.", call. = FALSE)
  }
  shiny::runApp(system.file("shiny", package = "elmflex"), ...)
}
