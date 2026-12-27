#' Run the app
#'
#' @description
#' Starts the app on this computer and opens it in the web browser. Test records are
#' evaluated locally.
#'
#' @param ... additional arguments for [shiny::runApp()], e.g. `port` or `launch.browser`
#'
#' @returns No return value, the app runs until it is stopped.
#'
#' @examplesIf interactive()
#' run_app()
#'
#' @export
run_app <- function(...) {
  arguments <- utils::modifyList(list("launch.browser" = TRUE), list(...))
  do.call(shiny::runApp, c(list(shiny::shinyApp(app_ui(), app_server)), arguments))
}
