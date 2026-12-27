# Web app for the R package sdarr, https://github.com/soylentOrange/sdarr
# This file starts the app in the web browser. The files in the folder R are loaded
# automatically. Use run_app() when the app is installed as an R package.
library(shiny)
library(bslib)
library(ggplot2)

# shinylive adds sdarr as a library in a folder of the same name. This folder would be
# mistaken for the package, so search inside of it first.
sdarr_library <- "/shinylive/webr/packages/sdarr"
if (dir.exists(file.path(sdarr_library, "sdarr"))) {
  .libPaths(c(sdarr_library, .libPaths()))
}
library(sdarr)

shinyApp(app_ui(), app_server)
