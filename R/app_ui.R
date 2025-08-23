#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
  shiny::tagList(
    shinyjs::useShinyjs(),  # Ensure shinyjs is initialized
    # Leave this function for adding external resources
    golem_add_external_resources(),
    # Your application UI logic
    shiny::fluidPage(
      # Apply a clean theme for a modern look
      theme = bslib::bs_theme(
        bootswatch = "minty",
        base_font = bslib::font_google("Roboto"),
        heading_font = bslib::font_google("Montserrat")
      ),
      # Link custom CSS
      shiny::tags$head(
        shiny::tags$link(rel = "stylesheet", type = "text/css", href = "www/custom.css"),
        shiny::tags$script(shiny::HTML(
          "Shiny.addCustomMessageHandler('scrollTop', function(message) {
        window.scrollTo({ top: 0, behavior: 'smooth' });});"
        )),
        shiny::tags$script(shiny::HTML(
          "Shiny.addCustomMessageHandler('showLoading', function(message) {
            document.getElementById('loading-screen').style.display = 'flex';
          });"
        )),
        shiny::tags$script(shiny::HTML(
          "Shiny.addCustomMessageHandler('hideLoading', function(message) {
            document.getElementById('loading-screen').style.display = 'none';
          });"
        ))
      ),
      # Loading screen
      shiny::div(
        id = "loading-screen",
        shiny::div(
          class = "spinner",
          shiny::icon("spinner", class = "fa-spin fa-1x")
        ),
        shiny::div(" Loading, please wait...", class = "h2", style = "padding-left: 20px; color: white")
      ),
      # Header Section
      mod_header_ui("header"),
      # Main Content Section
      uiOutput("main_content")
    )
  )
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )
  shiny::tags$head(
    favicon(),
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "AiCareerGolem"
    ),
    shiny::tags$link(rel = "stylesheet", type = "text/css", href = "www/custom.css")
    # Add here other external resources
    # for example, you can add shinyalert::useShinyalert()
  )
}
