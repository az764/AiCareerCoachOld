#' Header UI Module
#'
#' @param id Module ID
#' @return Shiny UI
#' @export
mod_header_ui <- function(id) {
  ns <- shiny::NS(id)
  tagList(
    shiny::uiOutput(ns("header_page"))
  )
}

#' Header Server Module
#'
#' @param id Module ID
#' @param input, output, session Shiny server parameters
#' @param app_state_val Application state
#' @param current_question_val Current question
#' @param user_id User ID
#'
#' @export
mod_header_server <- function(id, app_state_val, current_question_val, user_authenticated, user_id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observeEvent(input$login_btn, {
      app_state_val("login")
    })

    observeEvent(input$logout_btn, {
      user_authenticated(FALSE)
      app_state_val("login")
    })

    shiny::observeEvent(input$home_btn, {
      current_question_val(1)
      app_state_val("main")
    })

    output$header_page <- shiny::renderUI({
      shiny::div(
        style = "min-width: 58em",
        shiny::fluidRow(
          shiny::column(
            4,
            shiny::br(),
            # shiny::h1("CareerCoach.Club", style = "color: #2C3E50;")
            shiny::tags$image(src = "www/logo3.png", style = "width: 19em; display: inline; margin:auto; border-radius: 1em; margin-top: -2em")
          ),
          shiny::column(
            4,
            align = "center",
            shiny::actionButton(ns("donate"), "This app is completely free! Click here to support and donate  🎉", style = "width:21em; margin-bottom: 2em; background-color: rgb(70, 64, 151)" , class = "btn-primary btn-lg")
          ),
          shiny::column(
            4,
            align = "right",
            shiny::br(),
            shiny::uiOutput(ns("log_btn"), style = "display: inline-block"),
            shiny::uiOutput(ns("results_ui"), style = "display: inline-block"),
            shiny::actionButton(
              ns("home_btn"),
              "Home",
              class = "btn-primary btn-lg",
              style = "display: inline-block"
            )
          ),
          shiny::br(),
          shiny::hr(),
          shiny::br()
        )
      )
    })

    observeEvent(input$donate,{
      shinyjs::runjs("window.open('https://www.paypal.me/azizibb', '_blank')")
    })

    output$log_btn <- renderUI({

      if (!user_authenticated()) {
        shiny::actionButton(ns("login_btn"), "Login", class = "btn-primary btn-lg")
      } else {
        shiny::actionButton(ns("logout_btn"), "Logout", class = "btn-primary btn-lg")
      }
    })

    output$results_ui <- renderUI({

      if (
        user_authenticated() &
        aws.s3::object_exists(paste0("results/results_", user_id(), ".json"), bucket = "careerai")
      ) {
        shiny::actionButton(ns("results_btn"), "Results", class = "btn-primary btn-lg")
      }
    })

    observeEvent(input$results_btn, {
      app_state_val("results")
    })

  })
}
