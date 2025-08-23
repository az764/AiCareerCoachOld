#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {
  ns <- session$ns

  app_state_val <- shiny::reactiveVal("main")
  current_question_val <- shiny::reactiveVal(1)
  mode <- shiny::reactiveVal("s3")
  session$sendCustomMessage(type = "hideLoading", message = list())

  user_data_val <- shiny::reactiveVal()

  observe({
    shiny::req(user_data_val)
    if(mode() != "local") {
      users <- fct_read_s3("other/users.json")
      user_data_val(users)
    } else {
      user_data_val(read.csv("data/users.csv"))
    }
  })

  user_authenticated <- shiny::reactiveVal(FALSE)
  user_id <- shiny::reactiveVal()
  job_roadmap <- shiny::reactiveVal()

  # Call server functions
  mod_header_server("header", app_state_val, current_question_val, user_authenticated, user_id)
  mod_homepage_server("homepage_page", app_state_val, user_authenticated)
  mod_questions_server("questions", current_question_val, app_state_val, user_id, mode)
  mod_results_server("results", app_state_val, user_id, job_roadmap, mode)
  mod_roadmap_server("roadmap_page", app_state_val, user_id, job_roadmap, mode)
  mod_login_server("login", user_data_val, app_state_val, user_authenticated, user_id)

  output$main_content <- shiny::renderUI({
    shiny::req(app_state_val())
    if (app_state_val() == "main") {
      mod_homepage_ui("homepage_page")
    } else if (app_state_val() == "questions") {
      mod_questions_ui("questions")
    } else if (app_state_val() == "results") {
      mod_results_ui("results")
    } else if (app_state_val() == "roadmap") {
      mod_roadmap_ui("roadmap_page")
    } else if (app_state_val() == "login") {
      mod_login_ui("login")
    }
  })

}
