#' questions UI Function
#'
#' @description A shiny Module.
#' @param id,input,output,session Internal parameters for {shiny}.
#' @noRd
#' @importFrom shiny NS tagList
mod_questions_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("questions_page"))
}

#' Homepage Server Module
#'
#' @param id Module ID
#' @param input, output, session Shiny server parameters
#' @param current_question_val Reactive value for the current question
#' @param app_state_val Reactive value for the current app state
#' @param user_id User ID
#' @param mode Mode
#' @export
mod_questions_server <- function(id, current_question_val, app_state_val, user_id, mode){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    questions <- list(
      list(id = "role", question = "What is your current role?"),
      list(id = "location", question = "Where are you based?"),
      list(id = "education", question = "What is your highest level of education?"),
      list(id = "salary", question = "What is your current salary range?"),
      list(id = "seniority", question = "What is your seniority level?"),
      list(id = "career_change", question = "Are you looking for a complete career change?"),
      list(id = "cv", question = "Additional information:")
    )

    shiny::observeEvent(input$next_btn, {
      current_val <- isolate(current_question_val())
      if (current_val < length(questions)) {
        current_question_val(current_val + 1)
      } else {
        # Validate CV input
        if (active_question()$id == "cv") {
          if (input$cv_input_method == "text" && input$cv_text == "") {
            shiny::showNotification("Please enter your technical skill information in the text box", type = "error")
            return()
          }
          if (input$cv_input_method == "file" && is.null(input$resume_upload)) {
            shiny::showNotification("Please upload your skill document", type = "error")
            return()
          }
        }

        answers <- list(
          role = input$role,
          location = input$location,
          education = input$education,
          salary = input$salary,
          seniority = input$seniority,
          cv = if (input$cv_input_method == "text") input$cv_text else input$resume_upload,
          career_change = input$career_change
        )
        session$sendCustomMessage(type = "showLoading", message = list())
        fct_get_results(answers, user_id)
        app_state_val("results")
        mode("refresh")
      }
    })

    shiny::observeEvent(input$prev_btn, {
      current_val <- isolate(current_question_val())
      if (current_val > 1) {
        current_question_val(current_val - 1)
      } else {
        app_state_val("main")
      }
    })

    # Handle CV input method changes
    shiny::observeEvent(input$cv_input_method, {
      if (input$cv_input_method == "text") {
        shinyjs::show("cv_text_container")
        shinyjs::hide("cv_file_container")
      } else {
        shinyjs::hide("cv_text_container")
        shinyjs::show("cv_file_container")
      }
    })

    shiny::observeEvent(input$process_resume_btn, {
      #req(input$resume_upload)
      session$sendCustomMessage(type = "showLoading", message = list())
      app_state_val("results")
    })

    active_question <- shiny::reactive({
      questions[[current_question_val()]]
    })

    output$questions_page <- shiny::renderUI({
      shiny::req(active_question())
      shiny::tagList(
        shiny::tags$br(),
        shiny::fluidRow(
          shiny::column(
            6,
            style = "margin: auto; width: 60%; align-items: center;",
            align="center",
            bslib::card(
              bslib::card_header(
                shiny::tags$h2("Questions", style = "display: inline"),
                style = "width: 100%; display: inline",
                shiny::icon(
                  "circle-info",
                  class = "fa-2x",
                  style = "color:rgb(134, 134, 134); display: inline; margin-left: 0.8em;"
                ),
              ),
              shiny::tags$br(),
              style = "align-items: center; width: 90%; overflow: visible;",
              class = "form-group shiny-input-container",
              if (active_question()$id == "cv") {
                shiny::tagList(
                  shiny::div(
                    shiny::tags$h3(active_question()$question),
                    shiny::tags$br(),
                    shiny::radioButtons(
                      ns("cv_input_method"),
                      label = NULL,
                      inline = TRUE,
                      choices = c(
                        "Write in text box" = "text",
                        "Upload document" = "file"
                      ),
                      selected = "text"
                    )
                  ),
                  shiny::div(
                    id = ns("cv_text_container"),
                    shiny::textAreaInput(
                      ns("cv_text"),
                      label = NULL,
                      placeholder = "Enter your technical skills, certifications and any other relevant information...",
                      rows = 5,
                      width = "100%"
                    )
                  ),
                  shiny::div(
                    id = ns("cv_file_container"),
                    style = "display: none;",
                    shiny::fileInput(ns("resume_upload"), label = NULL)
                  )
                )
              } else if (active_question()$id == "seniority"){
                shiny::tagList(
                  shiny::div(
                    style = "padding: 0.5em",
                    shiny::selectInput(
                      ns("seniority"),
                      width = "100%",
                      shiny::tags$h3(active_question()$question),
                      choices = c("Entry Level", "Mid Level", "Senior Level")
                    )
                  )
                )
              } else if (active_question()$id == "education") {
                shiny::tagList(
                  shiny::div(
                    style = "padding: 0.5em",
                    shiny::selectInput(
                      ns("education"),
                      width = "100%",
                      shiny::tags$h3(active_question()$question),
                      choices = c(
                        "High School",
                        "Associate's Degree",
                        "Bachelor's Degree",
                        "Master's Degree",
                        "PhD",
                        "Other"
                      )
                    )
                  )
                )
              } else if (active_question()$id == "salary") {
                shiny::tagList(
                  shiny::div(
                    style = "padding: 0.5em; position: relative",
                    shiny::div(
                      style = "position: relative; z-index: 9999;",
                      shiny::selectInput(
                        ns("salary"),
                        width = "100%",
                        shiny::tags$h3(active_question()$question),
                        choices = c(
                          "Under $40,000",
                          "$40,000 - $60,000",
                          "$60,000 - $80,000",
                          "$80,000 - $120,000",
                          "$120,000 - $150,000",
                          "$150,000 - $200,000",
                          "Over $200,000"
                        )
                      )
                    )
                  )
                )
              } else if (active_question()$id == "career_change") {
                shiny::tagList(
                  shiny::div(
                    style = "padding: 0.5em",
                    shiny::tags$h3(active_question()$question),
                    shiny::radioButtons(
                      ns("career_change"),
                      label = "",
                      inline = TRUE,
                      choices = c("No", "Yes"),
                      width = "100%"
                    )
                  )
                )
              } else {
                shiny::textInput(
                  ns(active_question()$id),
                  shiny::tags$h3(active_question()$question),
                  width = "100%"
                )
              },
              shiny::fluidRow(
                shiny::column(6, align = "right", shiny::actionButton(ns("prev_btn"), "Previous", class = "btn-primary btn-lg")),
                shiny::column(6, align = "left", shiny::actionButton(ns("next_btn"), "Next", class = "btn-primary btn-lg"))
              ),
              shiny::tags$br(),
              shiny::tags$br()
            )
          )
        )
      )
    })
  })
}
