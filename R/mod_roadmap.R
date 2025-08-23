#' roadmap UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_roadmap_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("roadmap_page")),
    shiny::uiOutput(ns("buddy"))
  )
}

#' roadmap Server Functions
#'
#' @param app_state_val App State.
#' @param user_id User ID.
#' @param job_roadmap Selected job for roadmap
#' @param mode local or s3
#'
#' @noRd
mod_roadmap_server <- function(id, app_state_val, user_id, job_roadmap, mode) {
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    roadmap_data <-
      reactive({
        shiny::req(job_roadmap(), mode())
        if (mode() == "local") {
          jsonlite::fromJSON(paste0("data/roadmaps/roadmap_Data_Scientist.json"))
        } else {
          roadmap <- paste0("roadmaps/roadmap_", job_roadmap(),".json")
          if (
            aws.s3::object_exists(roadmap, bucket = "careerai")
          ) {
            print("roadmap file found")
            roadmap_data <- fct_read_s3(roadmap)
          } else {
            print("roadmap not found")
            app_state_val("results")
          }
        }
      })

    shiny::observeEvent(input$back_to_results, {
      app_state_val("results")
    })

    output$roadmap_page <- shiny::renderUI({
      shiny::req(roadmap_data())
      roadmap <- roadmap_data()$roadmap
      shiny::tagList(
        shiny::div(
          style = "width: 80%; align-items: center; margin: auto; min-width: 65em",
          shiny::fluidRow(
            shiny::tags$br(),
            shiny::column(
              width = 12,
              shiny::actionButton(ns("back_to_results"), "Back to Results", class = "btn-primary", width = "10em", style = "color: white; background-color: darkred; border: white; height: 2.5em; margin: 1em;")
            ),
            shiny::tags$br(),
            shiny::div(
              style = "border: solid; border-radius: 3em; background: white; padding: 3em; margin: 2em",
              shiny::tags$h2(
                paste0(gsub("_"," ",job_roadmap()), " Roadmap!"),
                style = "font-weight: bold; padding: 10px; width: 80%; margin: auto; text-align: center;"
              ),
              shiny::tags$h5(
                "Your personalised roadmap to help you achieve your career goals.
                Each week is designed to help you learn new skills and practice them.
                Below you will find a detailed breakdown of each week as well as resources and information on certifications.",
                style = "width: 80%; margin: auto; text-align: center;"
              )
            ),
            shiny::tags$br(),
            shiny::tags$hr(),
            shiny::tags$br(),
            shiny::tags$h3("Certifications", style = "font-weight: bold; color: #2C3E50;"),
            shiny::tags$br(),
            bslib::page_fillable(
              bslib::layout_column_wrap(
                width = 1/3,
                lapply(1:nrow(roadmap_data()$certification), function(i) {
                  bslib::card(
                    style = "overflow-x: hidden; overflow-y: hidden; padding: 1em",
                    shiny::tags$h4(
                      roadmap_data()$certification[i, "title"]
                    ),
                    fluidRow(
                      column(
                        6,
                        shiny::tags$a(
                          href = roadmap_data()$certification[i, "link"],
                          shiny::icon("book", class = "fa-3x", style = "color:rgb(70, 64, 151)"),
                          target = "_blank"
                        )
                      ),
                      column(
                        6,
                        shiny::tags$h6("Provided by ", roadmap_data()$certification[i, "provider"], style = "margin-top: 0.8em")
                      )
                    )
                  )
                })
              )
            ),
            shiny::tags$br(),
            shiny::tags$hr(),
            shiny::tags$br(),
            shiny::tags$h3("Resources", style = "font-weight: bold; color: #2C3E50;"),
            shiny::tags$br(),
            bslib::page_fillable(
              bslib::layout_column_wrap(
                width = 1/3,
                lapply(1:nrow(roadmap_data()$resource), function(i) {
                  bslib::card(
                    style = "overflow-x: hidden; overflow-y: hidden; padding: 1em",
                    shiny::tags$h4(
                      roadmap_data()$resource[i, "title"]
                    ),
                    fluidRow(
                      column(
                        6,
                        shiny::tags$a(
                          href = roadmap_data()$resource[i, "link"],
                          shiny::icon("book", class = "fa-3x", style = "color:rgb(70, 64, 151)"),
                          target = "_blank"
                        )
                      ),
                      column(
                        6,
                        shiny::tags$h6("Provided by ", roadmap_data()$resource[i, "provider"], style = "margin-top: 0.8em")
                      )
                    )
                  )
                })
              )
            ),
            shiny::tags$br(),
            shiny::tags$hr(),
            shiny::tags$br(),
            shiny::tags$h2("Personalised Roadmap", style = "font-weight: bold; color: #2C3E50;"),
            shiny::tags$br(),
            bslib::page_fillable(
              bslib::layout_column_wrap(
                style = "overflow-x: hidden; overflow-y: hidden; padding: 0.5em",
                width = 1/3,
                lapply(seq_along(roadmap$week), function(i) {
                  bslib::card(
                    shiny::tags$h4(
                      paste0(
                        "Week ",
                        roadmap$week[[i]],
                        ": ",
                        roadmap$goal[[i]]
                      )
                    ),
                    shiny::hr(),
                    shiny::tags$h6("Topics:"),
                    shiny::tags$ul(lapply(
                      unlist(roadmap$topics[[i]]), shiny::tags$li
                    )),
                    shiny::tags$h6("Practice:"),
                    shiny::tags$ul(lapply(
                      unlist(roadmap$practice[[i]]), shiny::tags$li
                    ))
                  )
                })
              )
            )
          )
        )
      )
    })

    observe({
      shiny::req(roadmap_data())
      shinyjs::delay(
        10000,
        showModal(
          shiny::modalDialog(
            title = "Get a buddy!",
            paste0(
              "Hello again, would you like to join our buddy system and get in contact
            with another aspiring ", gsub("_", " ", job_roadmap()), ". Share your
            progress and help each other achieve a common goal!"
            ),
            footer = tagList(
              shiny::actionButton(ns("yes_buddy"), "Yes", class = "btn-primary btn-lg"),
              shiny::actionButton(ns("no_buddy"), "No", class = "btn-primary btn-lg")
            ),
            easyClose = TRUE
          )
        )
      )
    })
  })
}
