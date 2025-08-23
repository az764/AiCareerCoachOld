#' results UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_results_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("results_output_ui"))
  )
}

#' results Server Functions
#'
#' @param id Module ID
#' @param input, output, session Shiny server parameters
#' @param app_state_val App state
#' @param user_id User ID
#' @param job_roadmap Selected job roadmap
#' @param mode local or S3 mode
#'
#' @export
mod_results_server <- function(id, app_state_val, user_id, job_roadmap, mode) {
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    results_output <-
      shiny::reactive({
        shiny::req(mode())
        if (mode() == "local") {
          query_output <- jsonlite::read_json("data/results_0.json", simplifyVector = T)
          skills <- query_output$general
          query_output <- as.data.frame(query_output$jobs)
          list("query_output" = query_output, "skills" = skills)
        } else {
          if (
            aws.s3::object_exists(paste0("results/results_", user_id(), ".json"), bucket = "careerai")
          ) {
            #query_output <- jsonlite::fromJSON(paste0("data/results_", user_id(), ".json"))
            query_output <- fct_read_s3(paste0("results/results_", user_id(), ".json"))
            skills <- query_output$general
            query_output <- as.data.frame(query_output$jobs)
            list("query_output" = query_output, "skills" = skills)
          }
        }
      })


    observe({
      shiny::req(results_output())
      results_output <- results_output()$query_output
      lapply(1:nrow(results_output), function(job) {
        observeEvent(input[[paste0("roadmap_", gsub(" ", "_", results_output$title[job]))]], {
          session$sendCustomMessage(type = "scrollToTop", message = list())
          session$sendCustomMessage(type = "showLoading", message = list())
          roadmap <- gsub(" ", "_", results_output$title[job])
          fct_get_roadmap(roadmap)
          job_roadmap(roadmap)
          app_state_val("roadmap")
          mode("refresh_roadmap")
          session$sendCustomMessage(type = "hideLoading", message = list())
        })
      })
    })

    output$results_output_ui <- shiny::renderUI({
      shiny::req(results_output())
      query_output <- results_output()$query_output
      skills <- results_output()$skills

      shiny::tagList(
        shiny::tags$br(),
        shiny::div(
          style = "width: 80%; margin: auto; align-items:center; min-width: 65em",
          shiny::fluidRow(
            shiny::column(
              8,
              style = "padding: 20px;",
              shiny::tags$h2("Your Career Recommendations!", style = "font-weight: bold; padding: 20px; margin: auto; text-align: center;"),
              shiny::tags$h5(
                "Based on your CV and information provided, here are some potential career paths for you. The skill match percentage is based on your transferable skills. Scroll to see more details on each job.",
                style = "width: 70%; margin: auto; text-align: center; padding:.5em"
              ),
              style = "border: solid; border-radius: 3em; background: white; margin-bottom: 1em"
            ),
            shiny::column(
              4,
              bslib::card(
                style = "margin: 1.5em",
                column(
                  12,
                  style = "text-align-last: center; padding: 0.9em",
                  shiny::icon("user-tie", class = "fa-3x", style = "color:grey; display: inline; text-align: center; margin: auto"),
                  shiny::tags$h5("Your Skill Profile", style = "text-align:center; font-weight: bold; color: #2C3E50; display: inline; padding-left: 1em; margin: auto; min-width: 20em"),
                ),
                shiny::column(
                  12,
                  shiny::tags$h6(
                    style = "display: inline-block; text-wrap: wrap; overflow-x: hidden; padding-left: 2em",
                    lapply(skills$soft_skills, function(skill) {
                      shiny::tags$li(skill, style = "overflow-x: hidden")
                    }),
                    lapply(skills$technical_skills, function(skill) {
                      shiny::tags$li(skill, style = "overflow-x: hidden")
                    })
                  )
                )
              )
            )
          ),
          shiny::tags$hr(),
          shiny::tags$br(),
          shiny::tags$h2("Skill Match Results", style = "font-weight: bold;"),
          shiny::tags$br(),
          bslib::page_fillable(
            bslib::layout_column_wrap(
              width = 1/3,
              lapply(c(1:nrow(query_output)), function(job) {
                bslib::card(
                  height = "11.5em",
                  style = "padding: 10px; overflow-x: hidden; overflow-y: hidden;",
                  shiny::tags$div(
                    style = "overflow-x: hidden; overflow-y: hidden;",
                    class = "job-result",
                    shiny::tags$h5(query_output$title[job], style = "font-weight: bold; position: absolute;"),
                    shiny::tags$br(),

                    # shiny::column(
                    #   3,
                    #   shiny::icon(query_output$icon[job], class = "fa-3x", style = "color:rgb(70, 64, 151); margin-top: 0.8em;")
                    # ),
                    # shiny::column(
                    #   9,
                    #   shiny::div(
                    #     shiny::tags$p(
                    #       shiny::tags$h3(query_output$percentage_match[job], style = "text-align: end; margin-top: 1.1em"),
                    #       shiny::tags$h6("Skill Match", style = "text-align: end; font-style: italic;")
                    #     )
                    #   )
                    # )
                    shiny::fluidRow(
                      style = "overflow-y: hidden",
                      shiny::column(
                        4,
                        shiny::icon(query_output$icon[job], class = "fa-3x", style = "overflow-y: hidden; color:rgb(70, 64, 151); margin-top: 0.8em;")
                      ),
                      shiny::column(
                        8,
                        style = "overflow-y: hidden;",
                        shiny::tags$p(
                          shiny::tags$h3(query_output$percentage_match[job], style = "overflow-y: hidden; text-align: end; margin-top: 1.1em"),
                          shiny::tags$h6("Skill Match", style = "text-align: end; font-style: italic; overflow-y: hidden")
                        )
                      )
                    ),
                  )
                )
              })
            )
          ),
          shiny::tags$hr(),
          shiny::tags$br(),
          shiny::tags$h2("Career Details", style = "font-weight: bold"),
          shiny::tags$br(),
          shiny::tagList(
            bslib::page_fillable(
              bslib::layout_column_wrap(
                width = 1,
                lapply(c(1:nrow(query_output)), function(job) {
                  bslib::card(
                    class = "job-result",
                    shiny::tags$div(
                      class = "job-result",
                      style = "padding: 1.5em; overflow-x: hidden; overflow-y: hidden;",
                      shiny::fluidRow(
                        shiny::column(
                          12,
                          shiny::tags$h3(query_output$title[job], style = "font-weight: bold; display: inline;"),
                          shiny::icon(query_output$icon[job], class = "fa-2x", style = "color:rgb(70, 64, 151);  display: inline; margin-left: 0.4em;"),
                        )
                      ),
                      shiny::tags$br(),
                      shiny::tags$p(
                        shiny::tags$h4("Job Summary", style = "display: inline;"),
                        shiny::icon("info-circle", class = "fa-2x", style =  "color:rgb(138, 138, 138); display: inline; margin-left: 0.4em;"),
                      ),
                      shiny::column(
                        11,
                        query_output$summary[job]
                      ),
                      shiny::tags$br(),
                      shiny::fluidRow(
                        shiny::column(
                          4,
                          style = "display: inline",
                          shiny::tags$h4("Skills You Have", style = "display: inline;"),
                          shiny::icon("check", class = "fa-2x", style =  "color: green; display: inline; margin-left: 0.4em;"),
                          shiny::tags$br(),
                          shiny::tags$br(),
                          shiny::tags$ul(lapply(
                            unlist(query_output$skills_you_have[job]), shiny::tags$li
                          ))
                        ),
                        shiny::column(
                          4,
                          style = "display: inline",
                          shiny::tags$h4("Skills to Learn", style = "display: inline;"),
                          shiny::icon("list", class = "fa-2x", style =  "color: red; display: inline; margin-left: 0.4em;"),
                          shiny::tags$br(),
                          shiny::tags$br(),
                          shiny::tags$ul(lapply(
                            unlist(query_output$skills_to_learn[job]), shiny::tags$li
                          ))
                        ),
                        shiny::column(
                          4,
                          style = "display: inline",
                          shiny::tags$h4("Salary Range", style = "display: inline;"),
                          shiny::icon("dollar-sign", class = "fa-2x", style =  "color:rgb(23, 104, 36); display: inline; margin-left: 0.4em;"),
                          shiny::tags$br(),
                          shiny::tags$br(),
                          query_output$salary_range[job],
                        ),
                        shiny::tags$br(),
                        shiny::tags$br(),
                        shiny::fluidRow(
                          shiny::column(
                            12,
                            style = "display: inline",
                            shiny::tags$h4("Potential Next Role", style = "display: inline;"),
                            shiny::icon("diagram-next", class = "fa-2x", style =  "color: rgb(70, 64, 151); display: inline; margin-left: 0.4em;"),
                            shiny::tags$br(),
                            shiny::tags$br(),
                            paste0(query_output$progression[job]," (",query_output$progression_salary[job], ")"),
                          ),
                          shiny::column(
                            12,
                            shiny::actionButton(
                              ns(paste0("roadmap_", gsub(" ", "_", query_output$title[job]))),
                              "Generate Roadmap",
                              class = "btn-primary",
                              style = "color: white; background-color: darkred; width: 18em; border: white; height: 2.5em; float: right"
                            )
                          )
                        )
                      )
                    )
                  )
                })
              )
            )
          )
        ),
        shiny::tags$br(),
        session$sendCustomMessage(type = "hideLoading", message = list())
      )
    })
  })
}
