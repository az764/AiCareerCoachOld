#' Homepage UI Module
#'
#' @param id Module ID
#' @return Shiny UI
#' @export
mod_homepage_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("homepage_output"))
  )
}

#' Homepage Server Module
#'
#' @param id Module ID
#' @param input, output, session Shiny server parameters
#' @param app_state_val Reactive value for the current app state
#' @param user_authenticated check if user is authenticated
#' @export
mod_homepage_server <- function(id, app_state_val, user_authenticated) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    shiny::observeEvent(input$start_btn, {
      if(user_authenticated()) {
        app_state_val("questions")
      }
      else {
        app_state_val("login")
      }
    })

    output$homepage_output <- shiny::renderUI({
      shiny::tagList(

        # Hero Section
        shiny::div(
          class = "hero-section",
          # shiny::tags$image(src = "www/logo.png", style = "width: 200px; width: 10em; margin-left: 2em; margin-right: -6em"),
          shiny::div(
            class = "hero-content",
            shiny::div(
              class = "typewriter",
              shiny::tags$h1(
                "Transform Your Career Today..."
              )
            ),
            shiny::tags$h5(
              "Get tailored career roadmaps, identify skill gaps, and plan your next move with AI-powered insights",
              style = "width: 60%; text-align: center; margin: auto; color: white; text-shadow: 1px 1px 2px rgba(0,0,0,0.3);"
            ),
            shiny::div(
              style = "margin-top: 1em; text-align: center;",
              shiny::actionButton(
                ns("start_btn"),
                "Get Started Now",
                class = "btn-lg",
                style = "background-color: white; color: #0b2913; border: 2px solid white;"
              )
            )
          )
        ),

        # CTA Section
        shiny::div(
          style = "justify-content: center; align-items: center; min-width: 60em",
          shiny::fluidRow(
            class = "cta-section",
            shiny::column(
              width = 6,
              shiny::div(
                class = "container_cta",
                shiny::tags$h2(
                  "Ready to Take the Next Step?",
                  style = "margin-bottom: 2rem; width: 90%; margin: auto"
                ),
                shiny::tags$h4(
                  "We use AI to understand your professional background.
                  In seconds, you'll see roles and industries that suit your goals.
                  No need to share personal details—we keep it secure. Just clear, honest direction for what’s next.
                  It's career coaching made effortless.",
                  style = "font-size: 1rem; margin: auto; width: 85%; padding: 1.5em"
                )
              )
            ),
            shiny::column(
              width = 6,
              # Screenshot
              shiny::div(
                shiny::tags$img(
                  src = "www/careerflow3.png",
                  class = "preview-image floating",
                  alt = "Skill Matching Feature"
                )
              )
            )
          )
        ),

        # Features Section
        shiny::div(
          style = "padding: 2rem 0; margin: auto; width: 100%; align-items: center; justify-content: center; min-width: 72em",
          shiny::fluidRow(
            class = "container_cta",
            shiny::column(
              3,
              shiny::div(
                class = "feature-card",
                shiny::div(
                  class = "feature-header",
                  shiny::div(
                    class = "feature-icon",
                    shiny::icon("file-alt")
                  ),
                  shiny::tags$h4("Personalized Report", style = "font-weight: bold; margin-left: .5em;")
                ),
                shiny::tags$h6("AI-powered job recommendations tailored to your unique skills and experience")
              )
            ),
            shiny::column(
              3,
              shiny::div(
                class = "feature-card",
                shiny::div(
                  class = "feature-header",
                  shiny::div(
                    class = "feature-icon",
                    shiny::icon("chart-line")
                  ),
                  shiny::tags$h4("Market Trends", style = "font-weight: bold; margin-left: .5em;")
                ),
                shiny::tags$h6("Real-time insights on salary expectations and job market demands")
              )
            ),
            shiny::column(
              3,
              shiny::div(
                class = "feature-card",
                shiny::div(
                  class = "feature-header",
                  shiny::div(
                    class = "feature-icon",
                    shiny::icon("cogs")
                  ),
                  shiny::tags$h4("Skill Gap Analysis", style = "font-weight: bold; margin-left: .5em;")
                ),
                shiny::tags$h6("Identify and bridge skill gaps with personalized learning recommendations")
              )
            ),
            shiny::column(
              3,
              shiny::div(
                class = "feature-card",
                shiny::div(
                  class = "feature-header",
                  shiny::div(
                    class = "feature-icon",
                    shiny::icon("road")
                  ),
                  shiny::tags$h4("Actionable Roadmaps", style = "font-weight: bold; margin-left: .5em;")
                ),
                shiny::tags$h6("Step-by-step guidance to achieve your career goals")
              )
            )
          )
        )
      )
    })
  })
}
