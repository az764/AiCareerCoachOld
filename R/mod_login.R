#' login UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_login_ui <- function(id) {
  ns <- NS(id)
  tagList(
    shinyjs::useShinyjs(),  # Initialize shinyjs
    div(
      id = ns("login_div"),
      style = "width: 500px; max-width: 100%; margin: 0 auto; padding: 20px;",
      wellPanel(
        tags$h2("Login", class = "text-center", style = "margin-top:1em"),
        br(),
        textInput(ns("userName"), placeholder="Username", label = tagList(icon("user"), "Username")),
        passwordInput(ns("passwd"), placeholder="Password", label = tagList(icon("unlock-alt"), "Password")),
        br(),
        div(
          style = "text-align: center;",
          actionButton(ns("login_btn"), "Confirm", class = "btn-primary btn-lg"),
          actionButton(ns("register_btn"), "Register", class = "btn-primary btn-lg"),
          br(),
          br(),
          shinyjs::hidden(
            div(
              id = ns("nomatch"),
              tags$p(
                "Incorrect username or password!",
                style = "color: red; font-weight: 600; padding-top: 5px;font-size:16px;",
                class = "text-center"
              )
            ),
            div(
              id = ns("register_success"),
              tags$p(
                "Registration successful!",
                style = "color: green; font-weight: 600; padding-top: 5px;font-size:16px;",
                class = "text-center"
              )
            )
          )
        )
      )
    ),
    shinyjs::hidden(
      div(
        id = ns("register_div"),
        style = "width: 500px; max-width: 100%; margin: 0 auto; padding: 20px;",
        wellPanel(
          tags$h2("Register", class = "text-center", style = "margin-top:1em"),
          br(),
          textInput(ns("new_userName"), placeholder="Username", label = tagList(icon("user"), "Username")),
          passwordInput(ns("new_passwd"), placeholder="Password", label = tagList(icon("unlock-alt"), "Password")),
          passwordInput(ns("confirm_passwd"), placeholder="Confirm Password", label = tagList(icon("unlock-alt"), "Confirm Password")),
          br(),
          div(
            style = "text-align: center;",
            actionButton(ns("back_btn"), "Back", class = "btn-primary btn-lg"),
            actionButton(ns("register_confirm_btn"), "Register", class = "btn-primary btn-lg"),
            br(),
            br(),
            shinyjs::hidden(
              div(
                id = ns("register_nomatch"),
                tags$p(
                  "Passwords do not match!",
                  style = "color: red; font-weight: 600; padding-top: 5px;font-size:16px;",
                  class = "text-center"
                )
              ),
              div(
                id = ns("register_blank"),
                tags$p(
                  "All fields are required!",
                  style = "color: red; font-weight: 600;padding-top: 5px;font-size:16px;",
                  class = "text-center"
                )
              ),
              div(
                id = ns("register_user_exists"),
                tags$p(
                  "Username already in use!",
                  style = "color: red; font-weight: 600; padding-top: 5px;font-size:16px;",
                  class = "text-center"
                )
              )
            )
          )
        )
      )
    )
  )
}

#' login Server Functions
#'
#' @param user_data_val User logins
#' @param app_state_val App state
#' @param user_authenticated User login state
#' @param user_id User ID
#' @noRd
mod_login_server <- function(id, user_data_val, app_state_val, user_authenticated, user_id) {
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    observeEvent(input$login_btn, {
      user <- input$userName
      pwd <- input$passwd
      user_data <- user_data_val()

      if (nrow(user_data[user_data$user == user & user_data$password == pwd, ]) == 1) {
        user_authenticated(TRUE)
        user_id(user_data[user_data$user == user, ]$id)
        if (
          aws.s3::object_exists(paste0("results/results_", user_id(), ".json"), bucket = "careerai")
        ) {
          session$sendCustomMessage(type = "showLoading", message = list())
          app_state_val("results")
        } else {
          app_state_val("questions")
        }
        shinyjs::hide("login_div")
      } else {
        shinyjs::show("nomatch")
      }
    })

    observeEvent(input$register_btn, {
      shinyjs::hide("login_div")
      shinyjs::show("register_div")
    })

    observeEvent(input$back_btn, {
      shinyjs::hide("register_div")
      shinyjs::show("login_div")
    })

    observeEvent(input$register_confirm_btn, {
      new_user <- input$new_userName
      new_pwd <- input$new_passwd
      confirm_pwd <- input$confirm_passwd
      user_data <- user_data_val()

      if (new_user == "" || new_pwd == "" || confirm_pwd == "") {
        shinyjs::show("register_blank")
        shinyjs::delay(3000, shinyjs::hide("register_blank"))
      } else if (nrow(user_data[user_data$user == new_user, ]) > 0) {
        shinyjs::show("register_user_exists")
        shinyjs::delay(3000, shinyjs::hide("register_user_exists"))
      } else if (new_pwd == confirm_pwd) {
        user_data_new <- rbind(user_data, data.frame(user = new_user, password = new_pwd, id = nrow(user_data) + 1))
        json_data <- jsonlite::toJSON(user_data_new, pretty = TRUE)
        aws.s3::put_object(rawToChar(charToRaw(json_data)), "other/users.json", bucket = "careerai")
        shinyjs::hide("register_div")
        shinyjs::show("login_div")
        shinyjs::show("register_success")
        user_data_val(user_data_new)
        shinyjs::delay(3000, shinyjs::hide("register_success"))
      } else {
        shinyjs::show("register_nomatch")
        shinyjs::delay(3000, shinyjs::hide("register_nomatch"))
      }
    })
  })
}
