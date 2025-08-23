#' Call ChatGPT API
#'
#' @param prompt The query string to send to the ChatGPT API
#' @return The response from the ChatGPT API
#' @noRd
call_chatgpt_api <- function(prompt) {

  messages <-
    purrr::map2(
      prompt,
      "system",
      ~ list(role = .y, content = .x)
    )

  res <-
    httr::POST(
      url = Sys.getenv('OPEN_AI_URL'),
      httr::content_type_json(),
      httr::add_headers(`api-key` = Sys.getenv('OPEN_AI_KEY')),
      encode = "json",
      body = c(list(messages = messages, model = "gpt-4o"))
    ) |>
    httr::content(as = "text", encoding = "UTF-8") |>
    jsonlite::fromJSON()

  print(res)

  output <- jsonlite::fromJSON(res$choices$message$content)
  output

}
