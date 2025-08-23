#' fct_read_s3
#'
#' @description A fct function
#' @param file_key file key
#' @return The return value, if any, from executing the function.
#' @noRd
#'
fct_read_s3 <- function(file_key) {

  # Get the JSON file from the S3 bucket
  json_data <- aws.s3::get_object(object = file_key, bucket = "careerai")

  # Parse the JSON data
  parsed_data <- jsonlite::fromJSON(rawToChar(json_data))

  parsed_data

}
