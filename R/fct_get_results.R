#' fct_get_results
#'
#' @description A function to get career recommendations from ChatGPT.
#' @param answers List of answers from the questions module.
#' @param user_id User id
#' @return The return value, if any, from executing the function.
#'
#' @noRd
fct_get_results <- function(answers, user_id) {

  # check if answers$cv$datapath is null
  browser()
  cv <-
    if (!(is.list(answers$cv))){
      answers$cv
    } else {
      paste0(readLines(answers$cv$datapath), collapse = ". ")
    }

  #cv <- paste0(readLines("data/extdata/analyst.txt"))

  query <- paste(
    sep = "\n",
    "Based on the following information:",
    "***Start of information***",
    "Current Role: ", answers$role,
    "Seniority Level: ", answers$seniority,
    "CV: ", cv,
    "Highest level of education: ", answers$education,
    "Current salary range: ", answers$salary,
    "Do I want a complete career change: ", answers$career_change,
    "***End of information***",
    "Provide appropriate career paths (Minimum 5, maximum 7)",
    "If no location has been identified then use $(USD) as salary_range currency.",
    "If a location has been provided then use the currency of that location e.g. London = £",
    "Be generous with salary ranges and make them above average, do not make them too low.",
    "Do not suggest roles which are lower in current seniority level provided by client unless they said Yes to a career change.",
    "Strictly do not suggest roles which pay less than what the clients current salary is unless they said Yes to a career change.",
    "Do not suggest junior roles of the same job e.g. junior software engineer if client is a software engineer.",
    "If career change is Yes, then suggest roles which are very different but have at least 1 transferable skill.",
    "Please also tailor the salary to be specific to the location provided so that salary is more accurate.",
    "For the icon - only return the short icon name, dont return the full fa class or a url.",
    "Return in a JSON format with the following attributes. Do not add or remove any attributes, ",
    "In the output do not return ``` prefix or suffix for the code chunk, ",
    "You must add quotation marks to all attributes, ",
    "The output must start with { and end with }:",
    '{
    jobs: [
        {
            title: Job Title,
            salary_range: Salary Range,
            summary: Job Summary,
            skills_you_have: [
                Skill 1,
                Skill 2,
                Skill 3
            ],
            skills_to_learn: [
                Skill to Learn 1,
                Skill to Learn 2,
                Skill to Learn 3
            ],
            percentage_match: Percentage of skills already matched, include % suffix,
            reason: Reason for Match,
            icon: suitable icon found in https://fontawesome.com/icons,
            progression: job title of the next role client can progress in to,
            progression_salary: salary range of the next role client can progress in to
        }
    ],
    general: {
        soft_skills: [
            Soft Skill 1,
            Soft Skill 2,
            Soft Skill 3
        ],
        technical_skills: [
            Technical Skill 1,
            Technical Skill 2,
            Technical Skill 3
        ]
    }'
  )

  # Call ChatGPT API (pseudo-code, replace with actual API call)
  print("Calling chat gpt")
  response <- call_chatgpt_api(query)
  #response <- jsonlite::fromJSON(paste0("data/results_1", ".json"), simplifyDataFrame = TRUE)

  print("Chat gpt has been called and response recieved")
  #jsonlite::write_json(response, paste0("data/results_", user_id(),".json"), pretty=TRUE)

  #create temp file
  response2 <- rawToChar(charToRaw(jsonlite::toJSON(response)))
  temp_file <- tempfile()
  writeBin(response2, temp_file)

  #write to s3
  aws.s3::put_object(temp_file, paste0("results/results_", user_id(),".json"), bucket = "careerai")
  print("written json")

}
