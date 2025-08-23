#' fct_get_roadmap
#'
#' @description A function to get career roadmap from ChatGPT.
#' @param job Get roadmap for this job.
#' @return The return value, if any, from executing the function.
#'
#' @noRd
fct_get_roadmap <- function(job) {

  if (!aws.s3::object_exists(paste0("roadmaps/roadmap_", job,".json"), bucket = "careerai")) {

    query <- paste(
      sep = "\n",
      "Create a roadmap for this job: ",
      job,
      "Return in a JSON format with the following attributes. Do not add or remove any attributes.",
      "In the output do not return ``` prefix or suffix for the code chunk, ",
      "You must add quotation marks to all attributes, ",
      "The output must start with { and end with }: ",
      '
    {
      roadmap: [
          {
              week: 1,
              goal: Your weekly goal here,
              topics: [
                  Topic 1,
                  Topic 2,
                  Topic 3
              ],
              practice: [
                  Practice activity 1,
                  Practice activity 2,
                  Practice activity 3
              ]
          },
          {
              week: 2,
              goal: Your weekly goal here,
              topics: [
                  Topic 1,
                  Topic 2,
                  Topic 3
              ],
              practice: [
                  Practice activity 1,
                  Practice activity 2,
                  Practice activity 3
              ]
          }
          // Add more weeks as needed
      ],
      certification: [
          {
              title: Certification Title,
              provider: Provider Name,
              description: Short description of the certification,
              link: Link to the certification,
              logo: Certification logo file name
          }
      ],
      resource: [
          {
              title: Resource Title,
              provider: Provider Name,
              description: Short description of the resource,
              link: Link to the resource,
              logo: Resource logo file name
          }
      ]
    }
    '
    )

    # Call ChatGPT API (pseudo-code, replace with actual API call)
    response <- call_chatgpt_api(query)

    #create temp file
    response2 <- rawToChar(charToRaw(jsonlite::toJSON(response)))
    temp_file <- tempfile()
    writeBin(response2, temp_file)

    #write to s3
    aws.s3::put_object(temp_file, paste0("roadmaps/roadmap_", job,".json"), bucket = "careerai")

  }

}
