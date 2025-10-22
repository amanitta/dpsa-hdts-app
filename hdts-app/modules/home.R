# Module for Setup
defineHomeUI <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Home Section"),
    verbatimTextOutput(ns("home_output"))
  )
}

defineHomeServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$setup_output <- renderText({
      "This is the Home section. Add your setup logic here."
    })
  })
}