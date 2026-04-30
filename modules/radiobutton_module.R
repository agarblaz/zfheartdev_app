radioButtonUI <- function(id) {

  ns <- NS(id)
    radioButtons(
      inputId = ns("radio"),
      label = "Contrast",
      choices = list(
        "Larvae vs Embryo" = "LarvaevsEmbryo",
        "Adult vs Larvae" = "AdultvsLarvae"
      ),
      selected = "LarvaevsEmbryo"
    )
}

radioButtonReactive <- function(id) {
  moduleServer(id, function(input, output, session) {
    return(reactive(input$radio))
  })
}

radioButtonServer <- function(id, selected){
  moduleServer(id, function(input, output, session) {
    observe({
      print(selected())
      updateRadioButtons(
        session,
        inputId = "radio",
        choices = list(
          "Larvae vs Embryo" = "LarvaevsEmbryo",
          "Adult vs Larvae" = "AdultvsLarvae"
        ),
        selected = selected()
      )
    })
  })
}