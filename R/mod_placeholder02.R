# OPEN UCL ##############################################################
# R/placeholder01.R
#
# "Placeholder only - no functionality

# UI ----------------------------------------------------------------------
mod_placeholder02_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    tabBox(
      width = 12,
      id = ns("tabset_placeholder02"),
      tabPanel("Placeholder02", "Feature to be added"),
      tabPanel("Instructions and Help", "No instructions yet")
    )
  )
}


# SERVER --------------------------------------------------------------------
mod_placeholder02_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Nothing to do yet - no functionality implemented for this tab.
  })
}
