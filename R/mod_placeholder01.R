# OPEN UCL ##############################################################
# R/placeholder01.R
#
# "Placeholder only - no functionality yet.

# UI ----------------------------------------------------------------------
mod_placeholder01_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    tabBox(
      width = 12,
      id = ns("tabset_placeholder01"),
      tabPanel("Placeholder01", "Feature to be added"),
      tabPanel("Instructions and Help", "No instructions")
    )
  )
}


# SERVER --------------------------------------------------------------------
mod_placeholder01_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Nothing to do yet - no functionality implemented for this tab.
  })
}
