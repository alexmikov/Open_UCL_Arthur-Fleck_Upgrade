# OPEN UCL 8.07 Version "Velvet Cactus" #############################################################
# app.R
#
# This file is now the "assembly" file. It:
#   1. Lays out the sidebar menu (one menuItem per tab)
#   2. Lays out the dashboard body (one tabItem per tab, each tab's UI
#      coming from its own module file in R directory)
#   3. Wires up each tab's server logic (one module call per tab)
#
# TO ADD A NEW TAB:
#   1. Copy R mod_samplesize.R to R/mod_yourtab.R
#      and rename the two functions inside it, e.g.
#      mod_yourtab_ui() / mod_yourtab_server()
#   2. Add a menuItem(...) for it in `sidebar` below
#   3. Add a tabItem(...) for it in `body` below, calling mod_yourtab_ui()
#   4. Add a mod_yourtab_server("yourtab") call in the `server` function
#      below
# That should be all you need to do.

source("global.R")
for (module_file in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(module_file)
}


# SIDEBAR PANEL ##########################################################
# Always visible. Includes  menu andlicense block 
# (sidebar_license_html, defined in global.R).

sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Introduction", tabName = "introduction", icon = icon("house")),
    menuItem("Basic Stats and UCL.", icon = icon("code"), tabName = "basicstats"),
    menuItem("Trend Analysis", icon = icon("chart-line"), tabName = "trenda"),
    menuItem("Placeholder01", icon = icon("ghost"), tabName = "Placeholder01"),
    menuItem("Placeholder02", icon = icon("dumpster-fire"), tabName = "Placeholder02"),
    sidebar_license_html
  )
)
# Other icons to use poo, ghost, gear, snowfalke, dumpster-fire, sun, poo-storm, user-secret. 
# Others at https://fontawesome.com/search?q=Home&ip=classic&ic=free-collection

# DASHBOARD BODY ##########################################################
# One tabItem per menuItem above. Each tabItem's content is supplied by
# that tab's module UI function defined in R mod files. Each module is
# given a unique id ("basicstats", "trenda" etc ...).

body <- dashboardBody(
  tags$head(tags$link(rel = "shortcut icon", href = "favicon.ico")),

  # Apply theme
  shinyDashboardThemes(
    theme = "poor_mans_flatly"
  ),
##### BUG WEIRDNESS IN NEXT SECTION. TRIED TO REORDER & PUT TREND AFTER BASICSTATS for TIDYNESS
##### MAKES THE TABS SAMPLESIZE AD GOFTESTS NOT WORK. DOING MY HEAD IN AS WHY
##### JUST TRYING TO TIDY UP CODE BUT IT HAS A HISSY FIT OVER THE ORDER
##### NEXT STEP ADD ANOTHER TAB... SUGGEST USING Basicstats as a TEMPLATE.
  tabItems(
    tabItem(tabName = "introduction", mod_introduction_ui("introduction")),
    tabItem(tabName = "basicstats", mod_basicstats_ui("basicstats")),
    tabItem(tabName = "Placeholder01", mod_placeholder01_ui("Placeholder01")),
    tabItem(tabName = "Placeholder02", mod_placeholder02_ui("Placeholder02")),
    tabItem(tabName = "trenda", mod_trenda_ui("trenda"))
  )
)

# SHINY UI AND SERVER #####################################################

ui <- dashboardPage(
  title = "OpenUCL",
  dashboardHeader(
    # Header bar is 50px tall; a 30px logo needs a 10px top margin to sit
    # vertically centred ((50 - 30) / 2 = 10).
    title = HTML("<img src='Open ucl LOGO.png' height='30px' align='left' style='margin-top: 10px;'> V8.07")
  ),
  sidebar,
  body
)

server <- function(input, output, session) {
  mod_introduction_server("introduction")
  mod_basicstats_server("basicstats")
  mod_trend_server("trenda") 
  mod_placeholder01_server("Placeholder01")
  mod_placeholder02_server("Placeholder02")
}

shinyApp(ui = ui, server = server)
