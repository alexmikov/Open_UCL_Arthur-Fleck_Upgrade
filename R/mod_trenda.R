# OPEN UCL ##############################################################
# R/mod_trenda.R
#
# "Trend Analysis" tab. Upload a CSV of repeat-sampling data, run a
# Mann-Kendall trend test per id/analyte combination, review the plots,
# and generate a PDF report (via TrendReport.Rmd).



# UI ----------------------------------------------------------------------
mod_trenda_ui <- function(id) {
  ns <- NS(id)

  fluidRow(
    tabBox(
      width = 12,
      id = ns("tabset_trend"),

      tabPanel("Trend Analysis", {
        sidebarLayout(
          sidebarPanel(
            textInput(
              ns("title_trend"),
              HTML('<font size = "3"><b>Enter a title in box below:</b></font>'),
              value = "Groundwater Trend Data"
            ),

            HTML('<font size = "3"><b>Data Upload : </b></font>'),

            HTML('<br>Data file must be comma separated value (csv).
              Less than symbols are ok ND is not.<br>
              <br>
              The expected layout:<p>
              Refer to Instructions and Help tab for details on the data format
              needed for trend analyses. Only CSV files will work.
              </p>'),

            fileInput(ns("file1_trend"), "", accept = c(".xlsx", ".xls", ".csv", ".ods")),

            HTML('<font size = "3"><b>Non Detect : </b></font>'),
            br(),
            radioButtons(
              ns("btn1_trend"),
              "",
              c(
                "Assume zero" = "zero",
                "Half of Detection Limit" = "half",
                "Detection Limit Value" = "same"
              ),
              selected = "same"
            ),
            br(),

            actionButton(ns("go_trend"), "Apply & Calculate"),
            br(),
            br(),
            uiOutput(ns("id_trend")),
            uiOutput(ns("analyte_trend")),
            br(),
            br(),
            HTML('<font size = "3"><b>Data Review Panel: </b></font>'),
            withSpinner(dataTableOutput(ns("contents_trend")))
          ),

          mainPanel(
            span(textOutput(ns("title_trend")), style = "font-weight:bold;font-size:20px;text-align: left"),
            div(textOutput(ns("value1_trend")), style = "color:red;font-weight:bold;font-size:20px;text-align: left"),
            div(textOutput(ns("value2_trend")), style = "color:red;font-weight:bold;font-size:20px;text-align: left"),
            fluidRow(
              column(6, htmlOutput(ns("column1_trend"))),
              column(6, htmlOutput(ns("column2_trend")))
            ),
            br(),
            withSpinner(plotOutput(ns("plot_trend"))),
            br(),
            br(),
            uiOutput(ns("btn2_trend")),
            uiOutput(ns("click1_trend"))
          )
        )
      }),

      tabPanel(
        "Instructions and Help",
        withMathJax(includeMarkdown("Trend_IH.md"))
      )
    )
  )
}


# SERVER --------------------------------------------------------------------
mod_trend_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    values <- reactiveValues(df_data_trend = NULL)

    # Read in the uploaded data file from the trend analysis tab
    observeEvent(input$file1_trend, {
      # Determine File Type and return emptyhanded if not valid for our purposes
      FileType <- tolower(tools::file_ext(input$file1_trend$datapath))
      if (FileType != "ods" && FileType != "csv" && FileType != "xls" && FileType != "xlsx") {
        showNotification("Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
        return()
      }

      # Read in the data using the appropriate tool
      ifelse(
        FileType == "ods",
        values$org_data_trend <- read_ods(input$file1_trend$datapath),
        ifelse(
          FileType == "csv",
          values$org_data_trend <- read_csv(input$file1_trend$datapath),
          ifelse(
            FileType == "xls" || FileType == "xlsx",
            values$org_data_trend <- read_excel(input$file1_trend$datapath),
            showNotification("Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
          )
        )
      )
    })

    output$title_trend <- renderText({
      req(values$filtered_data_trend)
      input$title_trend
    })

    # Calculate all the stats when the "apply and calculate" button is pressed
    observeEvent(input$go_trend, {
      # Do nothing except give a message if no file has been loaded yet
      if (is.null(input$file1_trend)) {
        showNotification("Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
        return()
      }

      # Determine File Type and return emptyhanded if not valid for our purposes - avoids ugly crashes if an unexpected file is selected
      FileType <- tolower(tools::file_ext(input$file1_trend$datapath))
      if (FileType != "ods" && FileType != "csv" && FileType != "xls" && FileType != "xlsx") {
        showNotification("That data file is not of a recognised type. Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
        return()
      }

      # Tidy the column headers. Column 1 is the date, column 2 is the id, and
      # every column after that is an analyte. Headers are trimmed of stray
      # spaces/tabs and an optional "analyte " prefix is removed, so files in the
      # old format ("analyte benzene") and the new format ("benzene") both work.
      df_trend <- values$org_data_trend
      if (ncol(df_trend) < 3) {
        showNotification("The data file needs a date column, an id column and at least one analyte column.", duration = 10, type = "message")
        return()
      }
      hdr <- trimws(names(df_trend))
      hdr <- trimws(sub("^analyte[[:space:]]+", "", hdr, ignore.case = TRUE))
      hdr[1:2] <- c("date", "id")
      names(df_trend) <- make.unique(hdr)
      analyte_cols <- names(df_trend)[-(1:2)]

      # Convert values in accordance with the selected method for managing non detects
      if (input$btn1_trend == "zero") {
        values$data_trend <- df_trend %>% mutate(across(all_of(analyte_cols), ~ as.numeric(replace(., grepl("<", .), 0))))
      } else if (input$btn1_trend == "half") {
        values$data_trend <- df_trend %>% mutate(across(all_of(analyte_cols), ~ as.numeric(ifelse(grepl("<", .), parse_number(.) / 2, .))))
      } else if (input$btn1_trend == "same") {
        values$data_trend <- df_trend %>% mutate(across(all_of(analyte_cols), ~ parse_number(as.character(.))))
      }

      # Collate the data. Convert submitted format to format that Kendall test likes
      values$df_l_trend <- values$data_trend %>%
        mutate(date = dmy(date)) %>%
        pivot_longer(
          cols = all_of(analyte_cols),
          names_to = "analyte",
          values_to = "result",
          values_drop_na = TRUE
        )

      # Make sure results are in date order
      values$df_l_trend <- values$df_l_trend %>%
        arrange(date)

      values$df_l_trend %>%
        group_by(id, analyte) %>%
        summarise(
          model = list(mk.test(result,
            alternative = c("two.sided", "greater", "less"),
            continuity = TRUE
          )), .groups = "drop",
          n = n(),
          z = map_dbl(model, ~ .x$statistic[["z"]]),
          p = map_dbl(model, ~ .x$p.value),
          S = map_dbl(model, ~ .x$estimates[["S"]]),
          varS = map_dbl(model, ~ .x$estimates[["varS"]]),
          tau = map_dbl(model, ~ .x$estimates[["tau"]]),
          mean = mean(result),
          sd = sd(result),
          cov = sd / mean,
          results = case_when(
            S > 0 & p < 0.05 ~ "INCREASING",
            S < 0 & p < 0.05 ~ "DECREASING",
            S > 0 & p < 2 * 0.05 ~ "PROBABLY INCREASING",
            S < 0 & p < 2 * 0.05 ~ "PROBABLY DECREASING",
            S > 0 & p > 2 * 0.05 ~ "NO CLEAR TREND",
            S <= 0 & p > 2 * 0.05 & cov >= 1 ~ "NO CLEAR TREND",
            S <= 0 & p > 2 * 0.05 & cov < 1 ~ "STABLE",
            S == 0 & p < 0.05 ~ "STABLE Case not coverd by Azziz et.al.", # This case is not captured by Aziz et.al.
            S == 0 & p < 2 * 0.05 ~ "NO CLEAR TREND Case not coverd by Azziz et.al.", # This case is not captured by Aziz et.al.
            S == 0 & is.nan(p) ~ "STABLE", # Catches the situation where all measurements are identical and p is an invalid calculation (NaN)
            TRUE ~ "LOGIC ERROR"
          )
        ) %>%
        select(-model) -> values$KTT

      values$df_l_trend %>%
        group_by(id, analyte) %>%
        summarise(
          plot1 = list(ggplot(cur_data()) +
            geom_point(aes(date, result)) +
            geom_line(aes(date, result)) +
            geom_smooth(aes(date, result), method = "loess", colour = "blue", size = 1, se = FALSE) +
            geom_smooth(aes(date, result), method = "lm", colour = "red", size = 1, linetype = "dashed", se = TRUE) +
            theme_linedraw() +
            labs(title = "Concentration Over Time", subtitle = "LOWESS & Linear Trend Line & 95% Limits", x = "Date", y = "Concentration")),
          plot2 = list(ggplot(cur_data()) +
            geom_point(aes(date, y = cumsum(result))) +
            geom_line(aes(date, y = cumsum(result))) +
            geom_smooth(aes(date, y = cumsum(result)), method = "loess", colour = "blue", size = 1, se = FALSE) +
            theme_linedraw() +
            labs(title = "Cumulative Concentration", subtitle = "LOWESS Trend Line", x = "Date", y = "Concentration"))
        ) -> values$plot_data
    })

    observeEvent(input$id_trend, {
      req(input$id_trend)
      values$display_KTT <- values$KTT %>%
        filter(id == input$id_trend & analyte == input$analyte_trend) %>%
        select(-id, -analyte)
    })

    observeEvent(input$analyte_trend, {
      req(input$id_trend)
      values$display_KTT <- values$KTT %>%
        filter(id == input$id_trend & analyte == input$analyte_trend) %>%
        select(-id, -analyte)
    })

    output$plot_trend <- renderPlot({
      req(input$id_trend)
      plot1 <- values$plot_data %>%
        filter(id == input$id_trend & analyte == input$analyte_trend) %>%
        pull(plot1) %>%
        .[[1]]

      plot2 <- values$plot_data %>%
        filter(id == input$id_trend & analyte == input$analyte_trend) %>%
        pull(plot2) %>%
        .[[1]]

      grid.arrange(plot1, plot2, ncol = 2)
    })

    output$contents_trend <- renderDataTable({
      req(input$id_trend)
      filtered_data_trend <- values$df_l_trend %>%
        filter(id == input$id_trend & analyte == input$analyte_trend)
      datatable(
        filtered_data_trend,
        options = list(paging = FALSE, scrollY = "20vh"),
        rownames = TRUE
      )
    })

    output$id_trend <- renderUI({
      req(values$df_l_trend)
      selectInput(session$ns("id_trend"), "Select Id : ", unique(values$df_l_trend$id))
    })

    output$analyte_trend <- renderUI({
      req(values$df_l_trend)
      selectInput(session$ns("analyte_trend"), "Select Analyte : ", unique(values$df_l_trend$analyte))
    })

    output$click1_trend <- renderUI({
      req(input$id_trend)
      downloadButton(session$ns("generate_report_trend"), "Click to report")
    })

    output$btn2_trend <- renderUI({
      req(input$id_trend)
      radioButtons(
        session$ns("report_trend"),
        h3("Generate report", style = "font-weight:bold;"),
        c(
          "The current display" = "current",
          "All data" = "data"
        )
      )
    })

    output$generate_report_trend <- downloadHandler(
      filename = "OpenUCL_Report_Trend.pdf",
      content = function(file) {
        tempReport <- file.path(
          tempdir(),
          "TrendReportRev9.Rmd"
        )
        file.copy(
          "TrendReportRev9.Rmd",
          tempReport,
          overwrite = TRUE
        )

        if (input$report_trend == "current") {
          KTT_data <- values$KTT %>% filter(id == input$id_trend & analyte == input$analyte_trend)
          plot_data <- values$plot_data %>% filter(id == input$id_trend & analyte == input$analyte_trend)
        } else {
          KTT_data <- values$KTT
          plot_data <- values$plot_data
        }

        # Details for printing
        params <- list(
          type = input$report_trend,
          KTT_data = KTT_data,
          plot_data = plot_data,
          title = input$title_trend,
          filename = input$file1_trend$name
        )

        rmarkdown::render(
          tempReport,
          output_file = file,
          params = params,
          envir = new.env(parent = globalenv())
        )
      }
    )

    output$column1_trend <- renderText({
      req(values$display_KTT)
      names <- names(values$display_KTT)
      values1 <- c(
        round(unlist(values$display_KTT[-10]), 2),
        values$display_KTT[10]
      )

      # Set up first eleven values: DESCRIPTIVE STATS n through skewness
      text1 <- sprintf(
        '<table class="w3-table-all notranslate">
        <tbody>
        <tr><h4 style = "font-weight : bold;">Kendall Trend Test Results Continuous: </h4></tr>
        %s
        </tbody></table><br/>',
        paste0(
          sprintf(
            '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
            names,
            values1
          ),
          collapse = "\n"
        )
      )
    })

    output$value1_trend <- renderText({
      req(input$id_trend)
      input$id_trend
    })

    output$value2_trend <- renderText({
      req(input$analyte_trend)
      input$analyte_trend
    })
  })
}
