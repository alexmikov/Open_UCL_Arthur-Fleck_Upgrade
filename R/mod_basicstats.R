# OPEN UCL ##############################################################
# R/mod_basicstats.R
#
# "Basic Stats and UCL" tab. Upload a data file, review it, calculate
# descriptive statistics, normality tests and 95% UCLs, and generate a
# PDF report (via UCLReportRev9.Rmd).
#
# This is a self-contained Shiny module: mod_basicstats_ui() builds this
# tab's UI, mod_basicstats_server() runs this tab's logic, 
# they are wired together in app.R with a single shared id ("basicstats").

# UI ----------------------------------------------------------------------
mod_basicstats_ui <- function(id) {
  ns <- NS(id)

  fluidRow(
    tabBox(
      width = 12,
      id = ns("tabset_basicstats"),

      # Tabpanel 1: FILE INPUT, OPTIONS SELECTION AND OUTPUT DISPLAY
      tabPanel("Basic Stats and UCL", {
        sidebarLayout(
          sidebarPanel(
            textInput(
              ns("title"),
              HTML('<font size = "3"><b>Enter a title in box below:</b></font>'),
              value = "eg: Natural Soil Data"
            ),
            HTML('<font size = "3"><b>Data Upload : </b></font>'),

            HTML('<br>Data file must be excel (xls or xlsx), comma separated value (csv) or open document spreadsheet (.ods).
              <br>Less than symbols are ok. ND is not.<br>The expected layout is:<p>
              <i>First Row:</i> Column headings/labels. eg: As, Hg, PAH <br>
              <i>Subsequent Rows:</i> Values. eg: 2.05, 1.10, <0.5 </p>'),

            fileInput(ns("file1"), "", accept = c(".xlsx", ".xls", ".csv", ".ods")),

            HTML('<font size = "3"><b>Non Detect : </b></font>'),
            br(),
            HTML("How do you want to treat non-detect results (choose one only)"),
            radioButtons(
              ns("btn1"),
              "",
              c(
                "Assume zero" = "zero",
                "Half of Detection Limit" = "half",
                "Detection Limit Value" = "same"
              ),
              selected = "same"
            ),
            br(),

            # Slider for confidence interval
            HTML('<font size = "3"><b>Confidence Level : </b></font>'),
            br(),
            HTML("Select the desired level of confidence for UCL calculations. This does not affect the displayed values for the critical value of t, MOE or Z value calculations. These remain at alpha=0.05"),
            sliderInput(ns("confidence"), "",
              min = 50, max = 99,
              value = 95
            ),
            br(),
            HTML('<font size = "3"><b>Select Sample Group : </b></font>'),
            uiOutput(ns("dropdown1")),

            actionButton(ns("go"), "Apply & Calculate"),
            br(),
            br(),

            # Optional guideline value - used for the Box & Whisker guideline line
            # and the UCL Support Data checks. Applied when "Apply & Calculate" is pressed.
            HTML('<font size = "3"><b>Nominated Guideline Value : </b></font>'),
            br(),
            HTML("Optional. Enter a guideline value (same units as your data) and press Apply & Calculate."),
            numericInput(ns("guideline"), "", value = NA, min = 0),

            # Optional UCL reference lines on the raw data Box & Whisker plot.
            # Drawn as dark blue dashed lines; updates as soon as boxes are ticked
            # (after Apply & Calculate has been run at least once).
            HTML("Optional. Tick to draw UCL value(s) on the Box & Whisker plot (dark blue dashed line)."),
            checkboxGroupInput(
              ns("ucl_lines"),
              "",
              choices = c(
                "Students t UCL" = "Students t UCL",
                "Lands HUCL" = "Lands HUCL",
                "Zou UCL" = "Zou UCL",
                "Tchebichef (Chebyshev) UCL" = "Tchebichef (Chebyshev) UCL"
              ),
              selected = character(0)
            ),
            br(),

            HTML('<font size = "3"><b>Data Review Panel: </b></font>'),
            withSpinner(dataTableOutput(ns("contents")))
          ),

          mainPanel(
            span(textOutput(ns("title")), style = "font-weight:bold;font-size:20px;text-align: left"),
            div(textOutput(ns("value")), style = "color:red;font-weight:bold;font-size:20px;text-align: left"),
            fluidRow(
              column(6, htmlOutput(ns("column1"))),
              column(6, htmlOutput(ns("column2")))
            ),
            br(),
            withSpinner(plotOutput(ns("qq_plot"), height = "1000px")),
            uiOutput(ns("btn2")),
            uiOutput(ns("click1"))
          )
        )
      }),

      # Tabpanel 2: HELP AND INSTRUCTIONS
      tabPanel(
        "Instructions and Help",
        withMathJax(includeMarkdown("Basic_Stats_IH.md"))
      ),

      # Tabpanel 3: WHICH UCL TO USE
      tabPanel(
        "Which UCL to Use?",
        withMathJax(includeMarkdown("UCLInterpretation.md"))
      )
    )
  )
}


# SERVER --------------------------------------------------------------------
mod_basicstats_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    values <- reactiveValues(df_data = NULL)

    output$tabset_basicstatsSelected <- renderText({
      input$tabset_basicstats
    })

    # Set UCL Confidence Intervals based on slider value
    observeEvent(input$confidence, {
      values$conf <- input$confidence / 100
      values$alpha <- 1 - values$conf
    })

    # Read in the uploaded data file
    observeEvent(input$file1, {
      # Determine File Type and return emptyhanded if not valid for our purposes
      FileType <- tolower(tools::file_ext(input$file1$datapath))
      if (FileType != "ods" && FileType != "csv" && FileType != "xls" && FileType != "xlsx") {
        showNotification("Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
        return()
      }

      # Read in the data using the appropriate tool
      ifelse(
        FileType == "ods",
        values$org_data <- read_ods(input$file1$datapath),
        ifelse(
          FileType == "csv",
          values$org_data <- read_csv(input$file1$datapath),
          ifelse(
            FileType == "xls" || FileType == "xlsx",
            values$org_data <- read_excel(input$file1$datapath),
            showNotification("Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
          )
        )
      )
    })

    # Draw the data table (list of analyte values)
    output$contents <- renderDataTable({
      req(values$df_l)
      datatable(
        values$df_l %>% filter(name == input$state),
        options = list(paging = FALSE, scrollY = "20vh"),
        rownames = TRUE
      )
    })

    # Select whether to report for the current analyte or all analytes
    output$btn2 <- renderUI({
      req(values$df_l)
      radioButtons(
        session$ns("report"),
        h3(
          "Generate report",
          style = "font-weight:bold;"
        ),
        c(
          "The current display" = "current",
          "All data" = "data"
        )
      )
    })

    # Button for generating the report
    output$click1 <- renderUI({
      req(values$df_l)
      downloadButton(
        session$ns("generate_report"),
        "Click to report"
      )
    })

    # Code to generate the report PDF
    output$generate_report <- downloadHandler(
      filename = "OpenUCL_Report_UCL.pdf",
      content = function(file) {
        tempReport <- file.path(
          tempdir(),
          "UCLReportRev9.Rmd"
        )
        file.copy(
          "UCLReportRev9.Rmd",
          tempReport,
          overwrite = TRUE
        )
        tmp <- split(values$sum_stats, values$sum_stats$name)

        # Choose one or many analytes
        if (input$report == "current") {
          names <- input$state
        } else {
          names <- names(tmp)
        }

        # Details for printing
        params <- list(
          type = input$report,
          data = tmp[names],
          title = input$title,
          filename = input$file1$name,
          dropdown = input$state,
          my_qqplot = values$my_qqplot[names],
          my_qqplotlog = values$my_qqplotlog[names],
          my_boxplot = values$my_boxplot[names],
          my_hist = values$my_hist[names],
          my_boxplotlog = values$my_boxplotlog[names],
          my_histlog = values$my_histlog[names]
        )

        rmarkdown::render(
          tempReport,
          output_file = file,
          params = params,
          envir = new.env(parent = globalenv())
        )
      }
    )

    # Calculate all the stats when the "apply and calculate" button is pressed
    observeEvent(input$go, {
      if (is.null(input$file1)) {
        showNotification("Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
        return()
      }

      # Determine File Type and return emptyhanded if not valid for our purposes - avoids ugly crashes if an unexpected file is selected
      FileType <- tolower(tools::file_ext(input$file1$datapath))
      if (FileType != "ods" && FileType != "csv" && FileType != "xls" && FileType != "xlsx") {
        showNotification("That data file is not of a recognised type. Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
        return()
      }

      # Convert values in accordance with the selected method for managing non detects
      if (input$btn1 == "zero") {
        values$df_data <- values$org_data %>% mutate(across(where(is.character), ~ as.numeric(replace(., grepl("<", .), 0))))
      } else if (input$btn1 == "half") {
        values$df_data <- values$org_data %>% mutate(across(where(is.character), ~ as.numeric(ifelse(grepl("<", .), parse_number(.) / 2, .))))
      } else if (input$btn1 == "same") {
        values$df_data <- values$org_data %>% mutate(across(where(is.character), parse_number))
      }

      # Nominated guideline value (optional). Blank, zero or negative = not used.
      gv <- input$guideline
      values$guideline <- if (is.null(gv) || is.na(gv) || gv <= 0) NA_real_ else gv

      # Collate the data
      values$df_l <- pivot_longer(values$df_data, cols = everything())
      values$df_l <- values$df_l[complete.cases(values$df_l), ]

      # Calculate statistical parameters
      values$sum_stats <- values$df_l %>%
        group_by(name) %>%
        summarise(
          # DESCRIPTIVE STATS
          n = sum(!is.na(value)),
          min = min(value),
          max = max(value),
          range = max - min,
          mean = round(mean(value), 5),
          gm = round((gm_mean(value)), 5),
          median = median(value),
          # QUARTILES (Q2 = median, Q4 = maximum)
          `Q1 (25th percentile)` = round(unname(quantile(value, 0.25)), 5),
          `Q2 (50th percentile)` = round(unname(quantile(value, 0.50)), 5),
          `Q3 (75th percentile)` = round(unname(quantile(value, 0.75)), 5),
          `Q4 (100th percentile)` = round(unname(quantile(value, 1.00)), 5),
          `standard deviation (sd)` = round((sd(value)), 5),
          `standard error of mean (sem)` = round((sd(value) / sqrt(n())), 5),
          `coeficient of variation (cv)` = round((sd(value) / mean(value)), 5),
          skewness = round((skewness(value)), 5),
          # LOG TRANSFORMED STATS
          `Log min` = round((min(log(value))), 5),
          `Log max` = round((max(log(value))), 5),
          `Log mean` = round((mean(log(value))), 5),
          `Log sd` = round((sd(log(value))), 5),
          # NORMALITY TESTS
          `Shapiro-Wilks Value (raw)` = ifelse(range == 0, NA, round((shapiro.test(value)$statistic), 5)),
          `Shapiro-Wilks p (raw)` = ifelse(range == 0, NA, round((shapiro.test(value)$p.value), 5)),
          `Shapiro-Wilks Value (log)` = ifelse(range == 0, NA, round((shapiro.test(log(value))$statistic), 5)),
          `Shapiro-Wilks p (log)` = ifelse(range == 0, NA, round((shapiro.test(log(value))$p.value), 5)),
          # UPPER CONFIDENCE LIMITS
          `Confidence Level (%)` = input$confidence,
          `Students t UCL` = ifelse(range == 0, NA, round((tidy(t.test(value, conf.level = values$conf, alternative = "less"))$conf.high), 5)),
          `Lands HUCL` = ifelse(range == 0, NA, Land_HUCL(value, values$conf)),
          `Zou UCL` = ifelse(range == 0, NA, Zou_UCL(value, values$conf))
        ) %>%

        # Some additional mutated calculations
        mutate(
          `Tchebichef (Chebyshev) UCL` = round((mean + (`standard error of mean (sem)` * (sqrt((1 / values$alpha) - 1)))), 5),
          # MISCELLANEOUS STATS
          `CV High` = `coeficient of variation (cv)` > 1.0,
          `Normality Raw Data` = ifelse(`Shapiro-Wilks p (raw)` <= 0.05, "FALSE", "TRUE"),
          `Normality Log Data` = ifelse(`Shapiro-Wilks p (log)` <= 0.05, "FALSE", "TRUE"),
          `Critical t (95%) 2 Sided` = round(((qt(1 - (0.05 / 2), n - 1))), 5),
          `Margin of Error (MoE)` = round((`Critical t (95%) 2 Sided` * `standard error of mean (sem)`), 5),
          `z score (max value)` = (max - mean) / `standard deviation (sd)`,
          `Max Probable Error (MPE%)` = round(((`Margin of Error (MoE)` / mean) * 100), 5),
          `Relative Standard Deviation (%RSD)` = (100 * `standard deviation (sd)`) / abs(mean),
          # UCL SUPPORT DATA (only populated when a Nominated Guideline Value is entered)
          `Nominated Guideline Value` = values$guideline,
          `250% of Guideline` = values$guideline * 2.5,
          `250% Guideline vs Max` = case_when(
            is.na(`250% of Guideline`) ~ NA_character_,
            `250% of Guideline` > `Q4 (100th percentile)` ~ "OK",   # OK only if 250% of guideline exceeds Q4
            TRUE ~ "FAIL"
          ),
          `50% of Guideline` = values$guideline * 0.5,
          `50% Guideline vs SD` = case_when(
            is.na(`50% of Guideline`) ~ NA_character_,
            `50% of Guideline` > `standard deviation (sd)` ~ "OK",  # OK only if 50% of guideline exceeds SD
            TRUE ~ "FAIL"
          ),
          empty_cell1 = "",
          empty_cell2 = "",
          empty_cell3 = ""
        ) %>%

        # Rounding for presentation
        mutate(across(where(is.numeric), round, 3))

      # Show first analyte by default
      values$show_stats <- values$sum_stats %>%
        filter(name == input$state) %>%
        select(-1)
    })

    # Change to the newly selected analyte when chosen from the drop down list
    observeEvent(input$state, {
      req(input$state, values$sum_stats)
      values$show_stats <- values$sum_stats %>%
        filter(name == input$state) %>%
        select(-1)
    })

    # Display output table for first column
    output$column1 <- renderText({
      req(values$sum_stats)
      names <- names(values$show_stats)
      values1 <- unlist(values$show_stats)

      # DESCRIPTIVE STATS: n to median (values 1 - 7) and sd to skewness (12 - 15)
      desc_rows <- c(1:7, 12:15)
      text1 <- sprintf(
        '<table class="w3-table-all notranslate">
        <tbody>
        <tr><h4 style = "font-weight : bold;">Descriptive Stats : </h4></tr>
        %s
        </tbody></table><br/>',
        paste0(
          sprintf(
            '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
            names[desc_rows],
            values1[desc_rows]
          ),
          collapse = "\n"
        )
      )

      # QUANTILES: Q1 - Q4 (values 8 - 11), their own group under Descriptive Stats
      text1q <- sprintf(
        '<table class="w3-table-all notranslate">
        <tbody>
        <tr><h4 style = "font-weight : bold;">Quantiles : </h4></tr>
        %s
        </tbody></table><br/>',
        paste0(
          sprintf(
            '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
            names[8:11],
            values1[8:11]
          ),
          collapse = "\n"
        )
      )

      # Set up values 16 - 19: LOG TRANSFORMED STATS
      text2 <- sprintf(
        '<table class="w3-table-all notranslate">
        <tbody>
        <tr><h4 style = "font-weight : bold;">Log transformed stats : </h4></tr>
        %s
        </tbody></table><br/>',
        paste0(
          sprintf(
            '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
            names[16:19],
            values1[16:19]
          ),
          collapse = "\n"
        )
      )

      HTML(paste0(text1, text1q, text2, collapse = "<br/>"))
    })

    # Structure for second column of results
    output$column2 <- renderText({
      req(values$sum_stats)
      names <- names(values$show_stats)
      values1 <- unlist(values$show_stats)

      # NORMALITY TESTS (values 20 - 23), shown at the top of the second column
      text0 <- sprintf(
        '<table class="w3-table-all notranslate">
        <tbody>
        <tr><h4 style = "font-weight : bold;">Normality Tests : </h4></tr>
        %s
        </tbody></table><br/>',
        paste0(
          sprintf(
            '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
            names[20:23],
            values1[20:23]
          ),
          collapse = "\n"
        )
      )

      # Display UCLs
      text1 <- sprintf(
        '<table class="w3-table-all notranslate">
        <tbody>
        <tr><h4 style = "font-weight : bold;">UCLs : </h4></tr>
        %s
        </tbody></table><br/>',
        paste0(
          sprintf(
            '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
            names[24:28],
            values1[24:28]
          ),
          collapse = "\n"
        )
      )

      # Structure for MISCELLANEOUS STATS
      text2 <- sprintf(
        '<table class="w3-table-all notranslate">
        <tbody>
        <tr><h4 style = "font-weight : bold;">Other: </h4></tr>
        %s
        </tbody></table><br/>',
        paste0(
          sprintf(
            '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
            names[29:36],
            values1[29:36]
          ),
          collapse = "\n"
        )
      )

      # Structure for UCL SUPPORT DATA (values 37 - 41). Only shown when a
      # Nominated Guideline Value has been entered.
      text3 <- ""
      if (!is.na(values1[37])) {
        text3 <- sprintf(
          '<table class="w3-table-all notranslate">
          <tbody>
          <tr><h4 style = "font-weight : bold;">UCL Support Data: </h4></tr>
          %s
          </tbody></table><br/>',
          paste0(
            sprintf(
              '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
              names[37:41],
              values1[37:41]
            ),
            collapse = "\n"
          )
        )
      }

      HTML(paste0(text0, text1, text2, text3, collapse = "<br/>"))
    })

    # Analyte selection dropdown
    output$dropdown1 <- renderUI({
      if (is.null(input$file1)) {
        val <- ""
      } else {
        val <- names(values$org_data)
      }
      selectInput(session$ns("state"), "", val)
    })

    output$value <- renderText({
      req(values$sum_stats)
      input$state
    })

    # Display the selected analyte
    output$title <- renderText({
      req(input$state, values$df_l)
      input$title
    })

    # Plots
    output$qq_plot <- renderPlot({
      req(input$state, values$df_l)
      data <- split(values$df_l, values$df_l$name)

      # Plot1
      values$my_qqplot <- lapply(
        data,
        function(x) {
          ggplot(x, mapping = aes(sample = value)) +
            stat_qq_band(alpha = 0.5) +
            stat_qq_line() +
            stat_qq_point() +
            theme_linedraw() +
            labs(
              title = "Q-Q Plot Raw Data", x = "Theoretical Quantiles", y = "Sample Quantiles"
            )
        }
      )

      # Plot2
      values$my_qqplotlog <- lapply(data, function(x) {
        ggplot(x, mapping = aes(sample = log(value))) +
          stat_qq_band(alpha = 0.5) +
          stat_qq_line() +
          stat_qq_point() +
          theme_linedraw() +
          labs(title = "Q-Q Plot Log Data", x = "Theoretical Quantiles", y = "Sample Quantiles")
      })

      # Plot3 - Raincloud Box & Whisker plot (raw data), with optional guideline line
      # and optional UCL lines (selected via the ucl_lines check boxes)
      gv <- values$guideline
      ucl_sel <- input$ucl_lines
      # Selected UCL values for one analyte (NULL when none are ticked).
      # Shared by the raw and log Box & Whisker plots.
      get_ucl_vals <- function(nm) {
        ucl_vals <- NULL
        if (length(ucl_sel) > 0 && !is.null(values$sum_stats)) {
          stats_row <- values$sum_stats[values$sum_stats$name == nm, , drop = FALSE]
          if (nrow(stats_row) == 1) {
            ucl_vals <- vapply(ucl_sel, function(col) as.numeric(stats_row[[col]]), numeric(1))
            names(ucl_vals) <- ucl_sel
          }
        }
        ucl_vals
      }

      values$my_boxplot <- lapply(data, function(x) {
        nm <- unique(x$name)
        raincloud_box(x$value, nm, "Box & Whisker Plot", "Concentration", gv, get_ucl_vals(nm))
      })

      # Plot4 - Histogram with density curve (raw data)
      values$my_hist <- lapply(data, function(x) {
        hist_density(x$value, "Histogram Plot", "Concentration")
      })

      # Plot5 - Raincloud Box & Whisker plot of the data on a log10 Y axis, with the
      # same optional guideline and UCL lines as Plot3
      # (zero values, e.g. non-detects set to zero, cannot go on a log axis and are dropped)
      values$my_boxplotlog <- lapply(data, function(x) {
        nm <- unique(x$name)
        x <- x %>% filter(value > 0)
        raincloud_box(x$value, nm, "Box & Whisker Plot Log Data", "Concentration (log scale)",
                      gv, get_ucl_vals(nm), log_scale = TRUE)
      })

      # Plot6 - Histogram with density curve (log transformed data)
      # (zero values cannot be log transformed and are dropped)
      values$my_histlog <- lapply(data, function(x) {
        x <- x %>% filter(value > 0)
        hist_density(log(x$value), "Histogram Plot Log Data", "Log Concentration")
      })

      # Layout: left column = raw data plots, right column = log data plots
      #   Q-Q Plot Raw Data       | Q-Q Plot Log Data
      #   Box & Whisker Plot      | Box & Whisker Plot Log Data
      #   Histogram Plot          | Histogram Plot Log Data
      grid.arrange(
        values$my_qqplot[[input$state]], values$my_qqplotlog[[input$state]],
        values$my_boxplot[[input$state]], values$my_boxplotlog[[input$state]],
        values$my_hist[[input$state]], values$my_histlog[[input$state]],
        ncol = 2,
        top = textGrob(paste0(" "))
      )
    })
  })
}
