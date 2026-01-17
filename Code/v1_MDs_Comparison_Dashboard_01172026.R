library(easypackages)
libraries("readxl", "dplyr", "stringdist", "tidyr", "writexl", "hms", "stringr", "table1", "janitor", "purrr", "openxlsx", 
          "shiny", "bslib", "plotly", "DT", "lubridate", "scales", "randomNames", "ggplot2")

names = randomNames(50)

df1 = data.frame(
  DeliveryRoute_Simple = sample(c("Cesarean", "Vaginal"), size = 20000, replace = TRUE),
  DeliveryDate = as.Date(
    sample(
      seq(as.Date("2023-01-01"),
          as.Date("2026-01-01"),
          by = "day"),
      size = 20000,
      replace = TRUE
    )),
  DeliveringMd_Simple = sample(names, size = 20000, replace = TRUE),
  NTSV_Simple = sample(c("Yes", "No"), size = 20000, replace = TRUE)
) %>%
  group_by(DeliveringMd_Simple) %>%
  filter(sum(NTSV_Simple == "Yes", na.rm = TRUE) >= 25) %>%
  ungroup()


#=====================Shiny App=================================


period_start <- function(d, period = c("Monthly", "Quarterly", "Annual")) {
  period <- match.arg(period)
  unit <- switch(period,
                 "Monthly"   = "month",
                 "Quarterly" = "quarter",
                 "Annual"    = "year")
  floor_date(d, unit = unit)
}

# Pretty period label for x-axis / tables
period_label <- function(period_start_date, period = c("Monthly", "Quarterly", "Annual")) {
  period <- match.arg(period)
  if (period == "Monthly") {
    format(period_start_date, "%Y-%m")
  } else if (period == "Annual") {
    format(period_start_date, "%Y")
  } else {
    # Quarterly label like 2025-Q3
    paste0(year(period_start_date), "-Q", quarter(period_start_date))
  }
}

# -----------------------------
# UI
# -----------------------------
ui <- page_sidebar(
  title = "MD Report Dashboard",
  sidebar = sidebar(
    dateInput(
      "start_date",
      "Start",
      value = as.Date("2025-01-01")
    ),
    div(style = "text-align:left;", "to"),
    dateInput(
      "end_date",
      "End",
      value = as.Date("2025-12-31")
    ),
    
    # If you truly want ONLY date range as input:
    #  - remove this selectInput
    #  - and in server(), auto-choose period based on range span.
    selectInput(
      inputId = "period",
      label = "View by",
      choices = c("Monthly", "Quarterly", "Annual"),
      selected = "Monthly"
    ),
    
    hr(),
    helpText("Everything updates based on the selected date range.")
  ),
  
  # Main layout
  layout_columns(
    # KPI cards row
    card(
      layout_columns(
        value_box(title = "Cesarean NTSV Deliveries", value = textOutput("kpi_c_ntsv")),
        value_box(title = "Total NTSV Deliveries", value = textOutput("kpi_total_ntsv")),
        value_box(title = "Cesarean NTSV Delivery Rate", value = textOutput("kpi_c_ntsv_rate")),
        value_box(title = "NTSV Delivery Rate", value = textOutput("kpi_ntsv_rate"))
      )
    ),
    col_widths = c(12)
  ),
  
  layout_columns(
    # Leaderboard
    card(
      card_header("Leaderboard: Top 10 MDs (by  NTSV C-Section Rates)"),
      DTOutput("leaderboard")
    ),
    # NTSV deliveries chart + table
    card(
      card_header("NTSV C-Section Rates Over Time"),
      plotOutput("ntsv_bar", height = 1000),
      hr(),
      DTOutput("ntsv_table")
    ),
    card(
      card_header("Top 10 MDs Over Time"),
      plotOutput("top10_trend", height = 500)
    ),
    card(
      card_header("MD (Top 10) Analysis"),
      layout_columns(
        selectInput("rep_pick", "Choose MD (from Top 10):", choices = NULL),
        selectInput(
          "rep_metric",
          "Metric:",
          choices = c(
            "Cesarean Deliveries" = "c_ntsv_amount",
            "Total NTSV Deliveries"   = "total_ntsv_count",
            "Cesarean NTSV Delivery Rate"  = "c_ntsv_rates",
            "NTSV Delivery Rate"  = "ntsv_rate"
          ),
          selected = "c_ntsv_amount"
        ),
        col_widths = c(3, 3)
      ),
      hr(),
      
      plotOutput("rep_trend", height = 560),
      hr(),
      DTOutput("rep_table")
    ),
    col_widths = c(5, 7)
  )
)

# -----------------------------
# Server
# -----------------------------
server <- function(input, output, session) {
  
  # Filter by date range
  filtered_df <- reactive({
    req(input$start_date, input$end_date)
    
    df1 %>%
      filter(DeliveryDate >= input$start_date, DeliveryDate <= input$end_date)
  })
  
  # Optional: auto-select period based on range (if you remove selectInput)
  # auto_period <- reactive({
  #   days <- as.integer(input$daterange[2] - input$daterange[1])
  #   if (days <= 120) "Monthly" else if (days <= 730) "Quarterly" else "Annual"
  # })
  
  # KPI computations
  output$kpi_c_ntsv <- renderText({
    df <- filtered_df()
    comma(sum(df$NTSV_Simple == "Yes" & df$DeliveryRoute_Simple == "Cesarean"))
  })
  
  output$kpi_total_ntsv <- renderText({
    df <- filtered_df()
    comma(sum(df$NTSV_Simple == "Yes"))
  })
  
  output$kpi_c_ntsv_rate <- renderText({
    df <- filtered_df()
    percent(sum(df$NTSV_Simple == "Yes" & df$DeliveryRoute_Simple == "Cesarean")/sum(df$NTSV_Simple == "Yes"), accuracy = 0.1)
  })
  
  output$kpi_ntsv_rate <- renderText({
    df <- filtered_df()
    percent(mean(df$NTSV_Simple == "Yes"), accuracy = 0.1)
  })
  
  # Leaderboard: Top 10 MDs by total $ amount
  leaderboard_df <- reactive({
    df <- filtered_df()
    
    df %>%
      group_by(DeliveringMd_Simple) %>%
      summarise(
        c_ntsv = sum(NTSV_Simple == "Yes" & DeliveryRoute_Simple == "Cesarean"),
        total_ntsv  = sum(NTSV_Simple == "Yes"),
        c_ntsv_rates = c_ntsv/total_ntsv,
        ntsv_rate = mean(NTSV_Simple == "Yes"),
        .groups = "drop"
      ) %>%
      arrange(desc(c_ntsv_rates)) %>%
      slice_head(n = 10) 
  })
  
  output$leaderboard <- renderDT({
    datatable(
      leaderboard_df(),
      rownames = FALSE,
      options = list(pageLength = 10, dom = "tip"),
      colnames = c("MDs", "Cesarean NTSV Deliveries", "Total NTSV Deliveries", "Cesarean NTSV Delivery Rate", "NTSV Delivery Rate")
    ) %>%
      formatPercentage(c("ntsv_rate", "c_ntsv_rates"), digits = 2)
  })
  
  observeEvent(leaderboard_df(), {
    top10_names <- leaderboard_df()$DeliveringMd_Simple
    
    # keep current selection if still present
    current <- isolate(input$rep_pick)
    new_sel <- if (!is.null(current) && current %in% top10_names) current else top10_names[1]
    
    updateSelectInput(session, inputId = "rep_pick", choices = top10_names, selected = new_sel)
  }, ignoreInit = F)
  
  rep_by_period <- reactive({
    df <- filtered_df()
    req(input$rep_pick)
    
    # you can reuse input$period, or add a separate input like input$rep_period
    req(input$period)
    
    df %>%
      filter(DeliveringMd_Simple == input$rep_pick) %>%
      mutate(
        period_start = period_start(DeliveryDate, input$period),
        period_lbl   = period_label(period_start, input$period)
      ) %>%
      group_by(period_start, period_lbl) %>%
      summarise(
        c_ntsv_amount = sum(NTSV_Simple == "Yes" & DeliveryRoute_Simple == "Cesarean"),
        total_ntsv_count    = sum(NTSV_Simple == "Yes"),
        c_ntsv_rates = c_ntsv_amount/total_ntsv_count,
        ntsv_rate  = ifelse(total_ntsv_count > 0, total_ntsv_count / n(), NA_real_),
        .groups = "drop"
      ) %>%
      arrange(period_start)
  })
  
  output$rep_trend <- renderPlot({
    d <- rep_by_period()
    validate(need(nrow(d) > 0, "No data for this MD in the selected range."))
    
    yvar <- input$rep_metric
    
    ggplot(d, aes(x = period_start, y = .data[[yvar]])) +
      geom_line() +
      geom_point() +
      scale_x_date(
        labels = function(x) {
          if (input$period == "Monthly") {
            format(x, "%Y-%m")
          } else if (input$period == "Annual") {
            format(x, "%Y")
          } else {
            paste0("Q", lubridate::quarter(x), " - ", lubridate::year(x))
          }
        },
        date_breaks = if (input$period == "Monthly") "1 month"
        else if (input$period == "Annual") "1 year"
        else "3 months"
      ) +
      labs(
        x = NULL,
        y = NULL,
        title = paste(input$rep_pick, "-", names(which(c(
          c_ntsv_amount = "Cesarean Deliveries",
          total_ntsv_count = "Total NTSV Deliveries",
          c_ntsv_rates = "Cesarean NTSV Delivery Rate",
          ntsv_rate = "NTSV Delivery Rate"
        ) == yvar))[1])
      ) +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$rep_table <- renderDT({
    d <- rep_by_period() %>%
      transmute(
        Period = period_lbl,
        `Cesarean Deliveries` = c_ntsv_amount,
        `Total NTSV Deliveries`  = total_ntsv_count,
        `Cesarean NTSV Delivery Rate` = c_ntsv_rates,
        `NTSV Delivery Rate`  = ntsv_rate,
      )
    
    datatable(d, rownames = FALSE, options = list(pageLength = 8, dom = "tip")) %>%
      formatPercentage(c("Cesarean NTSV Delivery Rate", "NTSV Delivery Rate"), 2)
  })
  
  top10_over_time <- reactive({
    df <- filtered_df() 
    req(input$period)
    
    top10_names <- leaderboard_df()$DeliveringMd_Simple
    
    df %>%
      filter(DeliveringMd_Simple %in% top10_names) %>%
      mutate(
        period_start = period_start(DeliveryDate, input$period),
      ) %>%
      group_by(period_start, DeliveringMd_Simple) %>%
      summarise(
        c_ntsv_amount = sum(NTSV_Simple == "Yes" & DeliveryRoute_Simple == "Cesarean"),
        total_ntsv_count    = sum(NTSV_Simple == "Yes"),
        c_ntsv_rates = c_ntsv_amount/total_ntsv_count,
        .groups = "drop"
      ) %>%
      arrange(period_start, DeliveringMd_Simple)
  })
  
  output$top10_trend <- renderPlot({
    d <- top10_over_time()
    #validate(need(nrow(d) > 0, "No data for Top 10 in the selected date range."))
    
    ggplot(d, aes(x = period_start, y = c_ntsv_rates, group = DeliveringMd_Simple, color = DeliveringMd_Simple)) +
      geom_line(linewidth = 0.9) +
      geom_point(size = 1.8) +
      scale_x_date(
        labels = function(x) {
          if (input$period == "Monthly") {
            format(x, "%Y-%m")
          } else if (input$period == "Annual") {
            format(x, "%Y")
          } else {
            paste0("Q", lubridate::quarter(x), " - ", lubridate::year(x))
          }
        },
        date_breaks = if (input$period == "Monthly") "1 month"
        else if (input$period == "Annual") "1 year"
        else "3 months"
      ) +
      labs(
        x = NULL,
        y = "NTSV Cesarean Rates",
        title = paste("Top 10 MDs – NTSV Cesarean Rates by", input$period),
        color = "MDs"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom"
      )
  })
  
  # NTSV Deliveries over time: aggregate by selected period
  ntsv_by_period <- reactive({
    df <- filtered_df()
    req(input$period)
    
    df %>%
      mutate(
        period_start = period_start(DeliveryDate, input$period),
        period_lbl   = period_label(period_start, input$period)
      ) %>%
      group_by(period_start, period_lbl) %>%
      summarise(
        c_ntsv_amount = sum(NTSV_Simple == "Yes" & DeliveryRoute_Simple == "Cesarean"),
        total_ntsv_count    = sum(NTSV_Simple == "Yes"),
        c_ntsv_rates = c_ntsv_amount/total_ntsv_count,
        ntsv_rate           = ifelse(total_ntsv_count > 0, total_ntsv_count / n(), NA_real_),
        .groups = "drop"
      ) %>%
      arrange(period_start)
  })
  
  
  
  output$ntsv_bar <- renderPlot({
    d <- ntsv_by_period()
    
    ggplot(d, aes(x = period_start, y = c_ntsv_rates)) +
      geom_col() +
      scale_x_date(
        labels = function(x) {
          if (input$period == "Monthly") {
            format(x, "%Y-%m")
          } else if (input$period == "Annual") {
            format(x, "%Y")
          } else {
            paste0("Q", lubridate::quarter(x), " - ", lubridate::year(x))
          }
        },
        date_breaks = if (input$period == "Monthly") "1 month"
        else if (input$period == "Annual") "1 year"
        else "3 months"
      ) +
      labs(
        x = NULL,
        y = "Cesarean NTSV Delivery",
        title = paste("Cesarean NTSV Delivery Rate by", input$period)
      ) +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$ntsv_table <- renderDT({
    d <- ntsv_by_period() %>%
      transmute(
        Period = period_lbl,
        `Cesarean NTSV Deliveries` = c_ntsv_amount,
        `Total NTSV Deliveries`  = total_ntsv_count,
        `Cesarean NTSV Delivery Rate` = c_ntsv_rates,
        `NTSV Rate` = ntsv_rate,
      )
    
    datatable(
      d,
      rownames = FALSE,
      options = list(pageLength = 8, dom = "tip")
    ) %>%
      formatPercentage(c("NTSV Rate", "Cesarean NTSV Delivery Rate"), 2)
  })
  
}

shinyApp(ui, server)










