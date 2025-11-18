###  TESLA stock app ###
## Jeremy Trinidad ##

##### NOTE TO USER #####
## In order for this app to run please do the following 
#1 create a folder and save this R file to it
#2 put the 'credentials' and 'TSLA' csv files also in this folder
#3 create a 'www' FOLDER and place in the folder from #1
#4 in the 'www' folder you should place the 'skull' file
#5 Go to 'Session' and set working directory to the folder from #1
#6 now you should be able to run this app
#7 for easy logins I created a username: abc and password: 123

library(shiny)
library(shinymanager)
library(shinycssloaders)
library(bslib)
library(ggplot2)
library(plotly)
library(dplyr)
library(lubridate)
library(readr)
library(DT)

# Credentials

load_credentials <- function(path = "credentials.csv") {
  if (file.exists(path)) {
    readr::read_csv(path, show_col_types = FALSE) %>%
      mutate(admin = as.logical(admin))
  } else {
    tibble::tibble(user = "demo", password = "demo", admin = TRUE)
  }
}
credentials_df <- load_credentials()


# Data

tsla_raw <- readr::read_csv("TSLA.csv", show_col_types = FALSE) %>%
  mutate(Date = lubridate::dmy(Date))

stopifnot(inherits(tsla_raw$Date, "Date"))

tsla <- tsla_raw %>%
  mutate(
    weekday = weekdays(Date),
    oc_diff = Close - Open,
    oc_diff_abs = abs(oc_diff),
    range_rel = (High - Low) / pmax(Open, 1e-9),
    ret_close = Close / dplyr::lag(Close) - 1,
    vol_log = log(Volume + 1)
  ) %>%
  arrange(Date)

date_min <- min(tsla$Date, na.rm = TRUE)
date_max <- max(tsla$Date, na.rm = TRUE)

roll_mean <- function(x, n) stats::filter(x, rep(1/n, n), sides = 1)

tsla <- tsla %>%
  mutate(
    ma5 = as.numeric(roll_mean(Close, 5)),
    ma20 = as.numeric(roll_mean(Close, 20)),
    ma5_slope = ma5 - dplyr::lag(ma5),
    ma20_slope = ma20 - dplyr::lag(ma20),
    drop_next  = as.integer(dplyr::lead(Close) < Close)
  )


# Raw UI - before shinymgr wraps it up at login

raw_ui <- navbarPage(
  title = div(class = "brand-row",
              tags$img(src = "skull.svg", height = "28", alt = "skull"),
              span("Never Buy a Tesla")),
  id = "mainnav",
  header = tagList(
    tags$head(
      tags$title("Never Buy a Tesla"),
      tags$style(HTML("
        .brand-row { display:flex; align-items:center; gap:14px; }
        .warn-box { background:#2b0000; border:1px solid #cc0000; color:#ffcccc; padding:12px; border-radius:8px; }
        .good-box { background:#002b00; border:1px solid #00aa44; color:#ccffcc; padding:12px; border-radius:8px; }
        .kpi { font-size:1.1rem; font-weight:600; }
      "))
    )
  ),
  
  tabPanel("Dashboard",
           sidebarLayout(
             sidebarPanel(
               dateRangeInput(
                 "daterange", "Select time period:",
                 start = date_min, end = date_max,
                 min = date_min, max = date_max,
                 format = "yyyy-mm-dd", startview = "year", autoclose = TRUE
               ),
               dateInput(
                 "asof_date", "As-of date (for next-day drop warning):",
                 value = date_max, min = date_min, max = date_max,
                 format = "yyyy-mm-dd", startview = "year", autoclose = TRUE
               ),
               hr(),
               checkboxInput("show_ma", "Show 20-day moving average", TRUE),
               checkboxInput("show_points", "Show daily markers", FALSE),
               hr(),
               sliderInput("warn_thr", "Drop-risk warning threshold (%)",
                           min = 10, max = 90, value = 60, step = 1),
               hr(),
               tags$div(
                 style = "font-size: 0.9em; color: #ddd; background: #1b1b1b;
                 border-radius: 8px; padding: 8px; margin-top: 10px;",
                 tags$b("Definitions:"),
                 tags$ul(
                   tags$li(tags$b("As-of date:"), 
                           " The trading day you want the model to analyze."),
                   tags$li(tags$b("Drop-risk warning threshold (%):"),
                           " The probability level at which the app issues a warning of a next-day price drop.")
                 )
               ),
               width = 3
             ),
             mainPanel(
               h3("Key Answers"),
               fluidRow(
                 column(6, withSpinner(DTOutput("kpi_table"))),
                 column(6, withSpinner(uiOutput("warning_box")))
               ),
               hr(),
               h3("Price Over Time"),
               withSpinner(plotlyOutput("price_plot", height = "420px")),
               hr(),
               h3("Units Traded Per Day"),
               withSpinner(plotlyOutput("volume_plot", height = "320px"))
             )
           )
  ),
  
  tabPanel("Buy / Sell (Simulation)",
           fluidRow(
             column(4,
                    h4("New Order"),
                    selectInput("side", "Side", c("Buy","Sell")),
                    numericInput("qty", "Quantity (shares)", 10, min = 1, step = 1),
                    dateInput("trade_date", "Trade Date", value = date_max, min = date_min, max = date_max),
                    actionButton("place_order", "Place Order"),
                    br(), br(),
                    helpText("This is a local simulation with CSV persistence only. No real trading is executed.")
             ),
             column(8,
                    h4("Portfolio & Orders"),
                    withSpinner(DTOutput("orders_tbl")),
                    br(),
                    withSpinner(DTOutput("position_tbl"))
             )
           )
  ),
  
  tabPanel("About",
           h4("Notes & Disclaimers"),
           tags$ul(
             tags$li("This app is for education and demonstration only; it is not financial advice."),
             tags$li("Current Login uses is a demo only; it is not secure."),
             tags$li("Current Login uses is a demo only; it is not secure."),
             tags$li("Next-day drop warning uses a simple logistic regression over historical features."),
             tags$li("And seriously, Tesla?  Please consider another stock.")
           ),
           hr(),
           h4("How this Model Works"),
           tags$ul(
             tags$li("The model looks at Tesla’s daily stock data from 2010 to 2022 — e.g., opening and closing prices, highs and lows, and trading volume."),
             tags$li("It uses or 'learns' patterns in the historical data (logistic regression)."),
             tags$li("When you choose an 'As-of date', the app uses the stock’s past few days to predict whether the price is likely to drop on the following day."),
             tags$li("The slider labeled 'Drop-risk warning threshold (%)' lets you decide how cautious you want the model to be. For example:"),
             tags$ul(
               tags$li("If you set it low (e.g., 30%), you’ll see more frequent warnings — the model flags small risks."),
               tags$li("If you set it high (e.g., 80%), you’ll only see a warning if the model is confident a drop is coming.")
             ),
             tags$li("The result box tells you the model’s prediction of a 'next-day drop' and whether it crosses your chosen threshold."),
           ),
           hr(),
           h4("Definitions"),
           tags$ul(
             tags$li(tags$b("As-of date:"), 
                     " The trading day you want to analyze for next-day price movement predictions."),
             tags$li(tags$b("Drop-risk warning threshold (%):"), 
                     " The probability cutoff for showing a price-drop warning. 
             For example, if set to 60%, the app alerts when the predicted chance 
             of a next-day price drop exceeds 60%.")
           )
  )
)
my_labels <- shinymanager::set_labels(
  language = "en",
  "Please authenticate" = "Login",
  "Username"            = "Username",
  "Password"            = "Password",
  "Login"               = "Login"
)

ui <- shinymanager::secure_app(
  raw_ui,
  theme = bslib::bs_theme(version = 5, bootswatch = "darkly"),
  labels = my_labels,
  tags_top = tags$div(
    style = "text-align:center; margin: 20px 0 10px; color:#e0e0e0;",
    tags$h4("DEMO VERSION ONLY – NOT SECURE"),
    tags$h6("enter sample username and password"),
  ),
  background = "#f8f8f8"
)


# Server

server <- function(input, output, session) {
  
  auth <- shinymanager::secure_server(
    check_credentials = shinymanager::check_credentials(credentials_df)
  )
  
  `%||%` <- function(a, b) if (is.null(a)) b else a
  
  observe({
    isolate({
      updateDateRangeInput(
        session, "daterange",
        start = date_min, end = date_max,
        min = date_min, max = date_max
      )
      updateDateInput(
        session, "asof_date",
        value = date_max, min = date_min, max = date_max
      )
    })
  })
  
  # Date and range 'reactive'
  data_range <- reactive({
    req(input$daterange)
    if (any(is.na(input$daterange))) {
      return(tsla %>% filter(Date >= date_min, Date <= date_max))
    }
    d <- tsla %>% filter(Date >= input$daterange[1], Date <= input$daterange[2])
    validate(need(nrow(d) > 0, "No data in selected range."))
    d
  })
  
  # KPIs
  kpi_df <- reactive({
    d <- data_range()
    hi_row   <- d[which.max(d$Close), ]
    lo_row   <- d[which.min(d$Close), ]
    diff_row <- d[which.max(d$oc_diff_abs), ]
    tibble::tibble(
      Metric  = c("Highest Close", "Lowest Close", "Biggest |Open-Close|"),
      Date    = c(hi_row$Date, lo_row$Date, diff_row$Date),
      Weekday = c(hi_row$weekday, lo_row$weekday, diff_row$weekday),
      Value   = c(hi_row$Close, lo_row$Close, diff_row$oc_diff_abs)
    )
  })
  
  output$kpi_table <- renderDT({
    kpi_df() %>%
      mutate(Date = as.character(Date), Value = round(as.numeric(Value), 2)) %>%
      as.data.frame() %>%
      datatable(rownames = FALSE, options = list(dom = "t", ordering = FALSE),
                class = "compact stripe hover")
  })
  
  # Next-day drop prediction
  pred_obj <- reactive({
    asof <- input$asof_date
    
    # this ensures the use of all data up to the as-of date and computes features on the multi-row frame
    df <- tsla %>% arrange(Date) %>% filter(Date <= asof)
    
    df_feat <- df %>%
      mutate(
        ret1    = (Close - Open) / pmax(Open, 1e-9),
        vol_chg = vol_log - dplyr::lag(vol_log),      
        hi_lo   = (High - Low) / pmax(Open, 1e-9)
      )
    
    # Training data set
    train <- df_feat %>%
      filter(!is.na(drop_next)) %>%
      filter(complete.cases(ret1, vol_chg, hi_lo, ma5_slope, ma20_slope, drop_next))
    
    if (nrow(train) < 50) {
      return(list(prob = NA_real_, msg = "Insufficient data to train model.", warn = FALSE))
    }
    
    fit <- glm(drop_next ~ ret1 + hi_lo + vol_chg + ma5_slope + ma20_slope,
               data = train, family = binomial())
    
    # 'As of' date which is row after features computed
    today_row <- df_feat %>% filter(Date == asof)
    if (nrow(today_row) != 1) {
      return(list(prob = NA_real_, msg = "As-of date not found.", warn = FALSE))
    }
    
    needed <- c("ret1","hi_lo","vol_chg","ma5_slope","ma20_slope")
    if (!all(complete.cases(today_row[, needed]))) {
      return(list(prob = NA_real_,
                  msg = "As-of date too early for 20-day MA or volume change.",
                  warn = FALSE))
    }
    
    p <- predict(fit, newdata = today_row, type = "response")[[1]]
    thr <- (input$warn_thr %||% 60) / 100    # default to 60% if NULL
    list(prob = p,
         msg   = sprintf("P(next-day drop) = %.1f%%", 100*p),
         warn  = is.finite(p) && p >= thr)
  })
  
  output$warning_box <- renderUI({
    p <- pred_obj()
    if (is.na(p$prob)) {
      div(class = "warn-box", paste("Model status:", p$msg))
    } else if (p$warn) {
      div(class = "warn-box", tags$b("⚠️ Warning: Elevated risk of a next-day price drop."), br(), p$msg)
    } else {
      div(class = "good-box", tags$b("✅ No elevated drop risk per simple model."), br(), p$msg)
    }
  })
  
  # Plots
  output$price_plot <- renderPlotly({
    d <- data_range()
    g <- ggplot(d, aes(Date, Close)) + geom_line() +
      labs(x = NULL, y = "Close", title = "TSLA Closing Price (with optional MA20)") +
      theme_minimal()
    if (isTRUE(input$show_points)) g <- g + geom_point(alpha = 0.5)
    if (isTRUE(input$show_ma))     g <- g + geom_line(aes(y = ma20), linetype = "dashed")
    ggplotly(g, dynamicTicks = TRUE) %>% layout(legend = list(orientation = "h"))
  })
  
  output$volume_plot <- renderPlotly({
    d <- data_range()
    g <- ggplot(d, aes(Date, Volume)) + geom_col() +
      labs(x = NULL, y = "Volume", title = "Daily Units Traded") +
      theme_minimal()
    ggplotly(g, dynamicTicks = TRUE)
  })
  
  # Buy and or Sell
  orders_path <- file.path(getwd(), "orders.csv")
  
  init_orders_df <- tibble::tibble(
    user  = character(),
    date  = as.Date(character()),
    side  = character(),
    qty   = double(),
    price = double()
  )
  
  read_orders <- function() {
    if (!file.exists(orders_path)) return(init_orders_df)
    suppressWarnings(
      readr::read_csv(
        orders_path, show_col_types = FALSE,
        col_types = readr::cols(
          user  = readr::col_character(),
          date  = readr::col_date(),
          side  = readr::col_character(),
          qty   = readr::col_double(),
          price = readr::col_double()
        )
      )
    ) %>% dplyr::mutate(date = as.Date(date))
  }
  
  orders_rv <- reactiveVal(read_orders())
  
  observeEvent(input$place_order, {
    # validate inputs early
    req(input$trade_date, input$qty, input$side)
    qty <- suppressWarnings(as.numeric(input$qty))
    validate(need(is.finite(qty) && qty > 0, "Quantity must be a positive number."))
    
    tdate <- as.Date(input$trade_date)
    px <- tsla$Close[match(tdate, tsla$Date)]
    validate(need(!is.na(px), "Selected trade date not in data."))
    
    safe_user <- tryCatch(shinymanager::reactiveValues_to_list(auth)$user,
                          error = function(e) NA_character_)
    if (is.na(safe_user) || !nzchar(safe_user)) safe_user <- "demo"
    
    newrow <- tibble::tibble(
      user  = as.character(safe_user),
      date  = tdate,
      side  = as.character(input$side),
      qty   = qty,
      price = as.numeric(px)
    )
    
    out <- dplyr::bind_rows(orders_rv(), newrow)
    
    # this updates the reactive so the UI refreshes
    orders_rv(out)
    
    ok <- tryCatch({
      readr::write_csv(out, orders_path)
      TRUE
    }, error = function(e) {
      showNotification(paste("Could not write orders.csv:", e$message), type = "error", duration = 6)
      FALSE
    })
    
    if (ok) showNotification("Order recorded.", type = "message", duration = 2)
  })
  
  output$orders_tbl <- renderDT({
    orders_rv() %>%
      dplyr::arrange(dplyr::desc(date)) %>%
      dplyr::mutate(value = qty * price) %>%
      DT::datatable(rownames = FALSE, options = list(pageLength = 8))
  })
  
  output$position_tbl <- renderDT({
    df <- orders_rv()
    if (nrow(df) == 0) {
      return(DT::datatable(tibble::tibble(Message = "No orders yet"), options = list(dom = "t")))
    }
    pos <- df %>%
      dplyr::mutate(qty_signed = ifelse(side == "Buy", qty, -qty)) %>%
      dplyr::group_by(user) %>%
      dplyr::summarize(
        position = sum(qty_signed),
        avg_cost = ifelse(sum(qty_signed) != 0,
                          sum(qty_signed * price) / sum(qty_signed), NA_real_),
        .groups = "drop"
      ) %>%
      dplyr::mutate(last_close = tsla$Close[nrow(tsla)],
                    mtm_value = position * last_close)
    DT::datatable(pos, rownames = FALSE, options = list(dom = "t"))
  })
}

shinyApp(ui, server)
