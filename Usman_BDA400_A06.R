# ================================================================
# Assignment 6: Technical Analysis using R - Visualization Phase
# Interactive Portfolio Dashboard using Shiny, quantmod and ggplot2
#
# Student: Usman
# Course: REPLACE_WITH_COURSE_CODE
# Data source: Yahoo Finance (via quantmod)

# Notes:
# - This is an educational technical-analysis dashboard, not investment advice.
# - RSI and MACD are shown in separate panels because their scales differ
#   from stock prices. Moving averages and Buy/Sell markers are overlaid
#   directly on the price chart.
# ================================================================


# ---------------------------
# SECTION 1: Install and load packages
# ---------------------------

required_packages <- c(
  "shiny", "ggplot2", "quantmod", "TTR",
  "dplyr", "tidyr", "lubridate", "scales"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

invisible(lapply(required_packages, library, character.only = TRUE))


# ---------------------------
# SECTION 2: Helper functions
# ---------------------------

# Download stock data and convert it to the requested time interval.
get_stock_data <- function(symbol, start_date, end_date, timeframe) {
  symbol <- toupper(trimws(symbol))

  if (!nzchar(symbol)) {
    stop("Please enter a valid stock ticker symbol.")
  }

  raw_data <- tryCatch(
    quantmod::getSymbols(
      Symbols = symbol,
      src = "yahoo",
      from = as.Date(start_date),
      to = as.Date(end_date) + 1,
      auto.assign = FALSE,
      warnings = FALSE
    ),
    error = function(e) {
      stop(
        paste(
          "Could not download data for", symbol,
          "- check the ticker, dates, and internet connection.",
          conditionMessage(e)
        )
      )
    }
  )

  if (NROW(raw_data) == 0) {
    stop("Yahoo Finance returned no observations for this selection.")
  }

  # Aggregate daily OHLC data to weekly or monthly bars when requested.
  if (timeframe == "Weekly") {
    raw_data <- quantmod::to.weekly(
      raw_data, indexAt = "lastof", OHLC = TRUE
    )
  } else if (timeframe == "Monthly") {
    raw_data <- quantmod::to.monthly(
      raw_data, indexAt = "lastof", OHLC = TRUE
    )
  }

  # Standardize column names so the rest of the application is ticker-neutral.
  data <- data.frame(
    Date = as.Date(zoo::index(raw_data)),
    Open = as.numeric(quantmod::Op(raw_data)),
    High = as.numeric(quantmod::Hi(raw_data)),
    Low = as.numeric(quantmod::Lo(raw_data)),
    Close = as.numeric(quantmod::Cl(raw_data)),
    Adjusted = as.numeric(quantmod::Ad(raw_data)),
    Volume = as.numeric(quantmod::Vo(raw_data))
  )

  data |>
    dplyr::filter(
      Date >= as.Date(start_date),
      Date <= as.Date(end_date)
    ) |>
    dplyr::arrange(Date)
}


# Calculate indicators and moving-average crossover signals.
add_indicators <- function(data, short_window = 20, long_window = 50) {
  if (nrow(data) == 0) return(data)

  close_prices <- data$Close

  data$SMA20 <- as.numeric(TTR::SMA(close_prices, n = short_window))
  data$SMA50 <- as.numeric(TTR::SMA(close_prices, n = long_window))
  data$RSI <- as.numeric(TTR::RSI(close_prices, n = 14))

  macd_values <- TTR::MACD(
    close_prices,
    nFast = 12,
    nSlow = 26,
    nSig = 9,
    maType = "EMA"
  )

  data$MACD <- as.numeric(macd_values[, "macd"])
  data$MACD_Signal <- as.numeric(macd_values[, "signal"])
  data$MACD_Histogram <- data$MACD - data$MACD_Signal

  # A Buy signal occurs only when the short SMA crosses above the long SMA.
  # A Sell signal occurs only when the short SMA crosses below the long SMA.
  # All other observations are labelled Hold.
  previous_short <- dplyr::lag(data$SMA20)
  previous_long <- dplyr::lag(data$SMA50)

  data$Signal <- "Hold"
  buy_condition <- !is.na(data$SMA20) &
    !is.na(data$SMA50) &
    !is.na(previous_short) &
    !is.na(previous_long) &
    data$SMA20 > data$SMA50 &
    previous_short <= previous_long

  sell_condition <- !is.na(data$SMA20) &
    !is.na(data$SMA50) &
    !is.na(previous_short) &
    !is.na(previous_long) &
    data$SMA20 < data$SMA50 &
    previous_short >= previous_long

  data$Signal[buy_condition] <- "Buy"
  data$Signal[sell_condition] <- "Sell"

  data
}


# ---------------------------
# SECTION 3: Shiny user interface
# ---------------------------

ui <- shiny::fluidPage(
  shiny::titlePanel("Interactive Stock Portfolio & Technical Analysis Dashboard"),

  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::textInput(
        "symbol", "Stock ticker:",
        value = "AAPL",
        placeholder = "Example: AAPL, MSFT, TSLA"
      ),

      shiny::dateRangeInput(
        "date_range", "Select date range:",
        start = Sys.Date() - 365,
        end = Sys.Date(),
        min = "2000-01-01",
        max = Sys.Date()
      ),

      shiny::selectInput(
        "time_frame", "Select time frame:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),

      shiny::selectInput(
        "chart_type", "Price chart type:",
        choices = c(
          "Candlestick" = "candlestick",
          "Line" = "line",
          "Area" = "area"
        ),
        selected = "candlestick"
      ),

      shiny::checkboxGroupInput(
        "technical_indicators", "Technical indicators:",
        choices = c(
          "Moving Averages (20 and 50)" = "Moving Averages",
          "RSI (14)" = "RSI",
          "MACD (12, 26, 9)" = "MACD"
        ),
        selected = c("Moving Averages", "RSI", "MACD")
      ),

      shiny::actionButton("refresh", "Refresh data", icon = shiny::icon("refresh")),
      shiny::hr(),
      shiny::helpText(
        "Signals use a 20-period SMA and a 50-period SMA. ",
        "A crossover generates Buy or Sell; otherwise the signal is Hold."
      ),
      width = 3
    ),

    shiny::mainPanel(
      shiny::uiOutput("summary"),
      shiny::plotOutput("price_chart", height = "520px"),
      shiny::conditionalPanel(
        condition = "input.technical_indicators.indexOf('RSI') !== -1",
        shiny::plotOutput("rsi_chart", height = "220px")
      ),
      shiny::conditionalPanel(
        condition = "input.technical_indicators.indexOf('MACD') !== -1",
        shiny::plotOutput("macd_chart", height = "240px")
      ),
      shiny::h4("Latest trading signals"),
      shiny::tableOutput("signal_table"),
      shiny::textOutput("data_status")
    )
  )
)


# ---------------------------
# SECTION 4: Server logic and reactive data
# ---------------------------

server <- function(input, output, session) {

  stock_data <- shiny::eventReactive(
    input$refresh,
    {
      shiny::req(input$symbol, input$date_range)

      validate_dates <- as.Date(input$date_range)
      if (length(validate_dates) != 2 || validate_dates[1] > validate_dates[2]) {
        shiny::validate(shiny::need(FALSE, "Please select a valid date range."))
      }

      tryCatch(
        get_stock_data(
          symbol = input$symbol,
          start_date = validate_dates[1],
          end_date = validate_dates[2],
          timeframe = input$time_frame
        ),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 8)
          data.frame()
        }
      )
    },
    ignoreNULL = FALSE
  )

  analysis_data <- shiny::reactive({
    data <- stock_data()
    shiny::validate(
      shiny::need(nrow(data) > 0, "No stock data is available. Check the ticker and date range.")
    )
    add_indicators(data)
  })


  # ---------------------------
  # SECTION 5: Price visualization and overlays
  # ---------------------------

  output$price_chart <- shiny::renderPlot({
    data <- analysis_data()
    chart_type <- input$chart_type

    p <- ggplot2::ggplot(data, ggplot2::aes(x = Date))

    if (chart_type == "line") {
      p <- p + ggplot2::geom_line(
        ggplot2::aes(y = Close),
        linewidth = 0.7,
        color = "#1769AA"
      )
    } else if (chart_type == "area") {
      p <- p +
        ggplot2::geom_area(
          ggplot2::aes(y = Close),
          fill = "#8DB9E2",
          alpha = 0.55
        ) +
        ggplot2::geom_line(
          ggplot2::aes(y = Close),
          color = "#1769AA",
          linewidth = 0.5
        )
    } else {
      # Candlestick chart: wick shows High-Low; body shows Open-Close.
      candle_data <- data |>
        dplyr::mutate(
          Direction = ifelse(Close >= Open, "Up", "Down"),
          BodyLow = pmin(Open, Close),
          BodyHigh = pmax(Open, Close)
        )

      p <- p +
        ggplot2::geom_segment(
          data = candle_data,
          ggplot2::aes(
            x = Date, xend = Date,
            y = Low, yend = High
          ),
          linewidth = 0.35,
          color = "grey30"
        ) +
        ggplot2::geom_rect(
          data = candle_data,
          ggplot2::aes(
            xmin = Date - 0.35,
            xmax = Date + 0.35,
            ymin = BodyLow,
            ymax = BodyHigh,
            fill = Direction
          ),
          color = "grey25",
          linewidth = 0.25
        ) +
        ggplot2::scale_fill_manual(
          values = c("Up" = "#159D70", "Down" = "#D9534F"),
          name = "Price movement"
        )
    }

    # Moving averages are overlaid on the stock-price chart.
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p +
        ggplot2::geom_line(
          ggplot2::aes(y = SMA20, color = "SMA 20"),
          linewidth = 0.7,
          na.rm = TRUE
        ) +
        ggplot2::geom_line(
          ggplot2::aes(y = SMA50, color = "SMA 50"),
          linewidth = 0.7,
          na.rm = TRUE
        ) +
        ggplot2::scale_color_manual(
          values = c("SMA 20" = "#F0A202", "SMA 50" = "#7B2CBF"),
          name = "Moving average"
        )
    }

    # Annotate only actual crossover events to keep the chart readable.
    signal_points <- data |>
      dplyr::filter(Signal %in% c("Buy", "Sell"))

    if (nrow(signal_points) > 0) {
      p <- p +
        ggplot2::geom_point(
          data = signal_points,
          ggplot2::aes(y = Close, shape = Signal, color = Signal),
          size = 3,
          inherit.aes = TRUE
        ) +
        ggplot2::geom_text(
          data = signal_points,
          ggplot2::aes(
            y = Close,
            label = Signal,
            color = Signal
          ),
          vjust = ifelse(signal_points$Signal == "Buy", 1.7, -0.8),
          fontface = "bold",
          size = 3.2,
          show.legend = FALSE
        ) +
        ggplot2::scale_shape_manual(
          values = c("Buy" = 24, "Sell" = 25),
          name = "Trading signal"
        ) +
        ggplot2::scale_color_manual(
          values = c(
            "Buy" = "#168A45",
            "Sell" = "#C62828",
            "SMA 20" = "#F0A202",
            "SMA 50" = "#7B2CBF"
          ),
          name = "Legend"
        )
    }

    p +
      ggplot2::labs(
        title = paste(toupper(input$symbol), "Stock Price"),
        subtitle = paste(input$time_frame, "data | Buy/Sell markers show SMA crossovers"),
        x = "Date",
        y = "Price (Yahoo Finance currency)"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold"),
        legend.position = "bottom"
      )
  })


  # ---------------------------
  # SECTION 6: RSI visualization
  # ---------------------------

  output$rsi_chart <- shiny::renderPlot({
    shiny::req("RSI" %in% input$technical_indicators)
    data <- analysis_data()

    ggplot2::ggplot(data, ggplot2::aes(x = Date, y = RSI)) +
      ggplot2::geom_line(color = "#1769AA", linewidth = 0.7, na.rm = TRUE) +
      ggplot2::geom_hline(
        yintercept = c(30, 70),
        linetype = "dashed",
        color = "#D9534F"
      ) +
      ggplot2::annotate(
        "text", x = min(data$Date), y = 72,
        label = "Overbought reference: 70",
        hjust = 0, size = 3
      ) +
      ggplot2::annotate(
        "text", x = min(data$Date), y = 27,
        label = "Oversold reference: 30",
        hjust = 0, size = 3
      ) +
      ggplot2::scale_y_continuous(limits = c(0, 100)) +
      ggplot2::labs(
        title = "Relative Strength Index (RSI 14)",
        x = "Date", y = "RSI"
      ) +
      ggplot2::theme_minimal()
  })


  # ---------------------------
  # SECTION 7: MACD visualization
  # ---------------------------

  output$macd_chart <- shiny::renderPlot({
    shiny::req("MACD" %in% input$technical_indicators)
    data <- analysis_data()

    ggplot2::ggplot(data, ggplot2::aes(x = Date)) +
      ggplot2::geom_col(
        ggplot2::aes(y = MACD_Histogram),
        fill = "#9AA6B2",
        alpha = 0.7
      ) +
      ggplot2::geom_line(
        ggplot2::aes(y = MACD, color = "MACD"),
        linewidth = 0.7,
        na.rm = TRUE
      ) +
      ggplot2::geom_line(
        ggplot2::aes(y = MACD_Signal, color = "Signal line"),
        linewidth = 0.7,
        na.rm = TRUE
      ) +
      ggplot2::scale_color_manual(
        values = c("MACD" = "#1769AA", "Signal line" = "#D9534F"),
        name = "Indicator"
      ) +
      ggplot2::labs(
        title = "Moving Average Convergence Divergence (MACD 12, 26, 9)",
        subtitle = "Bars represent the MACD histogram",
        x = "Date", y = "MACD"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(legend.position = "bottom")
  })


  # ---------------------------
  # SECTION 8: Portfolio summary and signal table
  # ---------------------------

  output$summary <- shiny::renderUI({
    data <- analysis_data()
    latest <- data[nrow(data), ]

    shiny::fluidRow(
      shiny::column(
        3,
        shiny::wellPanel(
          shiny::strong("Latest close"),
          shiny::h4(round(latest$Close, 2))
        )
      ),
      shiny::column(
        3,
        shiny::wellPanel(
          shiny::strong("RSI (14)"),
          shiny::h4(ifelse(is.na(latest$RSI), "N/A", round(latest$RSI, 2)))
        )
      ),
      shiny::column(
        3,
        shiny::wellPanel(
          shiny::strong("Latest signal"),
          shiny::h4(latest$Signal)
        )
      ),
      shiny::column(
        3,
        shiny::wellPanel(
          shiny::strong("Observations"),
          shiny::h4(nrow(data))
        )
      )
    )
  })

  output$signal_table <- shiny::renderTable({
    data <- analysis_data()

    data |>
      dplyr::filter(Signal %in% c("Buy", "Sell")) |>
      dplyr::select(Date, Close, SMA20, SMA50, Signal) |>
      dplyr::arrange(dplyr::desc(Date)) |>
      head(10) |>
      dplyr::mutate(
        Close = round(Close, 2),
        SMA20 = round(SMA20, 2),
        SMA50 = round(SMA50, 2)
      )
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$data_status <- shiny::renderText({
    data <- analysis_data()
    paste(
      "Data source: Yahoo Finance | Last observation:",
      format(max(data$Date), "%Y-%m-%d"),
      "| Prices are unadjusted OHLC values; Adjusted Close is also downloaded."
    )
  })
}


# ---------------------------
# SECTION 9: Launch application
# ---------------------------

shiny::shinyApp(ui = ui, server = server)
