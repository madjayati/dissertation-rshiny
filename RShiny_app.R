
library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)
library(reshape2)
library(tidyr)
library(lubridate)
library(zoo)

# Yield curve model
source("Yield function.R")

# GARCH model
source("GARCH volatility modelling functions.R")

# Volatility model
source("get volatility.R")

# Load Nasdaq tickers CSV
nasdaq_tickers <- read.csv("nasdaq_tickers.csv", stringsAsFactors = FALSE)
tickers_available <- nasdaq_tickers$Symbol

# Define UI for application that draws a histogram
ui <- fluidPage(
  
  # Application title
  titlePanel("Market Explorer Dashboard"),
  
  tabsetPanel(
    
    # Tab 1: Risk-Free Market
    tabPanel("Risk-Free Market (Yields)",
             sidebarLayout(
               sidebarPanel(
                 # Market selector: US or UK
                 radioButtons(
                   "yield_market",
                   "Select market:",
                   choices = c("US", "UK"),
                   selected = "US"
                 ),
                 selectizeInput(
                   "yield_maturity_select",
                   "Select maturities:",
                   choices = NULL,
                   multiple = TRUE
                 ),
                 checkboxInput(
                   "use_historical",
                   "View historical yield curve",
                   value = FALSE
                 ),
                 conditionalPanel(
                   condition = "input.use_historical == true",
                   dateInput(
                     "yield_date",
                     "Select date:",
                     value = Sys.Date() - 30
                   )
                 )
               ),
               mainPanel(
                 id="yield_desc",
                 HTML("<h4>About Yield Curves</h4>
                 
                 <p>
                 This tab visualises the <strong>yield curve</strong>, which shows the relationship between interest rates (yields) 
                 and the time to maturity of government bonds. Yield curves are a fundamental tool in finance, often used to assess 
                 economic conditions and interest rate expectations.
                </p>
  
                <p>
                Users can select between the <strong>US Treasury market</strong> and the <strong>UK gilt market</strong>, and customise 
                which <strong>maturities</strong> to display. This allows you to focus on specific parts of the curve, such as short-term 
                (e.g. 1M–1Y) or long-term (e.g. 10Y–30Y) interest rates.
                </p>
  
                <p>
                The <strong>historical yield curve</strong> option enables you to view how the curve looked on a specific past date. 
                This is useful for analysing how interest rate structures change over time and during different economic conditions.
                </p>
  
                <p>
                For the UK market, historical data is only available between 
                <strong>12 July 1996 and 21 July 2017</strong>. If a date outside this range is selected, the nearest available data 
                or current yields will be shown instead.
                </p>
  
                <p>
                The curve is displayed with a smooth trend line to highlight its overall shape, which may be 
                <strong>normal</strong> (upward sloping), <strong>inverted</strong> (downward sloping), or <strong>flat</strong>, 
                each providing insight into market expectations and economic outlook.
                </p>"),
                 plotlyOutput("yield_plot", height = "500px")
               )
               
             )
    ),
  
    # Tab 2: Risky Market (GARCH)
    tabPanel("Risky Market (GARCH)",
             sidebarLayout(
               sidebarPanel(
                 # dropdown for ticker selection
                 selectizeInput("garch_ticker",
                                "Enter asset ticker:",
                                choices = tickers_available,
                                selected = NULL,
                                multiple = TRUE,
                                options = list(
                                  maxOptions = 7000,
                                  placeholder = "Type to search tickers"
                                )
                 ),
                 # forecast horizon
                 numericInput("garch_forecast",
                              "Forecast horizon (days):",
                              value = 30,
                              min = 1,
                              step = 1),
                 # rolling historical volatility
                 checkboxInput("show_rolling", "Show rolling historical volatility?", value = FALSE),
                 conditionalPanel(
                   condition = "input.show_rolling == true",
                   numericInput("rolling_days",
                                "Number of days for rolling average:",
                                value = 8,
                                min = 1,
                                step = 1)
                 )
               ),
               mainPanel(
                 id="garch_desc",
                 HTML("
                 <h4>About GARCH Volatility</h4>
                 <p>
                 This tab models the volatility of selected financial assets using a 
                 <strong>GARCH (Generalised Autoregressive Conditional Heteroskedasticity)</strong> model. 
                 Volatility measures how much an asset's price fluctuates over time, which is a key indicator of risk.
                 </p>
                 
                 <p>
                 The <strong>historical volatility</strong> shows past fluctuations estimated by the model, while the 
                 <strong>forecast volatility</strong> predicts future risk over a chosen time horizon.
                 </p>
                 
                 <p>
                 The <strong>market portfolio volatility</strong> represents the overall market risk, calculated as the 
                 average volatility across all selected assets. This provides a benchmark to compare individual assets 
                 against the broader market.
                 </p>
                 
                 <p>
                 Optionally, a <strong>rolling volatility</strong> can be displayed, showing the average volatility over a 
                 moving time window (e.g. 8 or 30 days) to highlight short-term trends.
                 </p>"),
                 
                 # Main volatility plot (historical + forecast)
                 plotlyOutput("garch_plot_main", height = "350px"),
                 
                 # Market portfolio volatility
                 plotlyOutput("garch_plot_market", height = "300px"),
                 
                 # Rolling volatility plot (shown only if check box is ticked)
                 conditionalPanel(
                   condition = "input.show_rolling == true",
                   plotlyOutput("garch_plot_rolling", height = "300px")
                 )
               )
             )
    ),
  
    # Tab 3: Option Pricing
    tabPanel("Option Pricing",
             sidebarLayout(
               sidebarPanel(
                 radioButtons("option_mode",
                              "Select task:",
                              choices = c("Price Option", "Implied Volatility")),
                 numericInput("opt_S", "Current Price(S):", value = 100),
                 numericInput("opt_K", "Strike Price (K):", value = 100),
                 numericInput("opt_T", "Time to Expiry (Years):", value = 0.5, min = 0.01, step = 0.01),
                 
                 # only show volatility for pricing
                 conditionalPanel(
                   condition = "input.option_mode == 'Price Option'",
                   numericInput("opt_sigma", "Volatility (σ):", value = 0.2, min = 0, step = 0.01)
                 ),
                 
                 numericInput("opt_r", "Risk-free Rate (r):", value = 0.03, min = 0, step = 0.001),
                 selectInput("opt_type", "Option Type:", choices = c("Call", "Put")),
                 
                 # only show market price for implied vol
                 conditionalPanel(
                   condition = "input.option_mode == 'Implied Volatility'",
                   numericInput("opt_market_price", "Market Option Price:", value = 5)
                 ),
                 
                 actionButton("calc_option", "Calculate")
               ),
               mainPanel(
                 
                 id = "option_desc",
                 HTML("
                 <h4>About Option Pricing</h4>
                 <p>
                 This tab allows users to work with <strong>European options</strong> using the 
                 <strong>Black-Scholes model</strong>. You can either calculate the theoretical 
                 <strong>option price</strong> given the market parameters, or compute the 
                 <strong>implied volatility</strong> from a known market option price.
                 </p>
                 
                 <p>
                 <strong>Price Option</strong> mode, the user provides:
                 Current Price (S), Strike Price (K), Time to Expiry (Years), Volatility (σ),
                 Risk-free Rate (r), and Option Type (Call or Put). The tab then calculates the
                 option price and the <strong>Greeks</strong> (Delta, Gamma, Vega, Theta, Rho)
                 that measure the sensitivity of the option price to various market factors.
                 </p>
                 
                 <p>
                 In <strong>Implied Volatility</strong> mode, the user provides: Current Price (S), 
                 Strike Price (K), Time to Expiry (Years), Risk-free Rate (r), Option Type, and 
                 the Market Option Price. The tab then computes the <strong>implied volatility</strong> 
                 that corresponds to the market price, along with the theoretical option price and Greeks.
                 </p>
                 
                 <p>
                 The <strong>Greeks</strong> are key risk measures:
                 <strong>Delta</strong> indicates price sensitivity to the underlying asset, 
                 <strong>Gamma</strong> measures how Delta changes as the underlying changes, 
                 <strong>Vega</strong> shows sensitivity to volatility, 
                 <strong>Theta</strong> shows sensitivity to time decay, and 
                 <strong>Rho</strong> measures sensitivity to interest rates.
                </p>"),
                 
                 verbatimTextOutput("bs_output"),
                 verbatimTextOutput("iv_output"),
                 verbatimTextOutput("greeks_output")
               )
             )
    )
  )
)


# Server Logic
server <- function(input, output, session) {
  
  # Risk-Free Market (YIELD)
  # Reactive yield data
  yield_data <- reactive({
    req(input$yield_market)
    
    df <- tryCatch({
      if(input$yield_market == "US") {
        if(input$use_historical) {
          req(input$yield_date)
          yield_model("US", date = input$yield_date)
        } else {
          yield_model("US")
        }
      } else {
        # UK
        if(input$use_historical) {
          req(input$yield_date)
          yield_model("UK", date = input$yield_date)
        } else {
          yield_model("UK")
        }
      }
    }, error = function(e) {
      message("Error fetching yield data: ", e$message)
      return(NULL)
    })
    
    df %>% arrange(years_to_maturity)
  })
        
  
  # Update maturity selector dynamically
  observe({
    req(input$yield_market)
    
    if(input$yield_market == "US") {
      updateSelectizeInput(session, "yield_maturity_select",
                           choices = c("1M","3M","6M","1Y","2Y","3Y","5Y","7Y","10Y","20Y","30Y"),
                           selected = c("1M","3M","6M","1Y","2Y","3Y","5Y","7Y","10Y","20Y","30Y"),
                           server = TRUE)
      
    } else {
      updateSelectizeInput(session, "yield_maturity_select",
                           choices = c("4M","6M","1Y","2Y","3Y","5Y","7Y","10Y","20Y","30Y"),
                           selected = c("4M","6M","1Y","2Y","3Y","5Y","7Y","10Y","20Y","30Y"),
                           server = TRUE)
    }
  })
  
  # Yield curve plot
  output$yield_plot <- renderPlotly({
    df <- yield_data()
    req(!is.null(df), nrow(df) > 0)
    
    df <- df %>% arrange(years_to_maturity)
    
    if (input$yield_market == "UK") {
      # Convert numeric maturities into readable labels
      df <- df %>%
        mutate(
          maturity_label = case_when(
            abs(years_to_maturity - 0.3333) < 0.01 ~ "4M",
            abs(years_to_maturity - 0.5) < 0.01 ~ "6M",
            abs(years_to_maturity - 1) < 0.01 ~ "1Y",
            abs(years_to_maturity - 2) < 0.01 ~ "2Y",
            abs(years_to_maturity - 3) < 0.01 ~ "3Y",
            abs(years_to_maturity - 5) < 0.01 ~ "5Y",
            abs(years_to_maturity - 7) < 0.01 ~ "7Y",
            abs(years_to_maturity - 10) < 0.01 ~ "10Y",
            abs(years_to_maturity - 20) < 0.01 ~ "20Y",
            abs(years_to_maturity - 30) < 0.01 ~ "30Y",
            TRUE ~ "Unknown"
          )
        )
      df <- df %>% filter(maturity_label %in% input$yield_maturity_select)
      
      # Convert to factor so ggplot makes a categorical legend
      maturity_order_uk <- c("4M","6M","1Y","2Y","3Y","5Y","7Y","10Y","20Y","30Y")
      df$maturity_label <- factor(df$maturity_label, levels = maturity_order_uk)
      
      p <- ggplot(df, aes(x = years_to_maturity, y = yield, colour = maturity_label)) +
        geom_point(size = 1) +
        geom_smooth(aes(group = 1), method = "loess", se = FALSE, size = 0.5, colour = "black") +
        scale_colour_manual(values = rainbow(length(unique(df$maturity_label))),
                            name = "Maturity") +
        labs(title = if(input$use_historical) {
          paste("UK Historical Yield Curve:", input$yield_date)
        } else {
          "UK Gilts Yield Curve"
        },
        x = "Years to Maturity",
        y = "Yield (%)",
        colour = "Maturity") +
        theme_minimal()
      
    } else {
      # US connected curve with rainbow for maturities
      df <- df %>%
        mutate(
          maturity_label = case_when(
            maturity == "DGS1MO" ~ "1M",
            maturity == "DGS3MO" ~ "3M",
            maturity == "DGS6MO" ~ "6M",
            maturity == "DGS1" ~ "1Y",
            maturity == "DGS2" ~ "2Y",
            maturity == "DGS3" ~ "3Y",
            maturity == "DGS5" ~ "5Y",
            maturity == "DGS7" ~ "7Y",
            maturity == "DGS10" ~ "10Y",
            maturity == "DGS20" ~ "20Y",
            maturity == "DGS30" ~ "30Y",
            TRUE ~ NA_character_
          )
        )      
      # Filter based on user selection
      df <- df %>% filter(maturity_label %in% input$yield_maturity_select)
      
      maturity_order_us <- c("1M","3M","6M","1Y","2Y","3Y","5Y","7Y","10Y","20Y","30Y")
      df$maturity_label <- factor(df$maturity_label, levels = maturity_order_us)
      
      p <- ggplot(df, aes(x = years_to_maturity, y = yield, colour = maturity_label)) +
        geom_point(size = 1) +
        geom_smooth(aes(group = 1), method = "loess", se = FALSE, size = 0.5, colour = "black") +
        scale_colour_manual(values = rainbow(length(unique(df$maturity))),
                            name = "Maturity") +
        labs(title = "US Treasury Yield Curve",
             x = "Years to Maturity",
             y = "Yield (%)") +
        theme_minimal()
    }
    
    ggplotly(p)
  })
  
  
  
  # Risky Market (GARCH)
  # Main volatility plot (historical + forecast ONLY)
  output$garch_plot_main <- renderPlotly({
    req(input$garch_ticker, input$garch_forecast)
    
    all_series <- lapply(input$garch_ticker, function(tkr) {
      
      # Past fitted volatility
      fitted <- garch_model(ticker = tkr, plot = FALSE)$fitted_volatility
      
      fitted_df <- data.frame(
        date = as.Date(index(fitted)),
        volatility = as.numeric(coredata(fitted)),
        ticker = tkr,
        type = "Historical"
      )
      
      # Forecast volatility
      fc <- garch_forecast(ticker = tkr, horizon = input$garch_forecast)
      last_date <- max(fitted_df$date)
      future_dates <- seq(from = last_date + 1, by = "day", length.out = input$garch_forecast)
      
      forecast_df <- data.frame(
        date = future_dates,
        volatility = fc$forecast_volatility,
        ticker = tkr,
        type = "Forecast"
      )
      
      dplyr::bind_rows(fitted_df, forecast_df)
    })
    
    df_all <- dplyr::bind_rows(all_series)
    
    p <- ggplot(df_all, aes(x = date, y = volatility, colour = ticker, linetype = type)) +
      geom_line(linewidth = 0.5) +
      scale_linetype_manual(values = c("Historical" = "solid", "Forecast" = "dashed")) +
      scale_colour_manual(values = rainbow(length(unique(df_all$ticker)))) +
      labs(title = "GARCH Volatility (Historical + Forecast)",
           x = "Date",
           y = "Volatility",
           colour = "Ticker",
           linetype = "Type") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  
  # NEW: Market portfolio plot (separate graph)
  output$garch_plot_market <- renderPlotly({
    req(input$garch_ticker)
    
    all_series <- lapply(input$garch_ticker, function(tkr) {
      fitted <- garch_model(ticker = tkr, plot = FALSE)$fitted_volatility
      
      data.frame(
        date = as.Date(index(fitted)),
        volatility = as.numeric(coredata(fitted)),
        ticker = tkr
      )
    })
    
    df_all <- dplyr::bind_rows(all_series)
    
    # Equal-weight market portfolio
    market_vol <- df_all %>%
      group_by(date) %>%
      summarise(market_vol = mean(volatility, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(market_vol, aes(x = date, y = market_vol)) +
      geom_line(colour = "black", linewidth = 0.5) +
      labs(title = "Market Portfolio Volatility",
           x = "Date",
           y = "Volatility") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  
  # Rolling volatility plot (unchanged, separate)
  output$garch_plot_rolling <- renderPlotly({
    req(input$garch_ticker, input$show_rolling, input$rolling_days)
    
    all_rolling <- lapply(input$garch_ticker, function(tkr) {
      fitted <- garch_model(ticker = tkr, plot = FALSE)$fitted_volatility
      
      fitted_df <- data.frame(
        date = as.Date(index(fitted)),
        volatility = as.numeric(coredata(fitted)),
        ticker = tkr
      )
      
      fitted_df$rolling_vol <- zoo::rollapply(
        fitted_df$volatility,
        width = input$rolling_days,
        FUN = mean,
        align = "right",
        fill = NA
      )
      
      fitted_df
    })
    
    df_rolling <- dplyr::bind_rows(all_rolling)
    
    p <- ggplot(df_rolling, aes(x = date, y = rolling_vol, colour = ticker)) +
      geom_line(linewidth = 0.5) +
      labs(title = paste("Rolling Historical Volatility (", input$rolling_days, " day window)", sep = ""),
           x = "Date",
           y = "Rolling Volatility",
           colour = "Ticker") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  
  
  # Black-Scholes functions
  bs_price <- function(S, K, T, r, sigma, type = "call") {
    d1 <- (log(S/K) + (r + 0.5*sigma^2)*T) / (sigma*sqrt(T))
    d2 <- d1 - sigma*sqrt(T)
    
    if(type == "call") {
      S * pnorm(d1) - K * exp(-r*T) * pnorm(d2)
    } else {
      K * exp(-r*T) * pnorm(-d2) - S * pnorm(-d1)
    }
  }
  
  # Implies vol
  implied_vol <- function(market_price, S, K, T, r, type = "call") {
    objective <- function(sigma) {
      abs(bs_price(S, K, T, r, sigma, type) - market_price)
    }
    optimize(objective, interval = c(0.0001, 5))$minimum
  }
  
  # Greeks
  greeks <- function(S, K, T, r, sigma, type = "call") {
    
    d1 <- (log(S/K) + (r + 0.5*sigma^2)*T) / (sigma*sqrt(T))
    d2 <- d1 - sigma*sqrt(T)
    
    delta <- if(type == "call") pnorm(d1) else pnorm(d1) - 1
    gamma <- dnorm(d1)/(S * sigma * sqrt(T))
    vega <- S * dnorm(d1)* sqrt(T)
    
    theta <- if(type == "call") {
      -(S * dnorm(d1) * sigma)/(2*sqrt(T)) - r*K*exp(-r*T)*pnorm(d2)
    } else {
      -(S * dnorm(d1) * sigma)/(2*sqrt(T)) + r*K*exp(-r*T)*pnorm(-d2)
    }
    
    rho <- if(type == "call") {
      K * T * exp(-r*T) * pnorm(d2)
    } else {
      -K * T * exp(-r*T) * pnorm(-d2)
    }
    
    list(Delta = delta, Gamma = gamma, Vega = vega, Theta = theta, Rho = rho)
  }
  
  # main logic
  observeEvent(input$calc_option, {
    
    # Validate inputs
    req(input$opt_S > 0, input$opt_K > 0, input$opt_T > 0)
    
    S <- input$opt_S
    K <- input$opt_K
    T <- input$opt_T
    r <- input$opt_r
    type <- tolower(input$opt_type)
    
    # Price option
    if(input$option_mode == "Price Option") {
      
      sigma <- input$opt_sigma
      
      if(sigma <= 0) {
        output$bs_output <- renderText("Error: Volatility must be > 0")
        output$iv_output <- renderText("")
        output$greeks_output <- renderText("")
        return()
      }
      
      price <- bs_price(S, K, T, r, sigma, type)
      
      g <- greeks(S, K, T, r, sigma, type)
      
      output$bs_output <- renderText({
        paste("Option Price:", round(price, 4))
      })
      
      output$iv_output <- renderText("")
      
      output$greeks_output <- renderText({
        paste0(
          "Delta:", round(g$Delta, 4), "\n",
          "Gamma:", round(g$Gamma, 4), "\n",
          "Vega:", round(g$Vega, 4), "\n",
          "Theta:", round(g$Theta, 4), "\n",
          "Rho:", round(g$Rho, 4)
        )
      })
    }
    
    # Implied vol
    if(input$option_mode == "Implied Volatility") {
      
      market_price <- input$opt_market_price
      
      if(is.na(market_price) || market_price <= 0) {
        output$iv_output <- renderText("Enter a valid market price")
        output$bs_output <- renderText("")
        output$greeks_output <- renderText("")
        return()
      }
      
      #compute implied vol
      iv <- implied_vol(market_price, S, K, T, r, type)
      
      #use this sigma to compute price + greeks
      price <- bs_price(S, K, T, r, iv, type)
      g <- greeks(S, K, T, r, iv, type)
      
      #output
      output$iv_output <- renderText({
        paste("Implied Volatility:", round(iv, 4))
      })
      
      output$bs_output <- renderText({
        paste0("Option Price (using implied σ): ", round(price, 4))
      })
      
      output$greeks_output <- renderText({
        paste0(
          "Delta:", round(g$Delta, 4), "\n",
          "Gamma:", round(g$Gamma, 4), "\n",
          "Vega:", round(g$Vega, 4), "\n",
          "Theta:", round(g$Theta, 4), "\n",
          "Rho:", round(g$Rho, 4)
        )
      })
    }
  })
}

# Run app
shinyApp(ui = ui, server = server)
