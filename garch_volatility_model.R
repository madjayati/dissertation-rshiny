
# GARCH model:
# Downloads price data and lookback window
# Converts prices into log returns
# Fits a flexible GARCH(p,q) model (default GARCH(1,1))
# Extracts conditional volatility
# Plots the fitted volatility

library(quantmod)
library(rugarch)
library(xts)

# Get price data
get_price_data <- function(ticker, lookback_days = NULL) {
  price_data <- getSymbols(ticker, src = "yahoo", auto.assign = FALSE) #get raw price data
  price_data <- Ad(price_data) #get adjusted close
  if (!is.null(lookback_days)) {
    price_data <- tail(price_data, lookback_days) #keep only the most recent 'lookback_days' of data
  }
  return(price_data)
}

# Convert prices -> log returns
get_returns <- function(price_series) {
  diff(log(price_series))[-1]
}

# Fit GARCH model
fit_garch <- function(returns,
                      garch_order = c(1,1),
                      model_type = "sGARCH") {
  
  spec <- ugarchspec(
    variance.model = list(
      model = model_type,
      garchOrder = garch_order
    ),
    mean.model = list(armaOrder = c(0,0))
  )

  fit <- ugarchfit(spec, returns)
  fitted_vol <- sigma(fit)
  
  list(
    fit = fit,
    fitted_volatility = fitted_vol
  )
}

# Plot volatility
plot_volatility <- function(volatility) {
  # if volatility is an xts object, use index for x-axis
  if (inherits(volatility, "xts")){
    plot(index(volatility), coredata(volatility), type = "l",
         col = "blue", lwd = 2,
         main = "GARCH Conditional Volatility",
         xlab = "Time", ylab = "Volatility")
  } else {
    # otherwise just plot numeric series
    plot(volatility, type = "l", col = "blue", lwd = 2,
         main = "GARCH Conditional Volatility",
         xlab = "Time", ylab = "Volatility")
  }
}

# Main wrapper function
garch_model <- function(ticker,
                        lookback_days = NULL,
                        garch_order = c(1,1),
                        model_type = "sGARCH",
                        plot = TRUE) {
  
  prices <- get_price_data(ticker, lookback_days)
  returns <- get_returns(prices)
  
  garch_results <- fit_garch(returns,
                             garch_order = garch_order,
                             model_type = model_type)
  
  if (plot) {
    plot_volatility(garch_results$fitted_volatility)
  }
  return(garch_results)
}

garch_forecast <- function(ticker,
                           horizon = 30,
                           lookback_days = NULL,
                           garch_order = c(1,1),
                           model_type = "sGARCH") {
  prices <- get_price_data(ticker, lookback_days)
  returns <- get_returns(prices)
  
  spec <- ugarchspec(
    variance.model = list(
      model = model_type,
      garchOrder = garch_order
    ),
    mean.model = list(armaOrder = c(0,0))
  )
  
  fit <- ugarchfit(spec, returns)
  fc <- ugarchforecast(fit, n.ahead = horizon)
  
  sigma_forecast <- as.numeric(sigma(fc))
  
  data.frame(
    day = 1:horizon,
    forecast_volatility = sigma_forecast
  )
}

# Using GARCH(1,1) model because it is the standard choice in finance:
# it is simple, stable, and captures volatility clustering effectively.
# the (1,1) structure is usually enough to model how shocks (recent large returns) and past volatility
# influence current volatility, and more complex orders rarely improve results.
# This make GARCH(1,1) a good baseline model for financial return series