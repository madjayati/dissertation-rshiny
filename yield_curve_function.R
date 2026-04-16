library(tidyquant)
library(dplyr)
library(ggplot2)
library(stringr)   # string manipulation
library(plotly)
library(quantmod)  # getSymbols
library(tidyr)      # pivot_longer
library(lubridate)  # dates
library(rvest)      # web scraping
library(tibble)
library(readxl)     # read xls/xlsx files

# Target maturities for the graph
target_maturities <- c(1/12, 2/12, 3/12, 4/12, 6/12,
                       1, 2, 3, 5, 7, 10, 20, 30)

maturity_labels <- c("1M","2M","3M","4M","6M",
                     "1Y","2Y","3Y","5Y","7Y","10Y","20Y","30Y")

# Map years to downloaded XLS file paths
uk_gilt_files <- list(
  "1996" = "C:/Users/dylan/Downloads/1996-gilt-reference-prices.xls",
  "1997" = "C:/Users/dylan/Downloads/1997-gilt-reference-prices.xls",
  "1998" = "C:/Users/dylan/Downloads/1998-gilt-reference-prices.xls",
  "1999" = "C:/Users/dylan/Downloads/1999-gilt-reference-prices.xls",
  "2000" = "C:/Users/dylan/Downloads/2000-gilt-reference-prices.xls",
  "2001" = "C:/Users/dylan/Downloads/2001-gilt-reference-prices.xls",
  "2002" = "C:/Users/dylan/Downloads/2002-gilt-reference-prices.xls",
  "2003" = "C:/Users/dylan/Downloads/2003-gilt-reference-prices.xls",
  "2004" = "C:/Users/dylan/Downloads/2004-gilt-reference-prices.xls",
  "2005" = "C:/Users/dylan/Downloads/2005-gilt-reference-prices.xls",
  "2006" = "C:/Users/dylan/Downloads/2006-gilt-reference-prices.xls",
  "2007" = "C:/Users/dylan/Downloads/2007-gilt-reference-prices.xls",
  "2008" = "C:/Users/dylan/Downloads/2008-gilt-reference-prices.xls",
  "2009" = "C:/Users/dylan/Downloads/2009-gilt-reference-prices.xls",
  "2010" = "C:/Users/dylan/Downloads/2010-gilt-reference-prices.xls",
  "2011" = "C:/Users/dylan/Downloads/2011-gilt-reference-prices.xls",
  "2012" = "C:/Users/dylan/Downloads/2012-gilt-reference-prices.xls",
  "2013" = "C:/Users/dylan/Downloads/2013-gilt-reference-prices.xls",
  "2014" = "C:/Users/dylan/Downloads/2014-gilt-reference-prices.xls",
  "2015" = "C:/Users/dylan/Downloads/2015-gilt-reference-prices.xls",
  "2016" = "C:/Users/dylan/Downloads/2016-gilt-reference-prices.xls",
  "2017" = "C:/Users/dylan/Downloads/2017-gilt-reference-prices.xls"
)

# Read UK historical yields
get_uk_historical_yield <- function(selected_date, face_value = 100) {
  selected_date <- as.Date(selected_date)
  cutoff_date <- as.Date("2017-07-21")
  
  if (selected_date > cutoff_date) {
    message("Date is after 21 July 2017: falling back to live HL scrape.")
    return(NULL)
  }
  
  year <- format(selected_date, "%Y")
  if(!year %in% names(uk_gilt_files)) stop("No XLS file for year ", year)
  
  file_path <- uk_gilt_files[[year]]
  df <- read_excel(file_path, sheet = 1)
  
  # Keep only relevant columns
  df <- df %>%
    select(issuer = 1, isin = 2, maturity = 3, clean_price = 5, yield_percent = 8)
  
  # Clean and convert columns
  df <- df %>%
    filter(!is.na(as.numeric(maturity))) %>%  # only rows that can be converted
    mutate(
      maturity = as.Date(as.numeric(maturity), origin = "1899-12-30"),  # Excel numeric to Date
      yield_percent = as.numeric(yield_percent),
      years_to_maturity = as.numeric(difftime(maturity, selected_date, units = "days")) / 365
    ) %>%
    filter(!is.na(yield_percent), years_to_maturity > 0)
  
  # Snap to target maturities
  df_bucketed <- df %>%
    rowwise() %>%
    mutate(maturity_bucket = target_maturities[which.min(abs(years_to_maturity - target_maturities))]) %>%
    ungroup() %>%
    group_by(maturity_bucket) %>%
    summarise(
      yield = median(yield_percent, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(maturity_bucket)
  
  df_bucketed$years_to_maturity <- df_bucketed$maturity_bucket
  df_bucketed$maturity_label <- maturity_labels[match(df_bucketed$maturity_bucket, target_maturities)]
  
  return(df_bucketed)
}

# UK yield function (historical + live)
get_uk_yield <- function(selected_date = NULL, face_value = 100) {
  if(!is.null(selected_date)) {
    hist_data <- get_uk_historical_yield(selected_date, face_value)
    if(!is.null(hist_data)) return(hist_data)
  }
  
  # Live HL scrape fallback
  url <- "https://www.hl.co.uk/shares/corporate-bonds-gilts/bond-prices/uk-gilts?column=maturity&order=asc"
  page <- read_html(url)
  gilts_table <- page %>% html_node("table") %>% html_table(fill = TRUE)
  gilts_table <- gilts_table[, 1:4]
  colnames(gilts_table) <- c("issuer", "coupon", "maturity", "price")
  
  gilts_clean <- gilts_table %>%
    mutate(
      maturity = dmy(maturity),
      years_to_maturity = as.numeric(difftime(maturity, Sys.Date(), units = "days")) / 365,
      coupon = as.numeric(str_remove_all(coupon, "%")),
      price = as.numeric(str_remove_all(price, ",")),
      yield = (coupon + (face_value - price)/years_to_maturity)/ ((face_value + price)/2)
    ) %>%
    filter(!is.na(yield), years_to_maturity > 0)
  
  gilts_bucketed <- gilts_clean %>%
    rowwise() %>%
    mutate(maturity_bucket = target_maturities[which.min(abs(years_to_maturity - target_maturities))]) %>%
    ungroup() %>%
    group_by(maturity_bucket) %>%
    summarise(yield = median(yield, na.rm = TRUE), .groups = "drop") %>%
    arrange(maturity_bucket)
  
  gilts_bucketed$years_to_maturity <- gilts_bucketed$maturity_bucket
  gilts_bucketed$maturity_label <- maturity_labels[match(gilts_bucketed$maturity_bucket, target_maturities)]
  
  return(gilts_bucketed)
}

# US yield function (FRED)
get_us_yield <- function(selected_date = NULL) {
  symbols <- c("DGS1MO","DGS3MO","DGS6MO","DGS1","DGS2",
               "DGS3","DGS5","DGS7","DGS10","DGS20","DGS30")
  getSymbols(symbols, src = "FRED", auto.assign = TRUE)
  data <- do.call(merge, lapply(symbols, function(sym) get(sym)))
  
  df <- data.frame(date = index(data), coredata(data))
  colnames(df)[-1] <- symbols
  if(is.null(selected_date)) selected_date <- max(df$date, na.rm = TRUE)
  
  df_filtered <- df %>% filter(date <= selected_date) %>% slice_tail(n = 1)
  
  curve <- df_filtered %>% pivot_longer(-date, names_to = "maturity", values_to = "yield") %>%
    filter(!is.na(yield))
  
  maturity_map <- c(
    DGS1MO = 1/12, DGS3MO = 3/12, DGS6MO = 6/12,
    DGS1 = 1, DGS2 = 2, DGS3 = 3, DGS5 = 5, DGS7 = 7,
    DGS10 = 10, DGS20 = 20, DGS30 = 30
  )
  
  curve$years_to_maturity <- maturity_map[curve$maturity]
  curve$maturity_label <- maturity_labels[match(curve$years_to_maturity, target_maturities)]
  
  curve %>% arrange(years_to_maturity)
}

# Yield model
yield_model <- function(market = "US", date = NULL) {
  if(market == "US") {
    return(get_us_yield(selected_date = date))
  } else if(market == "UK") {
    return(get_uk_yield(selected_date = date))
  } else {
    return(NULL)
  }
}