library(tidyverse)
library(tidyquant)
source("R/00_config.R")

raw_file <- "data/raw/prices_down_rw.csv"
if(file.exists(raw_file)){
  message("Prices already downloaded: ", raw_file)
} else {
  raw <- tq_get(ASSETS$symbol, get = "stock.prices", from = START_DATE, to = END_DATE+1)

  miss_symbol <- setdiff(ASSETS$symbol, unique(raw$symbol))
  if (length(miss_symbol) > 0) {
    stop("No data downloaded for: ", paste(miss_symbol, collapse = ", "))
  }

  raw_date_check <- raw %>%
    group_by(symbol)%>%
    summarise(first = min(date),last = max(date), max_gap = max(diff(date)))

  if(any(raw_date_check$max_gap > 10)) {
    warning("Error: data missing. Check long_gaps.csv")
  }

  long_gaps_check <- raw%>%
    group_by(symbol)%>%
    mutate(gap = date - lag(date)) %>%
    filter (gap>=5)%>%
    select(symbol, date, gap)

  write_csv(long_gaps_check, file = "output/tables/long_gaps.csv")
  write_csv(raw, file = raw_file)
}

# Upon investigation it was found that Yahoo stores ASX data in UTC, shifting a day early during
# daylight savings.
#Hence, the dates are corrected in 02_clean_prices. The raw file is left as Yahoo sent it.

raw <- tq_get(ASSETS$symbol, get = "stock.prices", from = START_DATE, to = END_DATE)

miss_symbol <- setdiff(ASSETS$symbol, unique(raw$symbol))
# table(wday(raw$date[raw$symbol == "^AXJO"], label = TRUE))

raw_date_check <- raw %>%
  group_by(symbol)%>%
  summarise(first = min(date),last = max(date), max_gap = max(diff(date)))

long_gaps_check <- raw%>%
  group_by(symbol)%>%
  mutate(gap = date - lag(date)) %>%
  filter (gap>=5)%>%
  select(symbol, date, gap)
write.csv(long_gaps_check, file = "data/raw/long_gaps.csv" , row.names = TRUE)

