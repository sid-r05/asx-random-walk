library(tidyverse)
prices <- read_csv("data/processed/clean_prices.csv")%>%
  arrange(symbol, date)%>%
  group_by(symbol)%>%
  mutate(log_close = log(close),
         log_ret = 100*(log_close - lag(log_close, n = 1)))%>%
  ungroup()

count_NA <- count(filter(prices, is.na(prices$log_ret)), symbol)
if(any(count_NA$n != 1) || nrow(count_NA) != 10) stop("Error: More than 1 NA found or symbol is missing. Check data. No.of NA = ", paste(sum(count_NA$n)))


