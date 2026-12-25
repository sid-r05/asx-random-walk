library(tidyverse)
prices <- read_csv("data/processed/clean_prices.csv")%>%
  arrange(symbol, date)%>%
  group_by(symbol)%>%
  mutate(log_close = log(close),
         log_ret = 100*(log_close - lag(log_close, n = 1)))%>%
  ungroup()

count_NA <- count(filter(prices, is.na(prices$log_ret)), symbol)
if(any(count_NA$n != 1) || nrow(count_NA) != 10) stop("Error: More than 1 NA found or symbol is missing. Check data. No.of NA = ", paste(sum(count_NA$n)))

returns <- prices%>%
  select(symbol, class, date, close, log_close, log_ret)

#summary statistics
prices%>%
  filter(!is.na(log_ret))%>%
  group_by(symbol)%>%
  summarise(n = n(),
            mean_ret = mean(log_ret),
            sd_ret = sd(log_ret),
            ann_vol = sd_ret * sqrt(n/10),
            skew = mean(((log_ret - mean_ret)/sd_ret)^3),
            ex_kurt = mean(((log_ret - mean_ret)/sd_ret)^4) - 3,
            min = min(log_ret),
            max = max(log_ret)) -> ret_summary

write_csv(ret_summary, "output/tables/returns_summary_stats.csv")
write_csv(returns, "data/processed/returns.csv")

sum <-read_csv("output/tables/returns_summary_stats.csv")

