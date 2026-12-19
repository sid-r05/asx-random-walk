library(tidyverse)
library(lubridate)
source("R/00_config.R")
raw <- read_csv("data/raw/prices_down_rw.csv")
prices <- raw %>%
  left_join(select(ASSETS, symbol, class, tz), by ="symbol")

na_class <- unique(prices$symbol[is.na(prices$class)])
if(length(na_class)>0) stop("Symbols with no class: ", paste(na_class, collapse = ', '))

#Daylight saving fix
# Whether a row is shifted depends on the real trading day. If Sydney was in daylight saving that day then 10 am Sydney was 23:00 UTC the day before,
# so the label is one day early. For a shifted row, the label is one day behind the truth, so the real trading day is date + 1. Testing date would
# check the wrong day.
# We test date + 1 for days that are not shifted too as that only goes wrong if date is outside daylight saving and date + 1 is inside it,
# which happens on just one day a year, which is the Saturday before daylight saving starts. Daylight saving begins on a Sunday,
# and the ASX never has a row labelled Saturday. So the rule still works.


prices <- prices %>%
  mutate(dst_syd = dst(as.POSIXct(paste(date + 1, "10:00:00"), tz = "Australia/Sydney")),
         dst_lon = dst(as.POSIXct(paste(date + 1, "10:00:00"), tz = "Europe/London")),
         in_dst = case_when(tz == "Australia/Sydney" ~ dst_syd,
                            tz == "Europe/London" ~ dst_lon,
                            is.na(tz) ~ FALSE))

#New dates
prices <- prices%>%
  mutate(date = if_else(in_dst, date + 1, date))%>%
  filter(date >= START_DATE & date <= END_DATE)

run_length <- function(x) {
  r <- rle(x)
  rep(r$lengths, r$lengths)
}

#tidying up by dropping rows when markets weren't operational.
#Including 2 rows of CSL when trading was halted owing to a takeover.
prices <- prices%>%
  arrange(symbol, date)%>%
  filter(!is.na(close), !(class == "ASX Stock" & volume == 0))

quality_check <- prices %>%
  arrange(symbol, date)%>%
  group_by(symbol) %>%
  summarise(n_rows = n(),
            n_na = sum(is.na(close)),
            n_dup = sum(duplicated(date)),
            n_nonpos = sum(close <= 0, na.rm = TRUE),
            n_stale = sum(run_length(close) >= 3))

write_csv(prices, "data/processed/clean_prices.csv")
write_csv(quality_check, "output/tables/prices_quality_check.csv")


#Checks

# prices%>%
#   filter(symbol == "AUDUSD=X", wday(date) == 1)%>%
#   select(date)%>%
#   tail(10)

#should return 0
# sum(is.na(prices$in_dst))

#T,F,F
# prices %>% filter(symbol == "^AXJO") %>% slice(c(1, 100, 200))

#0 Sundays
# table(prices$symbol, wday(prices$date, label = TRUE))

# Empty table
# count(prices,symbol, date) %>%
#   filter(n>1)

# Close to 5000 - covid crash
# prices%>%
#   filter(symbol == "^AXJO", date == as.Date("2020-03-16"))

# prices %>%
#   arrange(symbol, date)%>%
#   group_by(symbol)%>%
#   filter(is.na(close))
