library(tidyverse)

START_DATE = as.Date("2016-12-01")
END_DATE = as.Date("2026-11-30")

ASSETS <- tribble(
  ~symbol,    ~name, ~class,
  "^AXJO",  "XJO / AUS200",   "Index",
  "WOW.AX", "Woolworths Limited",   "ASX Stock",
  "WBC.AX",  "Westpac Bank", "ASX Stock",
  "TLS.AX", "Telstra Group", "ASX Stock",
  "BHP.AX", "BHP Group", "ASX Stock",
  "CSL.AX", "CSL Limited", "ASX Stock",
  "AUDUSD=X", "Australian dollar vs United States Dollar", "Currency",
  "AUDCHF=X", "Australian dollar vs Swiss Franc", "Currency",
  "GC=F", "Gold futures (USD/oz)", "Commodity",
  "BTC-USD", "Bitcoin vs US Dollar", "Cryptocurrency"
)

ASSETS$tz <- case_when(ASSETS$class == "ASX Stock" ~ "Australia/Sydney",
                       ASSETS$class == "Index" ~ "Australia/Sydney",
                       ASSETS$class == "Currency" ~ "Europe/London")
