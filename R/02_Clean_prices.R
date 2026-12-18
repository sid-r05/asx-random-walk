library(tidyverse)
source("R/00_config.R")
raw <- read_csv("data/raw/prices_down_rw.csv")
prices <- raw %>%
  left_join(select(ASSETS, symbol, class), by ="symbol")

na_class <- unique(prices$symbol[is.na(prices$class)])
if(length(na_class)>0) stop("Symbols with no class: ", paste(na_class, collapse = ', '))

