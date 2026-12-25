#Are log prices I(0) or I(1) ?
#Testing with ADF and KPSS
#ADF = H0: Unit root is present
#KPSS = H0: Prices are stationary
#RW is not stationary. Expect ADF to not reject and KPSS to reject


# ---- Setup -----------------------------------------------------------------

library(urca)
library(tidyverse)
returns <- read_csv("data/processed/returns.csv")
axjo <- returns %>%
  filter(symbol == "^AXJO")
bhp <- returns %>%
  filter(symbol == "BHP.AX")
tls <- returns %>%
  filter(symbol == "TLS.AX")


# ---- Helper functions ------------------------------------------------------

#Loop to carry out tests across all assets
run_ur <- function(x, adf_type, kpss_type) {
  x <- x[!is.na(x)]
  max_lag <- floor(12*(length(x)/100)^0.25)

  adf <- ur.df(x, type = adf_type, lags = max_lag, selectlags = "AIC")
  kpss <- ur.kpss(x, type = kpss_type, lags = "long")

  result <- tibble(adf_test = adf@teststat[1],
                   adf_crit = adf@cval[1, "5pct"],
                   kpss_test = kpss@teststat[1],
                   kpss_crit = kpss@cval[1, "5pct"],
                   adf_reject = adf_test < adf_crit,
                   kpss_reject = kpss_test > kpss_crit,
                   conclusion = case_when((adf_reject & !kpss_reject) ~ "stationary",
                                          (!adf_reject & kpss_reject) ~ "unit root",
                                          (adf_reject & kpss_reject) ~ "conflict",
                                          (!adf_reject & !kpss_reject) ~ "inconclusive"))


  result
}


# ---- 1. Main results: all assets, log prices and log returns ---------------

ur_prices <- returns %>%
  group_by(symbol) %>%
  summarise(run_ur(log_close, "trend", "tau")) %>%
  mutate(series = "log price", .after = symbol)

ur_returns <- returns %>%
  group_by(symbol) %>%
  summarise(run_ur(log_ret, "drift", "mu")) %>%
  mutate(series = "log return", .after = symbol)

unit_roots <- bind_rows(ur_prices, ur_returns)
write_csv(unit_roots, "output/tables/unit_roots.csv")
print(unit_roots, n = Inf)


# ---- 2. Robustness: ^AXJO ---------------------------------------------------

# Full sample, log prices
adf <- ur.df(axjo$log_close, type = "trend" , lags = 26 , selectlags = "AIC")
kpss <- ur.kpss(axjo$log_close, type = "tau", lags = "long")
summary(adf)
summary(kpss)

#conflict in conclusion. The results from tests do not agree in the same direction.

#testing if COVID's crash is causing conflict in results
axjo_pre_cov <- axjo%>%
  filter(date <= as.Date("2019-12-01"))%>%
  select(close, log_close, log_ret)

axjo_post_cov <- axjo%>%
  filter(date >= as.Date("2021-01-01"))%>%
  select(close, log_close, log_ret)

#Adf on pre and post Covid
adf_pre <- ur.df(axjo_pre_cov$log_close, type = "trend" , lags = 26 , selectlags = "AIC")
kpss_pre <- ur.kpss(axjo_pre_cov$log_close, type = "tau", lags = "long")

summary(adf_pre) #Do not reject H0
summary(kpss_pre) #Reject H0

adf_post <- ur.df(axjo_post_cov$log_close, type = "trend" , lags = 26 , selectlags = "AIC")
kpss_post <- ur.kpss(axjo_post_cov$log_close, type = "tau", lags = "long")

summary(adf_post) #Reject H0 at 5 and 1% levels
summary(kpss_post) #Reject H0 at all significance levels

#Adf is sensitive to the structural break from COVID. It looks at that as evidence for
#trend reversal. However upon running the same tests on period excluding the crash, the
#conflict no longer exists.

#running the test on log_returns
axjo_log_ret <- axjo%>%
  filter(!is.na(log_ret))%>%
  select(log_ret)

adf_ret <- ur.df(axjo_log_ret$log_ret, type = "drift", lags = 26, selectlags = "AIC")
kpss_ret <- ur.kpss(axjo_log_ret$log_ret, type = "mu", lags = "long")

summary(adf_ret)
summary(kpss_ret)


# ---- 3. Zivot-Andrews: ^AXJO, BHP, TLS -------------------------------------

#Running zivot-andrews test for more evidence on the March 2020's structural break
za_res_both <- ur.za(axjo$log_close, model = "both", lag = 13)
summary(za_res_both)
axjo$date[za_res_both@bpoint]

lag_bhp <- floor(12*(nrow(bhp)/100)^0.25)
bhp_za <- ur.za(bhp$log_close, model = "intercept", lag =lag_bhp)

lag_tls <- max_lag <- floor(12*(nrow(tls)/100)^0.25)
tls_za <- ur.za(tls$log_close, model = "intercept", lag=lag_tls)

summary(bhp_za)
summary(tls_za)

bhp$date[bhp_za@bpoint]
tls$date[tls_za@bpoint]


# ---- 4. Plots ----------------------------------------------------------------

#Confirm presence of trend or drift
axjo%>%
  ggplot(aes(x=date, y=log_close)) + geom_line()+theme_bw()+labs(title = "AXJO log_close_price vs date")

bhp%>%
  ggplot(aes(x=date, y=log_close)) + geom_line()+theme_bw()+labs(title = "BHP log_close_price vs date")

tls%>%
  ggplot(aes(x=date, y=log_close)) + geom_line()+theme_bw()+labs(title = "TLS log_close_price vs date")
