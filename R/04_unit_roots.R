#Are log prices I(0) or I(1) ?
#Testing with ADF and KPSS
#ADF = H0: Unit root is present
#KPSS = H0: Prices are stationary
#RW is not stationary. Expect ADF to not reject and KPSS to reject

library(urca)
returns <- read_csv("data/processed/returns.csv")
axjo <- returns %>%
  filter(symbol == "^AXJO")

#Confirm presence of trend or drift
# axjo%>%
#   ggplot(aes(x=date, y=log_close)) + geom_line()+theme_bw()+labs(title = "AXJO log_close_price vs date")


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

#Running zivot-andrews test for more evidence on the March 2020's structural break

za_res_both <- ur.za(axjo$log_close, model = "both", lag = 13)
summary(za_res_both)
axjo$date[za_res_both@bpoint]


axjo$date[za_res@bpoint]
