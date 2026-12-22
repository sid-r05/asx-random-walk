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
