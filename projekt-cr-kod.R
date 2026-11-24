load("NLucic_SIHTD_Continuous_Foreign_Trade_series_1900-2021-14032024.Rdata")
library(astsa)

data <- ts(x$Iceland, start = 1900)

any(is.na(data))

plot(data, type="l")

plot(log(data), type="l")

plot(diff(log(data)), type="l")

y = diff(log(data))

acf(y)

Box.test(y, type="Ljung-Box")

ar1 = sarima(y, 1, 0, 0)
