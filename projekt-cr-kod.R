load("NLucic_SIHTD_Continuous_Foreign_Trade_series_1900-2021-14032024.Rdata")
install.packages("astsa")
library(astsa)

data <- ts(x$Iceland, start = x$Years[1])

any(is.na(data))

start(data); end(data); frequency(data)

plot(data, type="l")

plot(log(data), type="l")

plot(diff(log(data)), type="l")

y = diff(log(data))

acf(y)

lagy <- 1:15
vysledky <- t(sapply(lagy, function(m) {
  t <- Box.test(y, lag = m, type = "Ljung-Box")   # fitdf = 0, y nie sú rezíduá modelu
  c(lag = m, statistika = unname(t$statistic), df = unname(t$parameter), p = t$p.value)
}))
vysledky
plot(lagy, vysledky[, "p"], ylim = c(0, 1), xlab = "lag", ylab = "p-hodnota")
abline(h = 0.05, lty = 2, col = "blue")

ar1 = sarima(y, 1, 0, 0, details=TRUE)
ar2 = sarima(y, 2, 0, 0, details=TRUE)
ar3 = sarima(y, 3, 0, 0, details=TRUE)
ar4 = sarima(y, 4, 0, 0, details=TRUE)
ar5 = sarima(y, 5, 0, 0, details=TRUE)

rezidua = ar3$fit$residuals

test.rezidua <- function(m) {
  t <- Box.test(y, lag = m, type = "Ljung-Box", fitdf = 3)   
  c(lag = m, statistika = unname(t$statistic), df = unname(t$parameter), p = t$p.value)
}

lagy <- 4:20
vysledky <- t(sapply(lagy, test.rezidua))

plot(lagy, vysledky[, "p"], ylim = c(0, 1), xlab = "lag", ylab = "p-hodnota")
abline(h = 0.05, lty = 2, col = "blue")

korene <- polyroot(c(1, -ar3$fit$coef[1:3]))
abs(korene)
plot(korene)


install.packages("forecast")
library(forecast)

am <- auto.arima(y,
           d=0,
           approximation = FALSE,
           stepwise = FALSE,
           ic = "bic")
am$coef


modely <- subset(expand.grid(p = 0:5, q = 0:5), p + q <= 5)

vysl <- do.call(rbind, lapply(seq_len(nrow(modely)), function(i) {
  p <- modely$p[i]; q <- modely$q[i]
  m <- sarima(y, p, 0, q, details = FALSE)
  pv <- sapply((p + q + 1):20, function(l)
    Box.test(m$fit$residuals, lag = l, type = "Ljung-Box", fitdf = p + q)$p.value)
  bic <- if (!is.null(m$ICs)) m$ICs[["BIC"]] else m$BIC
  data.frame(p = p, q = q, BIC = bic, min_p = min(pv), dobry = all(pv > 0.05))
}))

dobre <- vysl[vysl$dobry, ]
dobre[order(dobre$BIC), ]    # od najlepšieho (najnižší BIC) po najhorší


library(urca)
adf = ur.df(y, type = "drift", selectlags = "BIC")
summary(adf)

ar = sarima(y, 1, 0, 2, details = FALSE)

set.seed(2026)
predikcie <- arima.sim(model = list(
  ar = c(0.7522),
  ma = c(-0.8031, -0.1969)),
  n = 5
)
predikcie
