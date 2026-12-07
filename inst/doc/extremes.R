## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 7,
  fig.height = 4,
  fig.align = "center",
  dpi = 150
)
library(rmet)

## ----data---------------------------------------------------------------------
set.seed(1)
n <- 365 * 40
daily <- data.frame(
  station_code = "A001",
  date = seq(as.Date("1985-01-01"), by = "day", length.out = n),
  precip_mm = rexp(n, 0.2) * (runif(n) < 0.3)
)

## ----maxima-------------------------------------------------------------------
maxima <- inmet_annual_maxima(daily, "precip_mm", min_valid = 0.9)
head(maxima)

## ----fit----------------------------------------------------------------------
fit <- inmet_gev_fit(maxima$value)
fit

## ----levels-------------------------------------------------------------------
inmet_return_levels(maxima, return_period = c(10, 50, 100))
inmet_return_levels(maxima, return_period = c(10, 100), ci = "profile")

## ----pot----------------------------------------------------------------------
peaks <- inmet_pot(daily, "precip_mm", probability = 0.97)
nrow(peaks)
inmet_gpd_stability(daily, probabilities = c(0.9, 0.95, 0.97, 0.99))
inmet_pot_return_levels(peaks, c(10, 50, 100))

## ----idf, eval = FALSE--------------------------------------------------------
# weather <- inmet_get(2000:2024, stations = "A801")
# idf <- inmet_idf(weather, durations = c(1, 3, 6, 12, 24),
#                  return_period = c(2, 10, 50))

## ----margevt, eval = FALSE----------------------------------------------------
# hourly <- inmet_qc(inmet_get(2007:2025, stations = "A701"), action = "remove")
# daily  <- inmet_daily(hourly, min_hours = 20)
# evt    <- inmet_evt_data(daily, "precip_mm", keep = "temp_max_c", complete = 0.9)
# 
# u   <- quantile(evt$precip_mm, 0.95, na.rm = TRUE)
# fit <- margEVT::fit_nhpp(precip_mm ~ cos1 + sen1 + cos2 + sen2,
#                          data = evt, threshold = u)

## ----homogeneity--------------------------------------------------------------
yearly <- aggregate(precip_mm ~ format(date, "%Y"), daily, sum)
names(yearly) <- c("year", "precip_mm")
yearly$station_code <- "A001"
inmet_homogeneity(yearly, "precip_mm", nsim = 200)

