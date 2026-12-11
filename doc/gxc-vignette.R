## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(gxc)

## -----------------------------------------------------------------------------
head(gxc_indicators())

## -----------------------------------------------------------------------------
lookup("2m_temperature")

## ----eval = FALSE-------------------------------------------------------------
# library(sf)
# 
# survey <- st_as_sf(
#   data.frame(
#     id   = 1:3,
#     lon  = c(6.96, 13.40, 11.58),
#     lat  = c(50.94, 52.52, 48.14),
#     date = as.Date(c("2023-07-10", "2023-07-15", "2023-08-01"))
#   ),
#   coords = c("lon", "lat"), crs = 4326
# )

## ----eval = FALSE-------------------------------------------------------------
# set_api_key("ecmwfr")

## ----eval = FALSE-------------------------------------------------------------
# result <- link_daily(survey, indicator = "2m_temperature")

## ----eval = FALSE-------------------------------------------------------------
# # Mean over the 30 days before each observation, within 10 km
# link_daily(survey, indicator = "2m_temperature",
#            time_span = 30, buffer = 10000)
# 
# # Deviation from the same calendar days in 1991-2020
# link_daily(survey, indicator = "2m_temperature",
#            time_span = 30, baseline = c("1991", "2020"))
# 
# # Daily precipitation totals, read without the CDS request queue
# link_daily(survey, indicator = "total_precipitation",
#            catalogue = "arco-era5-land-daily", statistic = "daily_sum")
# 
# # Monthly values for Germany at 1 km from the German Weather Service
# link_monthly(survey, indicator = "air_temperature_mean",
#              catalogue = "dwd-monthly")

