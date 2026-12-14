# Creates methodshub/example_output.csv, the stored result of the ERA5
# example in METHODSHUB.qmd. Run from the repository root; needs a CDS API
# key. Keep the code in sync with the example.

library(gxc)
library(sf)

european_cities <-
  data.frame(
    id   = 1:10,
    city = c("Berlin", "Paris", "Madrid", "Rome", "Warsaw",
             "Vienna", "Stockholm", "Athens", "Dublin", "Lisbon"),
    lon  = c(13.40, 2.35, -3.70, 12.50, 21.01, 16.37, 18.07, 23.73, -6.26, -9.14),
    lat  = c(52.52, 48.86, 40.42, 41.90, 52.23, 48.21, 59.33, 37.98, 53.35, 38.72),
    date = as.Date(c("2023-07-03", "2023-07-05", "2023-07-08", "2023-07-10",
                     "2023-07-12", "2023-07-15", "2023-07-18", "2023-07-20",
                     "2023-07-24", "2023-07-28"))
  ) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

result_cities <-
  link_daily(
    european_cities,
    indicator = "2m_temperature",
    catalogue = "arco-era5-land-daily",
    time_span = 30,
    baseline  = c("1961", "1990")
  )

out <- result_cities
out <- out[, !vapply(out, is.list, logical(1))]
write.csv(out, "methodshub/example_output.csv", row.names = FALSE)
