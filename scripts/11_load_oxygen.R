# Loads Copernicus oxygen NetCDF, computes spatial mean (surface layer) monthly + quarterly,
# and saves clean CSVs.

# NOTE: This CMEMS file covers 1993-01-01 to 2024-12-01 (monthly). That is a data limitation

library(ncdf4)
library(tidyverse)
library(lubridate)
library(stringr)

f <- "data_raw/cmems_mod_glo_bgc_my_0.25deg_P1M-m_1767783757647.nc"

# Helper to parse NetCDF time
parse_nc_time <- function(nc, time_var = "time") {
  tvals  <- ncvar_get(nc, time_var)
  tunits <- ncatt_get(nc, time_var, "units")$value
  origin_str <- str_match(
    tunits,
    "since\\s+([0-9]{4}-[0-9]{2}-[0-9]{2})(\\s+[0-9:]{2,8})?"
  )[, 2]
  if (is.na(origin_str)) stop("Could not parse time origin from: ", tunits)
  
  origin <- ymd(origin_str)
  
  if (str_detect(tunits, "^seconds")) return(origin + seconds(tvals))
  if (str_detect(tunits, "^minutes")) return(origin + minutes(tvals))
  if (str_detect(tunits, "^hours"))   return(origin + hours(tvals))
  if (str_detect(tunits, "^days"))    return(origin + days(tvals))
  
  stop("Unsupported time units: ", tunits)
}


# Open NetCDF + read coords + oxygen var
nc <- nc_open(f)
# print(nc)

lon   <- ncvar_get(nc, "longitude")
lat   <- ncvar_get(nc, "latitude")
depth <- ncvar_get(nc, "depth")
dates <- parse_nc_time(nc, "time")

# o2 dims: [longitude, latitude, depth, time]
o2_all <- ncvar_get(nc, "o2")

fill_att <- tryCatch(ncatt_get(nc, "o2", "_FillValue")$value, error = function(e) NA_real_)
nc_close(nc)
if (!is.na(fill_att) && !is.nan(fill_att)) {
  o2_all[o2_all == fill_att] <- NA_real_
}


# o2_surf dims: [lon, lat, time]
o2_surf <- o2_all[, , 1, ]


# Spatial mean for each month (over lon/lat)
# time is 3rd dimension after surface extraction
mean_o2_by_time <- apply(o2_surf, 3, mean, na.rm = TRUE)

oxygen_monthly <- tibble(
  date = as.Date(dates),
  year = year(date),
  month = month(date),
  quarter = quarter(date),
  mean_oxygen = as.numeric(mean_o2_by_time)
)

message("Oxygen monthly date range: ",
        format(min(oxygen_monthly$date), "%Y-%m-%d"),
        " to ",
        format(max(oxygen_monthly$date), "%Y-%m-%d"))


# Filter to 1993+
oxygen_monthly <- oxygen_monthly %>%
  filter(date >= ymd("1990-01-01"), date <= ymd("2024-12-31"))

oxygen_quarterly <- oxygen_monthly %>%
  group_by(year, quarter) %>%
  summarise(
    mean_oxygen = mean(mean_oxygen, na.rm = TRUE),
    .groups = "drop"
  )

dir.create("data_clean", showWarnings = FALSE)
write_csv(oxygen_monthly,  "data_clean/oxygen_monthly_cmems_1993_2024.csv")
write_csv(oxygen_quarterly,"data_clean/oxygen_quarterly_cmems_1993_2024.csv")

print(head(oxygen_quarterly))
print(tail(oxygen_quarterly))
