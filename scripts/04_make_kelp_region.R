library(ncdf4)
library(tidyverse)

nc <- nc_open("data_raw/LandsatKelpBiomass_2025_Q3_v2_withmetadata.nc")

yr  <- ncvar_get(nc, "year")
qtr <- ncvar_get(nc, "quarter")
lat <- ncvar_get(nc, "latitude")
lon <- ncvar_get(nc, "longitude")

# SST used latitude 32–35 and longitude 239–242 (degrees_east, 0–360)
# Convert 239–242 to -121 to -118 (standard -180..180)
lat_min <- 32
lat_max <- 35
lon_min <- -121
lon_max <- -118

idx <- which(lat >= lat_min & lat <= lat_max &
               lon >= lon_min & lon <= lon_max)

cat("Number of kelp pixels in region:", length(idx), "\n")
cat("Lat range in region:", range(lat[idx]), "\n")
cat("Lon range in region:", range(lon[idx]), "\n")

# Read kelp variables (station x time matrices)
bio  <- ncvar_get(nc, "biomass")  # wet Kg/900m^2 pixel
area <- ncvar_get(nc, "area")     # m^2 canopy/900m^2 pixel

nc_close(nc)

bio[bio == -1] <- NA
area[area == -1] <- NA

bio_sub  <- bio[idx, ]
area_sub <- area[idx, ]

mean_bio_by_time  <- colMeans(bio_sub,  na.rm = TRUE)
mean_area_by_time <- colMeans(area_sub, na.rm = TRUE)

kelp_region <- tibble(
  year = yr,
  quarter = qtr,
  mean_biomass = mean_bio_by_time,
  mean_area = mean_area_by_time
) %>%
  filter(
    (year > 1990 | (year == 1990 & quarter >= 1)),
    (year < 2024 | (year == 2024 & quarter <= 4))
  )

print(head(kelp_region))
print(tail(kelp_region))
