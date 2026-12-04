# demo script to download data from MOM6 / CEFI

library(ncdf4)
library(stars)
library(sf)
library(dplyr)
library(lubridate)
library(stringr)

# large zooplankton production. See all variables here:
# https://psl.noaa.gov/cefi_portal/data_index/cefi_data_indexing.Projects.CEFI.regional_mom6.cefi_portal.northwest_atlantic.full_domain.hindcast.html
var_name <- "jprod_nlgz_100"

lonmin <- -67.74250; lonmax <- -54.90132
latmin <- 40.04343;  latmax <- 47.83333

start <- Sys.Date() - years(4)
end   <- Sys.Date()

# OPeNDAP data source
my_ds <- paste0(
  "https://psl.noaa.gov/thredds/dodsC/Projects/CEFI/",
  "regional_mom6/cefi_portal/northwest_atlantic/full_domain/",
  "hindcast/monthly/regrid/r20250715/",
  var_name, ".nwa.full.hcast.monthly.regrid.r20250715.199301-202312.nc"
)

# open remote NetCDF
nc <- nc_open(my_ds)

lon <- ncvar_get(nc, "lon")
lat <- ncvar_get(nc, "lat")
time <- seq(as.Date("1993-01-01"), by = "month",
            length.out = length(ncvar_get(nc, "time")))

# select spatial and temporal extent
ix <- which(lon >= lonmin & lon <= lonmax)
iy <- which(lat >= latmin & lat <= latmax)
it <- which(time >= start & time <= end)

# Download data
values <- ncvar_get(
  nc, var_name,
  start = c(min(ix), min(iy), min(it)),
  count = c(length(ix), length(iy), length(it)),
  collapse_degen = FALSE
)

nc_close(nc)

# Convert to stars
df1 <- st_as_stars(values)

# reconstruct dimensions with names
df1 <- st_set_dimensions(df1, 1, values = lon[ix], names = "longitude")
df1 <- st_set_dimensions(df1, 2, values = lat[iy], names = "latitude")
df1 <- st_set_dimensions(df1, 3, values = time[it], names = "time")

names(df1) <- var_name

df1 <- st_set_crs(df1, 4326)

# convert to ea_spatial
cefi_zooplankton <- as_ea_spatial(
  x = df1,
  value_col  =  "jprod_nlgz_100",
  data_type    = "Large zooplankton production",
  units        = "mol N/m2/s",
  region       = "Northwest Atlantic",
  time_descriptor = sprintf("Monthly data %s→%s", 
                            str_sub(
                              first(stars::st_get_dimension_values(df1,"time")),
                              1,7), 
                            str_sub(
                              last(stars::st_get_dimension_values(df1,"time")),
                              1,7)
  ),  
  source_citation = "NOAA CEFI - MOM6/COBALT Regional Ocean Model",
  temporal_coverage = sprintf("%s to %s", 
                              str_sub(
                                first(stars::st_get_dimension_values(df1,"time")),
                                1,7), 
                              str_sub(
                                last(stars::st_get_dimension_values(df1,"time")),
                                1,7)),
  variable_name = "bottomT",
  dataset_id   = paste(my_ds)
)

plot(cefi_zooplankton, style = "fill") + 
  facet_wrap(~time)

# script to save:
# usethis::use_data(cefi_zooplankton, overwrite=TRUE)


