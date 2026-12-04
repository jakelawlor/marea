# Example script to get apparent fishing effort data from 
# Global Fishing Watch (requires API)

# Check/install remotes
remotes::install_github("GlobalFishingWatch/gfwr",
                        dependencies = TRUE)

# requires a token. see tutorial here:
# https://github.com/GlobalFishingWatch/gfwr

library(gfwr)
library(sf)
library(dplyr)
library(ggplot2)


# save token to r environment
usethis::edit_r_environ() # add item for GFW_TOKEN
key <- Sys.getenv("GFW_TOKEN")

# Reload environment variables
readRenviron("~/.Renviron")

world <- rnaturalearth::ne_countries(returnclass = "sf")

# approximate Scotian Shelf bounding box
region <- st_bbox(
  c(xmin = -70, xmax = -50,
    ymin = 40, ymax = 55),
  crs = 4326
) |>
  st_as_sfc() |>
  st_as_sf()

ggplot() +
  geom_sf(data = world) + 
  geom_sf(data = region, fill = "transparent", color = "red") 

# get gfw data
fishing <- gfw_ais_fishing_hours(
  spatial_resolution = "LOW",
  temporal_resolution = "MONTHLY",
  group_by = "GEARTYPE",
  start_date = "2023-05-01",
  end_date = "2023-08-01",
  region_source = "USER_SHAPEFILE",
  region = region,
  #key = Sys.getenv("GFW_TOKEN")
)

# fix column names
fishing <- fishing %>% janitor::clean_names()
fishing %>% glimpse()


# plot
sf_use_s2(F)
fishing %>%
  ggplot(aes(x = lon, y = lat, fill = apparent_fishing_hours)) + 
  geom_sf(data = world %>% st_crop(region), inherit.aes=F) +
  geom_tile() + 
  facet_wrap(~time_range)
