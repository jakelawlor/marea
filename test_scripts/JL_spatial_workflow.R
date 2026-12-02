library(marea)
library(stars)
library(terra)
library(sf)

# Your prepared stars object
data("glorys_bottom_temperature")


# subset to July temperatures every other year (just to reduce number of plots)
stars_obj <- ea.subset.spatial.dims(glorys_bottom_temperature,
                                    years = seq(2016, 2026, by = 2),
                                    month = 7)
                        


# convert to other spatial types for testing ------------------------------
target_var <- "bottomT_value"       
target_var_short <- stringr::str_remove(target_var, "_value")

# isolate stars
stars_obj <- stars_obj[target_var]
star <- stars_obj@data
names(star) <- target_var_short

# Convert to terra
rast <- terra::rast(star)
terra::time(rast) <- stars::st_get_dimension_values(star, "time")
names(rast) <- paste0(terra::time(rast))

# Convert to sf points 
star_small <- star[, , , ]
pts <- sf::st_as_sf(
  star_small,
  as_points = TRUE,
  long = TRUE,
  na.rm = TRUE
)

# Shared metadata
meta <- list(
  data_type = "Bottom temperature - July",
  region = "Northwest Atlantic",
  time_descriptor = "annual",
  units = "degC"
)

data("satellite_ocean_colour")
satellite_ocean_colour
satellite_ocean_colour2
plot(satellite_ocean_colour, 
     style = "contour",
     contour.type = "aggregate",
     contour.bw = 15,
     coastline_region = "shape") + 
  labs(subtitle = "",
       fill = "Start of Bloom")


# create ea data with each type -----------------------------------------
ea_star <- do.call(
  marea::ea_spatial,
  c(list(data = star, value_col = target_var_short), meta)
)

ea_rast <- do.call(
  marea::ea_spatial,
  c(list(data = rast, value_col = names(rast)), meta)
)

ea_sf <- do.call(
  marea::ea_spatial,
  c(list(data = pts, value_col = target_var_short), meta)
)



# inspect results ---------------------------------------------------------
names(ea_star@data)
names(ea_rast@data)
names(ea_sf@data)


methods::validObject(ea_star)
methods::validObject(ea_rast)
methods::validObject(ea_sf)

stars::st_get_dimension_values(ea_star@data, "time")
terra::time(ea_rast@data)
unique(ea_sf@data$time)



# test plot types for stars -----------------------------------------------
plot(ea_star, style = "fill",
     coastline_region = "nw_atlantic") + 
  facet_wrap(~time, nrow=1)

plot(ea_star, 
   style = "contour", 
   contour.bw = 5,
   coastline_fill = "grey20") + 
  facet_wrap(~time, nrow = 1)

plot(ea_star, 
   style = "contour", 
   contour.type = "aggregate", 
   contour.bw = 2,
   coastline_region = "shape")

plot(ea_star,
     style = "trend",
     coastline_fill = "grey50")

# subset to value range to plot area
ea_star2 <- ea.subset.spatial.values(ea_star, 
                                     variable = target_var,
                                     value_range = c(8,Inf))
plot(ea_star2, style = "area") +
  facet_wrap(~time)



# test plots for spatraster -----------------------------------------------
plot(ea_rast, style = "fill") +
  facet_wrap(~lyr)

plot(ea_rast, 
   style = "contour", 
   contour.bw = 2,
   coastline_region = "shape") + 
  facet_wrap(~lyr)

plot(ea_rast, 
   style = "contour", 
   contour.type = "aggregate", 
   contour.bw = 2,
   coastline_region = "shape") 

# subset for area plot
ea_rast2 <- ea.subset.spatial.values(ea_rast,
                                     value_range = c(10,Inf))
plot(ea_rast2, style = "area") + 
  facet_wrap(~lyr)

# test trend plot
plot(ea_rast, style = "trend")




# test functions for sf ---------------------------------------------------
plot(ea_sf, style = "fill", point_size = .1) + 
  facet_wrap(~time)

plot(ea_sf, style = "contour")


# subset for area plot 
ea_sf2 <- ea.subset.spatial.values(ea_sf, 
                                   target_var, 
                                   value_range = c(0,90))
plot(ea_sf2, style = 'area', point_size = .1) +
  facet_wrap(~time)

plot(ea_sf2, style = 'bubble')




# subset to a target shape ---------------------------------------------------------

library(Mar.data) # available from https://github.com/PopulationEcologyDivision/Mar.data
library(sf)
data("LFAs_sf")

lfa_33 <- LFAs_sf %>%
  filter(LFA == "33") %>%
  st_transform(crs = st_crs(glorys_bottom_temperature@data)) # use same CRS as the data for spatial operations


ea_star_lfa <- ea.subset.spatial.dims(ea_star, 
                                      shape = lfa_33)
plot(ea_star_lfa, 
     style = "fill",
   coastline_region = "shape") + 
  geom_sf(data = lfa_33,
          color = "red", fill = "transparent") + facet_wrap(~time)


plot(ea_star_lfa, 
     style = "contour",
     contour.type = "aggregate",
     coastline_region = c(-67, -61, 42, 46)) +
  geom_sf(data = lfa_33,
          color = "darkred",
          fill = "transparent",
          linewidth = .8)

?ea.subset.spatial.values

ea_star_lfa_env <- ea.subset.spatial.values(ea_star_lfa,
                                            variable = "bottomT_value",
                                            value_range = c(10,20))


plot(ea_star_lfa_env,
     style = "area",
     
     coastline_region = c(-67, -61, 42, 46)
     ) + 
  geom_sf(data = lfa_33,
          color = "darkred",
          fill = "transparent",
          linewidth = .8)+
  facet_wrap(~time, nrow = 1) + 
  labs(subtitle  = "annual | areas 10-Inf°C")


plot(ea_star_lfa,
     style = "trend") +
  geom_sf(data = lfa_33,
          color = "darkred",
          fill = "transparent",
          linewidth = .8)


ea_rast_lfa <- ea.subset.spatial.dims(ea_rast, shape = lfa_33)
plot(ea_rast_lfa, 
   style = "fill",
   coastline_region = "nw_atlantic") + 
  geom_sf(data = lfa_33,
          color = "red", fill = "transparent") + 
  facet_wrap(~lyr)

plot(ea_rast_lfa,
     style = "trend",
     coastline_region = "buffer") +
  geom_sf(data = lfa_33, color = "black", fill = "transparent")

ea_sf_lfa <- ea.subset.spatial.dims(ea_sf, shape = lfa_33)
plot(ea_sf_lfa, 
   style = "fill",
   point_size = .9) + 
  geom_sf(data = lfa_33,
          color = "red", fill = "transparent") + 
  facet_wrap(~time)
  






data("satellite_ocean_colour")



