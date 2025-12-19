#### Aarons map
library(giscoR)
library(elevatr)
library(terra)
library(tmap)

## Get DEM for Switzerland ##
ch <- gisco_get_countries(country = "Switzerland", resolution = "03")
mdt <- get_elev_raster(ch, z = 10)
dem <- terra::rast(mdt)
dem_masked <- terra::mask(dem, vect(ch))

## Calculate hillshade ##
slope <- terra::terrain(dem_masked, "slope", unit = "radians")
aspect <- terra::terrain(dem_masked, "aspect", unit = "radians")
hill_270 <- terra::shade(slope, aspect, angle = 40, direction = 270, normalize = T)
hill_315 <- terra::shade(slope, aspect, angle = 40, direction = 315, normalize = T)
hill_combo <- (hill_270 + hill_315) / 2

## import nutcracker data ##
nucra_2_6_diff <- rast(readRDS("C:/Users/kfrac/Documents/biotic_interactions/data/nucra_2_6_diff.rds"))
nucra_8_5_diff <- rast(readRDS("C:/Users/kfrac/Documents/biotic_interactions/data/nucra_8_5_diff.rds"))
nucra_cur_diff <- rast(readRDS("C:/Users/kfrac/Documents/biotic_interactions/data/nucra_cur_diff.rds"))

stack <- c(nucra_cur_diff, nucra_2_6_diff, nucra_8_5_diff)
names(stack) <- c("Current", "Scenario 2.6°", "Scenario 8.5°")

## plot ##

#single scenario
tm_shape(hill_combo) +
  tm_raster(col.scale = tm_scale(values = gray(0:100 / 100), n = 100),
            col.legend = tm_legend_hide()) +
  tm_shape(nucra_2_6_diff) +
  tm_raster(col.scale = tm_scale_continuous(values = "brewer.rd_bu"),
            col_alpha = 0.75,
            col.legend = tm_legend(
              title = "",
              reverse = TRUE,
              orientation = "landscape",
              position = c(0.2, 0.1),
              frame = FALSE))

# facetted stack
tm_shape(hill_combo) +
  tm_raster(col.scale = tm_scale(values = gray(0:100 / 100), n = 100),
            col.legend = tm_legend_hide()) +
  tm_shape(stack) +
  tm_raster(col.scale = tm_scale_continuous(values = "-brewer.rd_bu"),
            col.free = FALSE,
            col.legend = tm_legend(title = "", reverse = TRUE),
            col_alpha = 0.75) +
  tm_facets(ncol = 1)
