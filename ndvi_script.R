# 1. Load required packages
library(terra)
library(sf)
library(ggplot2)
library(tidyterra)

# 2. Load bands and calculate NDVI
red <- rast("data/Sentinel2_bands/S2_B4_Red.tif")
nir <- rast("data/Sentinel2_bands/S2_B8_NIR.tif")
ndvi <- (nir - red) / (nir + red)
names(ndvi) <- "NDVI"

# 3. Read CSV, convert to sf, and reproject to match the NDVI raster
sites_df <- read.csv("data/chaco_sites.csv")
sites_sf <- st_as_sf(sites_df, 
                     coords = c("longitude", "latitude"), # Update to your column names
                     crs = 4326)
sites_proj <- st_transform(sites_sf, crs(ndvi))

# 4. Crop points to the exact bounding box of the NDVI raster
sites_cropped <- suppressWarnings(st_crop(sites_proj, st_bbox(ndvi)))

# 5. Calculate a 2%–98% Percent Clip stretch
stretch_limits <- as.numeric(global(ndvi, quantile, probs = c(0.02, 0.98), na.rm = TRUE))

# 6. Plot without latitude/longitude labels or gridlines
ggplot() +
  geom_spatraster(data = ndvi, maxcell = Inf) +
  
  scale_fill_gradientn(
    colours = c("#8c510a", "#d8b365", "#f6e8c3", "#c7eae5", "#5ab4ac", "#01665e", "#00441b"),
    limits = stretch_limits,
    oob = scales::squish,
    na.value = "transparent",
    name = "NDVI"
  ) +
  
  geom_sf(data = sites_cropped, 
          color = "black",
          fill = "red",
          shape = 21,
          size = 2.5, 
          stroke = 0.8) +
  
  coord_sf(xlim = c(ext(ndvi)$xmin, ext(ndvi)$xmax),
           ylim = c(ext(ndvi)$ymin, ext(ndvi)$ymax),
           expand = FALSE) +
  
  labs(title = "NDVI of Chaco Canyon") +
  
  # Removes all axis text, ticks, titles, and background gridlines
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", color = "skyblue", margin = margin(b = 10)),
    legend.position = "right",
    legend.title = element_text(color = "skyblue", face = "bold"),
    legend.text = element_text(color = "skyblue"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8)
  )

# 7. Export high-resolution map
ggsave("chaco_ndvi_clean.png", width = 10, height = 8, dpi = 300)
