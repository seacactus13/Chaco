
############################################################
# CHACO CANYON ARCHAEOLOGICAL VIEWSHED ANALYSIS
# Individual and Cumulative Viewsheds
# DEM Resolution: 10 meters
############################################################

# 1. LOAD PACKAGES
############################################################

library(terra)
library(sf)
library(viewscape)

# 2. IMPORT ORIGINAL DEM
############################################################

dem <- terra::rast(
  "C:/Users/seaca/Downloads/chaco_dem/chaco_dem/output_hh.tif"
)

print(dem)

# Check original DEM
plot(dem, main = "Original Chaco Canyon DEM")

# 3. CREATE 10-METER DEM
############################################################

dem_10m <- terra::aggregate(
  dem,
  fact = 10,
  fun = mean,
  na.rm = TRUE
)

# Save 10-meter DEM
dem_10m_path <- paste0(
  "C:/Users/seaca/Downloads/chaco_dem/chaco_dem/",
  "Chaco_DEM_10m.tif"
)

terra::writeRaster(
  dem_10m,
  dem_10m_path,
  overwrite = TRUE
)

# Reload saved raster to establish a fresh connection
dem_10m <- terra::rast(dem_10m_path)

# Verify raster
print(dem_10m)
terra::ncell(dem_10m)
terra::global(dem_10m, "mean", na.rm = TRUE)

plot(
  dem_10m,
  main = "Chaco Canyon DEM (10m)"
)

# 4. CREATE ARCHAEOLOGICAL SITE DATA
############################################################

sites <- data.frame(
  
  Site = c(
    "Chetro Ketl",
    "Caso Rinconada",
    "Hugo Pavi",
    "Penasco Blanco",
    "Casa Chiquita",
    "Pueblo Pintado",
    "Pueblo Alto",
    "Guadalupe Ruin",
    "Pueblo Bonito",
    "Tsin Kletsin",
    "Kin Kletso",
    "Aztec Ruins",
    "Una Vida",
    "Wijiji",
    "Kin Klizhin",
    "Pueblo del Arroyo"
  ),
  
  Latitude = c(
    36.06038056,
    36.05378,
    36.05031,
    36.08156389,
    36.06914722,
    35.97694,
    36.06977222,
    35.5163,
    36.0606,
    36.03626,
    36.06516,
    36.83523,
    36.03354,
    36.02629,
    36.02883,
    36.06113889
  ),
  
  Longitude = c(
    -107.954,
    -107.96,
    -107.93,
    -108.003,
    -107.977,
    -107.674,
    -107.96,
    -107.129,
    -107.962,
    -107.958,
    -107.97,
    -108,
    -107.912,
    -107.869,
    -108.073,
    -107.966
  )
)

# Convert coordinates into spatial points
sites_sf <- sf::st_as_sf(
  sites,
  coords = c("Longitude", "Latitude"),
  crs = 4326
)

# Project sites to DEM coordinate system
sites_sf <- sf::st_transform(
  sites_sf,
  terra::crs(dem)
)

# 5. IDENTIFY SITES INSIDE DEM COVERAGE
############################################################

site_values <- terra::extract(
  dem,
  terra::vect(sites_sf)
)

sites_sf$elevation <- site_values[, 2]

# Keep only sites covered by DEM
sites_inside <- sites_sf[
  !is.na(sites_sf$elevation),
]

# Identify sites outside DEM
sites_outside <- sites_sf[
  is.na(sites_sf$elevation),
]

cat("\nSites inside DEM:", nrow(sites_inside), "\n")
cat("Sites outside DEM:", nrow(sites_outside), "\n")

print(sites_inside$Site)

if (nrow(sites_outside) > 0) {
  cat("\nSites outside DEM coverage:\n")
  print(sites_outside$Site)
}

# Plot site locations
plot(
  dem_10m,
  main = "Archaeological Sites within DEM"
)

plot(
  terra::vect(sites_inside),
  add = TRUE,
  col = "red",
  pch = 19
)

# 6. CALCULATE INDIVIDUAL VIEWSHEDS
############################################################

viewsheds <- vector(
  "list",
  nrow(sites_inside)
)

names(viewsheds) <- sites_inside$Site

for (i in seq_len(nrow(sites_inside))) {
  
  cat(
    "\nProcessing viewshed",
    i,
    "of",
    nrow(sites_inside),
    ":",
    sites_inside$Site[i],
    "\n"
  )
  
  viewsheds[[i]] <- viewscape::compute_viewshed(
    dsm = dem_10m,
    viewpoints = sites_inside[i, ],
    offset_viewpoint = 1.75,
    r = 5000,
    method = "plane",
    raster = TRUE
  )
  
  # Save each individual viewshed
  output_name <- paste0(
    "Viewshed_",
    gsub(
      "[^A-Za-z0-9]",
      "_",
      sites_inside$Site[i]
    ),
    ".tif"
  )
  
  terra::writeRaster(
    viewsheds[[i]],
    file.path(
      "C:/Users/seaca/Downloads/chaco_dem/chaco_dem",
      output_name
    ),
    overwrite = TRUE
  )
}

# 7. INSPECT INDIVIDUAL VIEWSHEDS
############################################################

for (i in seq_along(viewsheds)) {
  
  cat("\nViewshed:", names(viewsheds)[i], "\n")
  
  print(
    terra::global(
      viewsheds[[i]],
      c("min", "max"),
      na.rm = TRUE
    )
  )
  
  print(
    terra::freq(viewsheds[[i]])
  )
}

# 8. PLOT INDIVIDUAL VIEWSHEDS
############################################################

for (i in seq_along(viewsheds)) {
  
  visible <- terra::ifel(
    viewsheds[[i]] == 1,
    1,
    NA
  )
  
  plot(
    dem_10m,
    main = paste(
      "Viewshed:",
      names(viewsheds)[i]
    ),
    col = terrain.colors(30)
  )
  
  plot(
    visible,
    add = TRUE,
    col = "red",
    legend = FALSE
  )
  
  plot(
    terra::vect(sites_inside[i, ]),
    add = TRUE,
    col = "blue",
    pch = 19,
    cex = 1.2
  )
}

# 9. COMBINE INDIVIDUAL VIEWSHEDS
############################################################

############################################################
#############################################################
# 9. ALIGN AND COMBINE INDIVIDUAL VIEWSHEDS
############################################################

# Create a new list for aligned viewsheds
viewsheds_aligned <- vector("list", length(viewsheds))

# Align each viewshed to the full 10m DEM
for (i in seq_along(viewsheds)) {
  
  cat("Aligning:", names(viewsheds)[i], "\n")
  
  viewsheds_aligned[[i]] <- terra::resample(
    viewsheds[[i]],
    dem_10m,
    method = "near"
  )
}

# Preserve site names
names(viewsheds_aligned) <- names(viewsheds)

# Start with first aligned viewshed
viewshed_stack <- viewsheds_aligned[[1]]

# Add remaining aligned viewsheds
if (length(viewsheds_aligned) > 1) {
  
  for (i in 2:length(viewsheds_aligned)) {
    
    viewshed_stack <- c(
      viewshed_stack,
      viewsheds_aligned[[i]]
    )
    
  }
}

# Name raster layers
names(viewshed_stack) <- names(viewsheds)

# Check output
print(viewshed_stack)

############################################################
# 10. CALCULATE CUMULATIVE VISIBILITY
############################################################

viewshed_frequency <- terra::app(
  viewshed_stack,
  fun = sum,
  na.rm = TRUE
)

plot(
  viewshed_frequency,
  main = "Chaco Canyon Cumulative Viewshed",
  col = hcl.colors(10, "YlOrRd", rev = TRUE)
)

plot(
  terra::vect(sites_inside),
  add = TRUE,
  col = "black",
  pch = 19
)

terra::global(
  viewshed_frequency,
  "max",
  na.rm = TRUE
)


############################################################
# EXPORT INDIVIDUAL VIEWSHEDS AS PDF
############################################################

pdf(
  "C:/Users/seaca/Downloads/chaco_dem/chaco_dem/Individual_Viewsheds.pdf",
  width = 10,
  height = 8
)

for (i in seq_along(viewsheds)) {
  
  # Display visible areas only
  visible <- terra::ifel(
    viewsheds[[i]] == 1,
    1,
    NA
  )
  
  # Plot underlying DEM
  plot(
    dem_10m,
    main = paste(
      "Terrain Visibility:",
      names(viewsheds)[i]
    ),
    col = terrain.colors(30),
    axes = TRUE
  )
  
  # Overlay visible terrain
  plot(
    visible,
    add = TRUE,
    col = "red",
    legend = FALSE
  )
  
  # Add archaeological site location
  plot(
    terra::vect(sites_inside[i, ]),
    add = TRUE,
    col = "blue",
    pch = 19,
    cex = 1.3
  )
  
  legend(
    "topright",
    legend = c("Visible terrain", "Archaeological site"),
    col = c("red", "blue"),
    pch = c(15, 19),
    bty = "white"
  )
}

dev.off()

pdf(
  "C:/Users/seaca/Downloads/chaco_dem/chaco_dem/Cumulative_Viewshed.pdf",
  width = 10,
  height = 8
)

plot(
  viewshed_frequency,
  main = "Chaco Canyon Cumulative Viewshed",
  col = hcl.colors(10, "YlOrRd", rev = TRUE)
)

plot(
  terra::vect(sites_inside),
  add = TRUE,
  col = "black",
  pch = 19
)

dev.off()

