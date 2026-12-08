# Install packages if necessary
packages <- c("terra", "sf", "leastcostpath")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

# Load packages
library(terra)
library(sf)
library(leastcostpath)

# Import DEM
dem <- rast("C:/Users/seaca/Downloads/chaco_dem/chaco_dem/output_hh.tif")

# Examine DEM
print(dem)
print(crs(dem))
print(res(dem))

# Make sure DEM has a coordinate system
if (terra::crs(dem) == "") {
  stop("DEM has no defined coordinate system.")
}

# Tobler analysis requires meaningful horizontal distances.
# Reproject only if the DEM is geographic.
if (terra::is.lonlat(dem)) {
  dem <- terra::project(
    dem,
    "EPSG:26913",
    method = "bilinear"
  )
}

plot(dem, main = "Original Chaco Canyon DEM")

# Archaeological site coordinates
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
sites_sf <- st_as_sf(
  sites,
  coords = c("Longitude", "Latitude"),
  crs = 4326
)

# Project points to match DEM
sites_sf <- st_transform(
  sites_sf,
  crs(dem)
)

# Display archaeological locations
plot(dem, main = "Chaco Canyon Archaeological Sites")

plot(
  st_geometry(sites_sf),
  add = TRUE,
  col = "red",
  pch = 19
)

# Aggregate DEM
dem_30m <- aggregate(
  dem,
  fact = 30,
  fun = mean,
  na.rm = TRUE
)

# Examine new DEM
print(dem_30m)
print(res(dem_30m))

# Plot aggregated DEM
plot(
  dem_30m,
  main = "Chaco Canyon DEM - 30 Meter Resolution",
  col = terrain.colors(30)
)

# Save aggregated DEM
writeRaster(
  dem_30m,
  "Chaco_DEM_30m.tif",
  overwrite = TRUE
)

# Extract DEM elevation at archaeological locations
site_elevations <- terra::extract(
  dem_30m,
  terra::vect(sites_sf)
)

# Attach elevations to site data
sites_sf$DEM_Elevation <- site_elevations[, 2]

# Identify sites inside DEM
sites_inside <- sites_sf[
  !is.na(sites_sf$DEM_Elevation),
]

# Identify sites outside DEM
sites_outside <- sites_sf[
  is.na(sites_sf$DEM_Elevation),
]

# Display results
cat("Sites inside DEM:", nrow(sites_inside), "\n")

cat("Sites outside DEM:", nrow(sites_outside), "\n")

cat("\nSites excluded from analysis:\n")

print(sites_outside$Site)

# Check for duplicate raster cells
site_cells <- terra::cellFromXY(
  dem_30m,
  st_coordinates(sites_inside)
)

if (anyDuplicated(site_cells)) {
  stop("Two or more sites occupy the same 30m raster cell. Use a finer resolution.")
}

# Save included sites
st_write(
  sites_inside,
  "Chaco_Sites_30m.gpkg",
  delete_dsn = TRUE
)

# Define Tobler's Hiking Function
tobler_function <- function(slope) {
  
  (6 * exp(-3.5 * abs(slope + 0.05))) / 3.6
  
}

# Create Tobler cost surface
tobler_surface <- leastcostpath::create_slope_cs(
  
  x = dem_30m,
  
  cost_function = tobler_function,
  
  neighbours = 16
  
)

# Display cost surface information
print(tobler_surface)

# Calculate all least-cost paths
all_paths <- leastcostpath::create_FETE_lcps(
  
  x = tobler_surface,
  
  locations = sites_inside,
  
  cost_distance = TRUE,
  
  ncores = 1
  
)

# Examine results
print(all_paths)

# Number of paths
cat(
  "Total least-cost paths:",
  nrow(all_paths),
  "\n"
)

# Attach site names to routes
all_paths$Origin <- sites_inside$Site[
  all_paths$origin_ID
]

all_paths$Destination <- sites_inside$Site[
  all_paths$destination_ID
]

# Calculate path length in kilometers
all_paths$Distance_km <- as.numeric(
  st_length(all_paths)
) / 1000

# Convert travel time
all_paths$Travel_Minutes <- all_paths$cost / 60

all_paths$Travel_Hours <- all_paths$cost / 3600

# Create summary table
path_summary <- st_drop_geometry(all_paths)[
  ,
  c(
    "Origin",
    "Destination",
    "Distance_km",
    "Travel_Minutes",
    "Travel_Hours"
  )
]

# Display summary
print(path_summary)

# Export summary
write.csv(
  path_summary,
  "Chaco_Tobler_LCP_Summary.csv",
  row.names = FALSE
)

# Plot DEM
plot(
  dem_30m,
  main = "Chaco Canyon - Tobler Least-Cost Paths",
  col = terrain.colors(30)
)

# Create colors for each origin
route_colors <- grDevices::hcl.colors(
  nrow(sites_inside),
  palette = "Dark 3"
)

# Plot individual paths
for (i in seq_len(nrow(all_paths))) {
  
  plot(
    st_geometry(all_paths[i, ]),
    add = TRUE,
    col = route_colors[all_paths$origin_ID[i]],
    lwd = 1
  )
  
}

# Plot archaeological locations
plot(
  st_geometry(sites_inside),
  add = TRUE,
  col = "black",
  pch = 19,
  cex = 1.2
)

# Add labels
text(
  st_coordinates(sites_inside),
  labels = sites_inside$Site,
  pos = 3,
  cex = 0.65
)

# Add legend
legend(
  "topright",
  legend = sites_inside$Site,
  col = route_colors,
  lty = 1,
  lwd = 2,
  cex = 0.55,
  bty = "n"
)

# Calculate cumulative path density
lcp_density <- leastcostpath::create_lcp_density(
  
  x = dem_30m,
  
  lcps = all_paths,
  
  rescale = FALSE
  
)

# Plot path density
plot(
  lcp_density,
  main = "Chaco Canyon - Least-Cost Path Density",
  col = hcl.colors(
    20,
    palette = "YlOrRd",
    rev = TRUE
  )
)

# Add archaeological sites
plot(
  terra::vect(sites_inside),
  add = TRUE,
  col = "blue",
  pch = 19
)

# Export density raster
writeRaster(
  lcp_density,
  "Chaco_LCP_Density_30m.tif",
  overwrite = TRUE
)

# Export all paths
st_write(
  all_paths,
  "Chaco_Tobler_All_Paths.gpkg",
  delete_dsn = TRUE
)

cat("\nAnalysis complete!\n")

cat("Files created:\n")
cat("1. Chaco_DEM_30m.tif\n")
cat("2. Chaco_Sites_30m.gpkg\n")
cat("3. Chaco_Tobler_LCP_Summary.csv\n")
cat("4. Chaco_Tobler_All_Paths.gpkg\n")
cat("5. Chaco_LCP_Density_30m.tif\n")
