#### 1. Libraries ####

libs <- c(
  "terra",
  "geodata",
  "sf",
  "tidyverse",
  "rayshader",
  "elevatr"
)

installed_libraries <- libs %in% rownames(
  installed.packages()
)

if(any(installed_libraries == F)){
  install.packages(
    libs[
      !installed_libraries
    ],
    dependencies = T
  )
}

invisible(lapply(
  libs, library,
  character.only = T
))

#### 2. Loading the data ####

power_plant_df <- read.csv(
  "global_power_plant_database.csv"
)

head(power_plant_df)

country_power_plant_df <- power_plant_df |>
  dplyr::filter(
    country == "VEN"
  ) |>
  dplyr::select(
    latitude,
    longitude,
    primary_fuel
  )

summary(as.factor(country_power_plant_df$primary_fuel))

country_power_plant_sf <- country_power_plant_df |>
  sf::st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326
  )

#### 3. Get the national boundaries ####

country_sf <- st_read("Estados_Venezuela.shp") |>
  sf::st_as_sf() |>
  sf::st_transform(crs = 4326)

#### 4. DEM ####

elev <- elevatr::get_elev_raster(
  locations = country_sf,
  z = 6,
  clip = "locations"
)

elev_lambert <- elev |>
  terra::rast() |>
  terra::project("EPSG:4326") 

elmat <- elev_lambert |>
  rayshader::raster_to_matrix()

# Other option to only get the country border
elev_crop <- terra::mask(elev_lambert, country_sf)
elev_filled <- terra::focal(elev_crop, w = 3, fun = mean, na.rm = TRUE)
elmat <- rayshader::raster_to_matrix(terra::cover(elev_crop, elev_filled))

#### 5. Power Plants within Borders ####

country_points <- sf::st_intersection(
  country_power_plant_sf,
  country_sf
) |>
  sf::st_transform(crs = "EPSG:4326")

#### 6. Render scene ####

h <- nrow(elmat)
w <- ncol(elmat)

elmat |>
  rayshader::height_shade(
    texture = colorRampPalette(
      c(
        "gray90",
        "grey60"
      )
    )(128)
  ) |>
  rayshader::plot_3d(
    elmat,
    zscale = 60,
    solid = F,
    shadow = T,
    shadow_darkness = 0.5,
    background = "white",
    windowsize = c(w/2, h/2),
    zoom = .75,
    phi = 88,
    theta = 0
  )

#### 7. Render points ####

# Define the colors based on the primary_fuel column
# Assuming country_points is a data frame or tibble-like object
point_colors <- ifelse(
  country_points$primary_fuel == "Gas",
  "#FEEA3D", # Orange/Yellow for Gas
  ifelse(
    country_points$primary_fuel == "Hydro",
    "#1F78B4", # A shade of Blue for Hydro (can use any blue, e.g., "#1F78B4")
    "#FFFFFF" # A default color for any other value, if necessary
  )
)

coords <- sf::st_coordinates(
  country_points
)

long <- coords[,"X"]
lat <- coords[,"Y"]

rayshader::render_points(
  lat = lat,
  long = long,
  extent = elev_lambert,
  heightmap = elmat,
  zscale = 40,
  size = 5,
  color = point_colors,
  offset = 2
)

#### 8. Render object ####

imgname <- "3d_power_plant_venezuela.png"

rayshader::render_highquality(
  filename = imgname,
  preview = T,
  light = F,
  point_radius = 5,
  point_material = rayrender::light,
  point_material_args = list(
    intensity = 15
  ),
  clamp_value = 5,
  min_variance= 1e-15,
  samples = 800,
  sample_method = "sobol",
  denoise = TRUE,
  interactive = F,
  parallel = T,
  width = w/2,
  height = h/2
)

#### Links ####

# World Resources Institute
# https://datasets.wri.org/