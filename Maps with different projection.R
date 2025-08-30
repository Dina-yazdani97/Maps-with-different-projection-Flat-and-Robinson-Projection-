# Package Loading ---------------------------------------------------------
pacman::p_load(sf, rnaturalearth, tidyverse, patchwork, extrafont)

# Download country boundaries and ocean data---------------------------------------------
world_countries <- rnaturalearth::ne_countries(
  scale = 'medium', returnclass = 'sf')

world_oceans <- rnaturalearth::ne_download(
  scale = 'medium', 
  type = 'ocean', 
  category = 'physical',
  returnclass = 'sf')

print("Data loaded into 'world_countries' and 'world_oceans'.")

# Projection Definitions --------------------------------------------------
target_crs_robinson <- "ESRI:54030" # Robinson projection
target_crs_flat <- "EPSG:4326"      # WGS84 (Flat projection)

# CRS Transformation -----------------------------------------------------
world_countries_robinson <- world_countries |>
  sf::st_transform(crs = target_crs_robinson)

world_oceans_robinson <- world_oceans |>
  sf::st_transform(crs = target_crs_robinson)

print("Robinson transformation complete.")

# Graticule Creation ------------------------------------------------------
# Robinson projection
graticules_robinson <- st_graticule(
  lat = seq(-90, 90, by = 15), #Grid lines at 15-degree intervals for latitude 
  lon = seq(-180, 180, by = 15), #Grid lines at 15-degree intervals for longitude
  crs = st_crs(4326)           
) |>
  st_transform(crs = target_crs_robinson) 
#WGS84 (Flat projection)
graticules_flat <- st_graticule(
  lat = seq(-90, 90, by = 15), 
  lon = seq(-180, 180, by = 15), 
  crs = st_crs(4326)           
)
print("Graticules created.")

# Creation Maps -----------------------------------------------------------

create_map <- function(countries_data, oceans_data, graticules_data, 
                       title, crs_type) {
  ggplot() + 
    geom_sf(
      data = oceans_data,
      fill = "deepskyblue",      
      color = NA,                
      linewidth = 0
    ) +
    geom_sf(
      data = graticules_data,
      color = "#EEDFCC",           
      linewidth = 0.1,      
      linetype = "solid"         
    ) +
    geom_sf(
      data = countries_data,
      fill = "gray90",         
      color = "black",            
      linewidth = 0.1           
    ) +
    ggtitle(title) + 
    theme_minimal() +
    theme(
      text = element_text(family = "Times New Roman"), 
      plot.title = element_text(hjust = 0.5, size = 12),
      panel.grid = element_blank(),    
      axis.text = element_blank(),      
      axis.title = element_blank(),   
      panel.background = element_blank(),
      plot.margin = margin(5, 5, 5, 5)
    )
}

# Robinson Plot -----------------------------------------------------------
plot_robinson <- create_map(
  world_countries_robinson, 
  world_oceans_robinson, 
  graticules_robinson,
  "Robinson Projection",
  "Robinson"
)

# Flat Plot ---------------------------------------------------------------
plot_flat <- create_map(
  world_countries, 
  world_oceans, 
  graticules_flat,
  "Flat Projection",
  "Flat"
)

print("Maps created successfully.")

#  Combination Map --------------------------------------------------------
combined_plot <- plot_flat + plot_robinson +
  plot_layout(ncol = 2) +
  plot_annotation(
    title = "Comparison of Map Projections",
    theme = theme(
      plot.title = element_text(
        family = "Times New Roman", 
        hjust = 0.5, 
        size = 16,
        face = "bold"
      )
    )
  )

print(combined_plot)

# Saving Maps -------------------------------------------------------------
ggsave("robinson_map.png", plot_robinson, width = 10, height = 6, dpi = 300, bg = "white")
ggsave("flat_map.png", plot_flat, width = 10, height = 6, dpi = 300, bg = "white")
ggsave("combined_maps.png", combined_plot, width = 16, height = 8, dpi = 300, bg = "white")

print("Maps saved successfully.")
