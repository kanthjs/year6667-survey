
# map graph to leaf_blast_pc to Thai maplibrary(sf)
library(ggplot2)
library(ggspatial)
library(rnaturalearthdata)
library(rnaturalearth)

# Get Thailand map data
thailand_map <- ne_countries(country = "Thailand", scale = "medium", returnclass = "sf")

# create map showing leaf_blast_idx
ggplot(data = thailand_map) +
  geom_sf() +
  geom_point(data = blast_epi, aes(x = lon, y = lat, color = leaf_blast_idx), size = 3, alpha = 0.7) +
  scale_color_viridis_d(option = "D", name = "Leaf Blast Index") +
  labs(title = "Leaf Blast Incidence in Thailand",
       x = "Longitude",
       y = "Latitude") +
  theme_minimal() +
  annotation_scale(location = "bl", width_hint = 0.2) +
  annotation_north_arrow(location = "tl", which_north = "true", 
                         pad_x = unit(0.75, "in"), pad_y = unit(0.5, "in"),
                         style = north_arrow_fancy_orienteering)
