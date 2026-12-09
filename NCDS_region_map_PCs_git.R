## Creating a map of NCDS regions showing average PCs ###

library(sf)
library(dplyr)
library(ggplot2)
library(patchwork)
library(magick)

ncds_map <- st_read("/Registrar_Generals_Standard_Regions/Registrar_Generals_Standard_Regions.shp")
head(ncds_map)
plot(st_geometry((ncds_map)))

#Add Scotland
scot_map <- st_read("/DS_10283_2409/Scotland_boundary/Scotland boundary.shp")
head(scot_map)
scot_map <- scot_map %>% mutate(Shape_Leng=NA,
                   Shape_Area=NA)
scot_map <- scot_map %>% rename(Name=NAME)
head(scot_map)
scot_map <- st_transform(scot_map, st_crs(ncds_map))

names(ncds_map)
names(scot_map)
uk_map<- rbind(ncds_map, scot_map)

#Read in PC averages
pc_means <- read.csv("/pc_region_means.csv")
head(pc_means)

#Make sure region names match
unique(uk_map$Name)

unique(pc_means$n0region_rec)

#Rename to match
pc_means <- pc_means |>
  mutate(
    n0region_rec = recode(
      n0region_rec,
      "E&W Riding" = "East and West Ridings", 
      "South East" = "London and South East", 
      "East" = "Eastern",
      "Midlands" = "Midland",
      "North" = "Northern", 
      "North Midlands" = "North Midland", 
      "North West" = "North Western", 
      "South" = "Southern", 
      "South West" = "South Western"
    )
  )
unique(pc_means$n0region_rec)

#Join means and map
map_data <- uk_map |>
  left_join(pc_means,
            by = c("Name" = "n0region_rec"))

map_data <- map_data %>%
  mutate(
    PC_fac = factor(PC, levels = paste0("PC", 1:20))
  )

#Simplify because otherwise map data is huge
library(sf)
library(rmapshaper)

uk_map_simple <- uk_map %>%
  ms_simplify(
    keep = 0.05,
    keep_shapes = TRUE
  )

map_data <- uk_map_simple %>%
  left_join(
    pc_means,
    by = c("Name" = "n0region_rec")
  ) %>%
  mutate(
    PC_fac = factor(PC, levels = paste0("PC", 1:20))
  )
#Plot map for just PC1
map_data %>% filter(PC=="PC1") %>%
ggplot() +
  geom_sf(aes(fill = mean_PC),
          colour = "white",
          linewidth = 0.4) +
  scale_fill_viridis_c() +
  theme_void() +
  labs(fill = "Mean PC")

ggplot(map_data) +
  geom_sf(
    aes(fill = mean_PC),
    colour = "white",
    linewidth = 0.2
  ) +
  facet_wrap(~ PC_fac, ncol = 5) +
  scale_fill_viridis_c() +
  theme_void() +
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "bottom"
  ) +
  labs(fill = "Mean PC")

###Plot PGI by region
PGI <- read.csv("/PGI_by_region.csv")
head(PGI)

#Rename to match
PGI <- PGI |>
  mutate(
    term = recode(
      term,
      "n0region_recE&W Riding" = "East and West Ridings", 
      "n0region_recSouth East" = "London and South East", 
      "n0region_recEast" = "Eastern",
      "n0region_recMidlands" = "Midland",
      "n0region_recNorth" = "Northern", 
      "n0region_recNorth Midlands" = "North Midland", 
      "n0region_recNorth West" = "North Western", 
      "n0region_recSouth" = "Southern", 
      "n0region_recSouth West" = "South Western",
      "n0region_recScotland" = "Scotland",
      "n0region_recWales" = "Wales"
    )
  )
unique(PGI$term)

#Join PGI and map
map_data2 <- map_data |>
  left_join(PGI,
            by = c("Name" = "term"))

#Plot map for average PGI
pgi_map<- map_data2 %>%
  ggplot() +
  geom_sf(aes(fill = estimate),
          colour = "white",
          linewidth = 0.4) +
  scale_fill_viridis_c() +
  theme_void() +
  labs(fill = "Mean PGI")

#Add major cities

cities <- tibble(
  city = c(
    "London",
    "Birmingham",
    "Glasgow",
    "Liverpool",
    "Manchester",
    "Sheffield",
    "Leeds",
    "Edinburgh",
    "Bristol",
    "Nottingham"
  ),
  lon = c(
    -0.1276,
    -1.8904,
    -4.2518,
    -2.9916,
    -2.2426,
    -1.4701,
    -1.5491,
    -3.1883,
    -2.5879,
    -1.1581
  ),
  lat = c(
    51.5072,
    52.4862,
    55.8642,
    53.4084,
    53.4808,
    53.3811,
    53.8008,
    55.9533,
    51.4545,
    52.9548
  )
)

cities_sf <- st_as_sf(
  cities,
  coords = c("lon", "lat"),
  crs = 4326
)

# Make city points use exactly the same coordinate system as your map
cities_sf <- st_transform(cities_sf, st_crs(map_data))

#Plot map for average PGI
pgi_map_cities<- map_data2 %>%
  ggplot() +
  geom_sf(aes(fill = estimate),
          colour = "white",
          linewidth = 0.4) +
# Add cities
geom_sf(
  data = cities_sf,
  inherit.aes = FALSE,
  size = 2
) +
  # Add city names
  geom_sf_text(
    data = cities_sf,
    aes(label = city),
    inherit.aes = FALSE,
    nudge_y = 15000,
    size = 3
  ) +
  scale_fill_viridis_c() +
  theme_void() +
  labs(fill = "Mean PGI")

#Try with ggrepel to fix labellng so they don't overlap
library(ggrepel)

city_coords <- cities_sf %>%
  cbind(st_coordinates(.)) %>%
  st_drop_geometry()

city_coords <- city_coords %>%
  mutate(
    nudge_x = case_when(
      city=="Leeds" ~ -10000,
      city=="London" ~ 10000,
      city=="Bristol" ~ 10000,
      TRUE ~ 0
    ),
    nudge_y = case_when(city=="London" ~ -10000,
                        city=="Bristol" ~ -10000,
                        TRUE ~ 0)
  )

pgi_map_labelled <- ggplot(map_data2) +
  geom_sf(
    aes(fill = estimate),
    colour = "white",
    linewidth = 0.2
  ) +
  
  geom_sf(
    data = cities_sf,
    inherit.aes = FALSE,
    size = 2
  ) +
  
  geom_text_repel(
    data = city_coords,
    aes(
      x = X,
      y = Y,
      label = city
    ),
    nudge_x = city_coords$nudge_x,
    nudge_y = city_coords$nudge_y,
    inherit.aes = FALSE,
    size = 3,
    min.segment.length = 0,
    box.padding = 0.4,
    point.padding = 0.3
  ) +
  
  scale_fill_viridis_c() +
  theme_void() +
  labs(fill = "Mean PGI")

#Facet plot PGI map with small PC1-5
pc1_5<- map_data %>% filter(PC_fac %in% c("PC1", "PC2", "PC3", "PC4", "PC5")) %>%
ggplot() +
  geom_sf(
    aes(fill = mean_PC),
    colour = "white",
    linewidth = 0.2
  ) +
  facet_wrap(~ PC_fac, nrow=3, ncol = 2) +
  scale_fill_viridis_c() +
  theme_void() +
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "bottom"
  ) +
  labs(fill = "Mean PC")


map_combined <- pgi_map + pc1_5 + plot_layout(ncol = 2, widths = c(2, 2))

map_combined


#Facet plot with labelled map and PCs
map_combined_labelled <- pgi_map_labelled + pc1_5 + plot_layout(ncol = 2, widths = c(2, 2))

map_combined_labelled
ggsave("/PGI_PC1_5_uk_map_unscaled_labelled.png",
       width = 8,
       height = 8,
       dpi = 600)

# Step 1: save as RGB TIFF first (uses Quartz, which works fine)
ggsave("/PGI_PC1_5_uk_map_unscaled_labelled.tiff", plot = map_combined_labelled, width = 8, height = 8, dpi = 600)

# Step 2: convert to CMYK
img <- image_read("/PGI_PC1_5_uk_map_unscaled_labelled.tiff")
img_cmyk <- image_convert(img, colorspace = "CMYK")
image_write(img_cmyk, path = "/PC_maps/PGI_PC1_5_uk_map_unscaled_labelled_CMYK.tiff", format = "tiff", compression = "lzw")

