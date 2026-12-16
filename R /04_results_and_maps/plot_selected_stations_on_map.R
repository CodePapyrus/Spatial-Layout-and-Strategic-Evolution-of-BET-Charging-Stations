library(ggplot2)
library(dplyr)
library(sf)
library(ggspatial)
library(ggrepel) # New: used to resolve label overlap

# (The code for steps 1-4 that loads the data and basemap remains unchanged...)
library(ggplot2)
library(dplyr)
library(sf)
library(ggspatial) # Used to add scale bar and north arrow

# 1. Read your point data
# Set your charging station file path here
ev_df <- read.csv("yourpath.csv", fileEncoding = "UTF-8")
ev_df$node <- as.character(ev_df$node)

# 2. Label the points
imcm_ids <- c("91", "77", "99", "2", "4", "74", "95", "102")
ifdlm_ids <- c("106", "14", "33", "45", "7", "75", "77", "82")
ev_df <- ev_df %>%
  mutate(
    category = case_when(
      node %in% imcm_ids & node %in% ifdlm_ids ~ "Both (Node 77)",
      node %in% imcm_ids ~ "IMCM Only",
      node %in% ifdlm_ids ~ "IFDLM Only",
      TRUE ~ "Candidate"
    )
  )

# 3. Convert point data to an sf object (WGS84)
ev_sf <- st_as_sf(ev_df, coords = c("lon", "lat"), crs = 4326)

# 4. Read the Shanghai high-resolution basemap (Alibaba Cloud DataV API)
shanghai_map <- st_read("https://geo.datav.aliyun.com/areas_v3/bound/310000_full.json", quiet = TRUE)

# 5. Plot
p_compare_final <- ggplot() +
  # Draw the accurate basemap
  geom_sf(data = shanghai_map, fill = "#f0f0f0", color = "gray50", linewidth = 0.3) +
  
  # Candidate points on the basemap (slightly reduce opacity to highlight the selected points)
  geom_sf(data = subset(ev_sf, category == "Candidate"), 
          color = "gray70", size = 1, alpha = 0.4) +
  
  # Points selected by IMCM
  geom_sf(data = subset(ev_sf, category == "IMCM Only"), 
          aes(color = "IMCM Only", shape = "IMCM Only"), size = 3.5, alpha = 0.9) +
  
  # Points selected by IFDLM
  geom_sf(data = subset(ev_sf, category == "IFDLM Only"), 
          aes(color = "IFDLM Only", shape = "IFDLM Only"), size = 3.5, alpha = 0.9) +
  
  # Overlapping points (make the shape slightly larger for prominence)
  geom_sf(data = subset(ev_sf, category == "Both (Node 77)"), 
          aes(color = "Both (Node 77)", shape = "Both (Node 77)"), size = 5, alpha = 1) +
  
  # Use geom_text_repel for automatic avoidance to prevent overlap
  geom_text_repel(
    data = subset(ev_df, category != "Candidate"),
    aes(x = lon, y = lat, label = node),
    size = 4, fontface = "bold", color = "black",
    box.padding = 0.5,      # Distance between label and point
    point.padding = 0.3,    # Avoidance space between labels
    max.overlaps = Inf,     # Allow all labels to be displayed
    segment.color = "gray50", # Leader line color
    segment.size = 0.5
  ) +
  
  # Color and shape settings
  scale_color_manual(
    name = "Selected Stations",
    values = c("IMCM Only" = "#d73027", "IFDLM Only" = "#4575b4", "Both (Node 77)" = "#984ea3")
  ) +
  scale_shape_manual(
    name = "Selected Stations",
    values = c("IMCM Only" = 16, "IFDLM Only" = 17, "Both (Node 77)" = 11) # 11 is a six-pointed star
  ) +
  
  # Add north arrow and scale bar
  annotation_scale(location = "bl", width_hint = 0.2) +
  annotation_north_arrow(location = "tr", which_north = "true", 
                         pad_x = unit(0.1, "in"), pad_y = unit(0.1, "in"),
                         style = north_arrow_fancy_orienteering) +
  
  # Limit the plotting range
  coord_sf(xlim = c(120.85, 122.15), ylim = c(30.65, 31.9)) +
  
  theme_minimal() +
  labs(title = "Spatial Comparison of IMCM and IFDLM Optimal Locations") +
  theme(
    panel.background = element_rect(fill = "aliceblue"),
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

print(p_compare_final)

# Export a high-resolution image
# ggsave("Station_Comparison_Final.png", p_compare_final, width = 8, height = 8, dpi = 300)
