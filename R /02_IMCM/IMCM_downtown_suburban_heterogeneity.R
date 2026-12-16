library(dplyr)
library(ggplot2)

# Read coverage model results (already containing only coverage records of the 8 optimal stations)
# Set your selected stations file path here
selected_stations_file <- "file/path.csv"
sel <- read.csv(selected_stations_file, stringsAsFactors = FALSE)

cat("Total records:", nrow(sel), "\n")
cat("Number of stations involved:", length(unique(sel$station_id)), "\n")
cat("Number of segments involved:", length(unique(sel$segment_id)), "\n\n")

# ========== 1. Urban vs Suburban Basic Statistics ==========
area_summary <- sel %>%
  group_by(area) %>%
  summarise(
    total_segments = n_distinct(segment_id),
    covered_segments = n_distinct(segment_id[covered == TRUE]),
    coverage_rate = round(covered_segments / total_segments * 100, 2),
    total_cargo_weight = sum(single_cargo_weight[covered == TRUE]),
    avg_distance = round(mean(distance_km[covered == TRUE]), 2),
    .groups = "drop"
  )

cat("=== Urban/Suburban Coverage Statistics ===\n")
print(area_summary, row.names = FALSE)

# ========== 2. Which area each of the 8 optimal stations serves ==========
station_area <- sel %>%
  filter(covered == TRUE) %>%
  group_by(station_id) %>%
  summarise(
    urban_seg = sum(area == "urban"),
    suburban_seg = sum(area == "suburban"),
    primary_area = ifelse(urban_seg > suburban_seg, "urban", "suburban"),
    total_covered = n_distinct(segment_id),
    .groups = "drop"
  ) %>%
  arrange(desc(total_covered))

cat("\n=== Service Area Distribution of Each Optimal Station ===\n")
print(station_area, row.names = FALSE)

# ========== 3. Draw Comparison Chart ==========

# Stacked bar chart of urban/suburban segments covered by each station
p3 <- ggplot(station_area, aes(x = reorder(factor(station_id), -total_covered),
                               y = total_covered, fill = primary_area)) +
  geom_col() +
  geom_text(aes(label = total_covered), position = position_stack(vjust = 0.5), size = 4) +
  labs(x = "Station ID", y = "Number of Covered Segments", title = "Service Area Distribution of the 8 Optimal Stations") +
  scale_fill_manual(values = c(urban = "#E53935", suburban = "#1E88E5")) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5), legend.position = "top")

ggsave("station_area_distribution.png", p3, width = 10, height = 6, dpi = 300)
print(p3)
cat("\nComparison chart saved as station_area_distribution.png\n")
