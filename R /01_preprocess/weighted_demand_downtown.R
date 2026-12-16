library(dplyr)
library(readr)

# Set your input directory path here
input_dir <- "your/input/directory/path"
files <- list.files(input_dir, pattern = "\\.csv$", full.names = TRUE)

# Read the K-value table (set your K data file path here)
k_data_path <- "your/k/data/file/path.csv"
best_k <- read.csv(k_data_path, stringsAsFactors = FALSE)

demand_points <- lapply(files, function(f) {
  df <- read.csv(f, stringsAsFactors = FALSE)
  coords <- df[, c("longitude", "latitude")]
  district <- sub("\\.csv$", "", basename(f))
  n <- nrow(coords)
  
  k <- best_k$num[best_k$district == district]
  
  # Fallback logic
  if (length(k) == 0 || is.na(k)) k <- 5
  if (n <= k) k <- max(1, n)
  
  km <- kmeans(coords, centers = k, nstart = 25)
  df$cluster_id <- km$cluster
  
  df %>%
    group_by(cluster_id) %>%
    summarise(
      longitude   = mean(longitude),
      latitude    = mean(latitude),
      weight      = n(),
      n_customers = n(),
      .groups     = "drop"
    ) %>%
    mutate(district = district)
}) %>%
  bind_rows()

# Global ID
demand_points <- demand_points %>%
  mutate(demand_id = row_number())

# View results
print(demand_points)
cat("Total number of weighted demand points in the city:", nrow(demand_points), "\n")

# Export to specified path (set your output path here)
output_path <- "your/output/file/path.csv"
write.csv(demand_points, output_path, row.names = FALSE)
cat("Saved to:", output_path, "\n")
