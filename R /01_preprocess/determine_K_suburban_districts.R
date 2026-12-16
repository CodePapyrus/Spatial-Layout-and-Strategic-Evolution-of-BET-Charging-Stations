library(dplyr)
library(cluster)
library(ggplot2)

# Folder containing all district CSV files
# Please set your input directory here
input_dir <- "your/input/directory/path"

# List all csv files in the folder
files <- list.files(input_dir, pattern = "\\.csv$", full.names = TRUE)

k_candidates <- 2:10

k_summary <- lapply(files, function(f) {
  df <- read.csv(f, stringsAsFactors = FALSE)
  
  # Headers are expected to be: id, longitude, latitude
  coords <- df[, c("longitude", "latitude")]
  
  # Use filename as district name, e.g., "pudong.csv" -> "pudong"
  district <- sub("\\.csv$", "", basename(f))
  
  n <- nrow(coords)
  
  if (n < 10) {
    return(NULL)
  }
  
  wss <- sapply(k_candidates, function(k) {
    kmeans(coords, centers = k, nstart = 25)$tot.withinss
  })
  
  sil <- sapply(k_candidates, function(k) {
    km <- kmeans(coords, centers = k, nstart = 25)
    ss <- silhouette(km$cluster, dist(coords))
    mean(ss[, 3])
  })
  
  tibble(
    district = district,
    k        = k_candidates,
    wss      = wss,
    sil      = sil
  )
})

k_summary <- bind_rows(k_summary)

# 1. Select the K with the highest silhouette coefficient for each district
best_k <- k_summary %>%
  group_by(district) %>%
  slice_max(sil, n = 1, with_ties = FALSE) %>%
  ungroup()

# 2. Apply lower and upper bound constraints to K
best_k_adjusted <- best_k %>%
  mutate(
    k_final = pmin(k, 6),
    k_final = pmax(k_final, 2)
  )

print(best_k_adjusted)
