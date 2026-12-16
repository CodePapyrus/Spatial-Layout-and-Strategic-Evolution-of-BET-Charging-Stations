library(dplyr)
library(geosphere)

# ===================== Path Configuration =====================
urban_dir <- "your/urban/directory/path"

suburban_dir <- "your/suburban/directory/path"

charging_station_file <- "your/charging/station/file/path.csv"

link_flow_file <- "your/link/flow/file/path.csv"

output_dir <- "your/output/directory/path"

# ===================== Coverage Radius =====================
coverage_radius_urban    <- 6   # Urban area
coverage_radius_suburban <- 12  # Suburban area

# ===================== 1. Read Urban + Suburban Customer Coordinates =====================
read_nodes <- function(dir, area_label) {
  files <- list.files(dir, pattern = "\\.csv$", full.names = TRUE)
  if (length(files) == 0) {
    warning(paste("No CSV files in folder:", dir))
    return(NULL)
  }
  
  lst <- lapply(files, function(f) {
    df <- read.csv(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
    names(df) <- trimws(names(df))
    
    required <- c("id", "longitude", "latitude")
    if (!all(required %in% names(df))) {
      warning(paste("Missing id/longitude/latitude, skipped:", basename(f)))
      return(NULL)
    }
    
    # The longitude/latitude columns in the source file are swapped, so swap them back
    tmp <- df$longitude
    df$longitude <- df$latitude
    df$latitude  <- tmp
    
    df$source_file <- basename(f)
    df$area        <- area_label
    df[, c("source_file", "area", "id", "longitude", "latitude"), drop = FALSE]
  })
  
  lst <- Filter(Negate(is.null), lst)
  if (length(lst) == 0) return(NULL)
  bind_rows(lst)
}

nodes_urban    <- read_nodes(urban_dir,    "urban")
nodes_suburban <- read_nodes(suburban_dir, "suburban")

if (is.null(nodes_urban) && is.null(nodes_suburban)) {
  stop("No valid data read from both urban and suburban folders. Please check the paths.")
}

nodes <- bind_rows(
  nodes_urban    %>% filter(!is.null(.)),
  nodes_suburban %>% filter(!is.null(.))
)

cat("Number of urban customers:", sum(nodes$area == "urban"), "\n")
cat("Number of suburban customers:", sum(nodes$area == "suburban"), "\n")
cat("Customer file list:\n")
print(unique(nodes$source_file))
cat("\n")

# ===================== 2. Read Link Flow Data =====================
link_flow <- read.csv(link_flow_file, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
names(link_flow) <- trimws(names(link_flow))

required_link_cols <- c(
  "segment_id", "from_route", "to_route",
  "single_cargo_weight", "single_cargo_volume",
  "single_distance", "total_travel_time", "source_file"
)

if (!all(required_link_cols %in% names(link_flow))) {
  stop("Link flow data is missing required columns. Please check the header of link_flow.csv.")
}

# baoshan_1.csv -> baoshan.csv
link_flow$source_file_csv <- sub("_\\d+\\.csv$", ".csv", link_flow$source_file)

cat("Unique file names after conversion:\n")
print(unique(link_flow$source_file_csv))
cat("Number of matches with actual files:", sum(link_flow$source_file_csv %in% nodes$source_file), "\n\n")

# ===================== 3. Read Candidate Charging Stations =====================
stations <- read.csv(
  charging_station_file,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

names(stations) <- trimws(names(stations))

required_sta_cols <- c("station_id", "longitude", "latitude")

if (!all(required_sta_cols %in% names(stations))) {
  print(names(stations))
  stop("Candidate charging station data is missing station_id/longitude/latitude. Please check the file header.")
}

# ===================== 4. Match Origin and Destination Coordinates by source_file + id =====================
link_with_coord <- link_flow %>%
  left_join(
    nodes %>% rename(from_lon = longitude, from_lat = latitude, from_area = area),
    by = c("source_file_csv" = "source_file", "from_route" = "id")
  ) %>%
  left_join(
    nodes %>% rename(to_lon = longitude, to_lat = latitude, to_area = area),
    by = c("source_file_csv" = "source_file", "to_route" = "id")
  )

missing_from <- sum(is.na(link_with_coord$from_lon))
missing_to   <- sum(is.na(link_with_coord$to_lon))

if (missing_from > 0 | missing_to > 0) {
  warning(
    paste0(
      "Some links did not match customer coordinates: ", missing_from,
      " missing for from_route, ", missing_to, " missing for to_route."
    )
  )
}

# ===================== 5. Calculate Link Midpoints and Clean Abnormal Coordinates =====================
link_with_mid <- link_with_coord %>%
  mutate(
    mid_lon = (from_lon + to_lon) / 2,
    mid_lat = (from_lat + to_lat) / 2,
    # If origin and destination areas are consistent, take that area; otherwise determine by the 'from' area
    area    = ifelse(!is.na(from_area), from_area, to_area)
  ) %>%
  filter(
    !is.na(mid_lon) & !is.na(mid_lat),
    between(mid_lon, -180, 180),
    between(mid_lat, -90, 90)
  )

cat("Number of valid links:", nrow(link_with_mid), "\n")
cat("Urban links:", sum(link_with_mid$area == "urban"), "\n")
cat("Suburban links:", sum(link_with_mid$area == "suburban"), "\n\n")

# ===================== 6. Calculate Distance from Link Midpoints to Candidate Stations =====================
mid_coords <- as.matrix(link_with_mid[, c("mid_lon", "mid_lat")])
sta_coords <- as.matrix(stations[, c("longitude", "latitude")])

dist_matrix <- distm(mid_coords, sta_coords, fun = distHaversine) / 1000

# ===================== 7. Generate Coverage Matrix (Different Radii for Urban/Suburban) =====================
coverage <- expand.grid(
  segment_id = link_with_mid$segment_id,
  station_id = stations$station_id,
  stringsAsFactors = FALSE
) %>%
  mutate(
    distance_km = as.vector(dist_matrix),
    area        = link_with_mid$area[match(segment_id, link_with_mid$segment_id)],
    radius      = ifelse(area == "urban",
                         coverage_radius_urban,
                         coverage_radius_suburban),
    covered     = distance_km <= radius
  )

# ===================== 8. Merge Link Flow Weights =====================
segment_weight <- link_with_mid %>%
  select(segment_id, single_cargo_weight, single_cargo_volume,
         single_distance, total_travel_time)

coverage <- coverage %>%
  left_join(segment_weight, by = "segment_id")

# ===================== 9. Output =====================
write.csv(coverage,
          file.path(output_dir, "coverage_matrix.csv"),
          row.names = FALSE)

cat("Number of links:", nrow(link_with_mid), "\n")
cat("Number of candidate stations:", nrow(stations), "\n")
cat("Number of rows in coverage matrix:", nrow(coverage), "\n")
cat("Urban coverage ratio:", mean(coverage$covered[coverage$area == "urban"]), "\n")
cat("Suburban coverage ratio:", mean(coverage$covered[coverage$area == "suburban"]), "\n")
cat("Overall coverage ratio:", mean(coverage$covered), "\n")
head(coverage, 10)
