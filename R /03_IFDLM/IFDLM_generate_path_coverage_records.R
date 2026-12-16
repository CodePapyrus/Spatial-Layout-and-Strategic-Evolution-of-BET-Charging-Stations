# ===================== Read Path Data =====================
# Set your path data file path here
paths_file <- "yourpath.csv"
paths_df <- read.csv(paths_file, stringsAsFactors = FALSE)
cat("Path data read successfully, total", nrow(paths_df), "rows\n")

# ===================== 5. Path-Station Coverage Matrix =====================
RANGE <- 150

station_xy <- stations %>%
  mutate(station_id = as.character(station_id))

cat("[", format(Sys.time(), "%H:%M:%S"), "] Building coverage matrix...\n")

path_segs <- paths_df %>%
  mutate(seg = strsplit(segments, ";")) %>%
  tidyr::unnest(seg) %>%
  rename(segment_id = seg) %>%
  select(path_id, od_id, flow, area, path_dist, segment_id)

cat("Number of segment rows after unnesting:", nrow(path_segs), "\n")

seg_xy <- segments %>%
  select(segment_id, from_lon, from_lat, to_lon, to_lat) %>%
  distinct(segment_id, .keep_all = TRUE) %>%
  rename(
    from_lon_real = from_lat,
    from_lat_real = from_lon,
    to_lon_real   = to_lat,
    to_lat_real   = to_lon
  )

path_segs_coord <- path_segs %>%
  inner_join(seg_xy, by = "segment_id")

cat("Rows after joining segment coordinates:", nrow(path_segs_coord), "\n")

n_seg <- nrow(path_segs_coord)
n_sta <- nrow(station_xy)
cat("Theoretical segment × station combinations:", n_seg, "×", n_sta, "=",
    formatC(n_seg * n_sta, format = "f", digits = 0, big.mark = ","), "\n")

chunk_size <- 50000
segs_out <- list()   # Still a list, used to store the result of each chunk

# -------- Fix 1: append to the list inside the loop instead of overwriting --------
for (start in seq(1, n_seg, by = chunk_size)) {
  end <- min(start + chunk_size - 1, n_seg)
  seg_chunk <- path_segs_coord[start:end, ]
  
  chunk <- merge(seg_chunk, station_xy, by = NULL)
  
  chunk <- chunk %>%
    mutate(
      d_from = geosphere::distHaversine(
        cbind(from_lon_real, from_lat_real),
        cbind(longitude, latitude)
      ),
      d_to = geosphere::distHaversine(
        cbind(to_lon_real, to_lat_real),
        cbind(longitude, latitude)
      ),
      min_dist = pmin(d_from, d_to) / 1000
    ) %>%
    filter(min_dist <= RANGE) %>%
    select(path_id, od_id, flow, area, path_dist,
           station_id, min_dist)
  
  # Key fix: append into the list instead of segs_out <- chunk
  segs_out[[length(segs_out) + 1]] <- chunk
  
  cat("[", format(Sys.time(), "%H:%M:%S"), "] Progress:", end, "/", n_seg,
      ", this batch covered", nrow(chunk), "rows\n")
  gc()
}

# Merge results from all chunks
path_station_cover <- bind_rows(segs_out)

cat("[", format(Sys.time(), "%H:%M:%S"), "] Coverage matrix built, total",
    nrow(path_station_cover), "coverage records\n")

# ===================== Fix 2: split output into multiple CSV files =====================
# Maximum rows per CSV file (Excel limit is 1048576; set to 900000 here to leave some margin)
max_rows_per_file <- 900000

total_rows <- nrow(path_station_cover)
n_files <- ceiling(total_rows / max_rows_per_file)

cat("Expected number of split files:", n_files, "\n")

for (i in 1:n_files) {
  # Calculate the row index range for the current file
  row_start <- (i - 1) * max_rows_per_file + 1
  row_end   <- min(i * max_rows_per_file, total_rows)
  
  # Extract the subset
  sub_df <- path_station_cover[row_start:row_end, ]
  
  # Name sequentially: path_station_cover_1.csv, _2.csv ...
  out_name <- paste0("path_station_cover_", i, ".csv")
  write.csv(sub_df, out_name, row.names = FALSE)
  
  cat("Saved", out_name, "(rows", row_start, "to", row_end, ")\n")
}

cat("All split files saved successfully!\n")
