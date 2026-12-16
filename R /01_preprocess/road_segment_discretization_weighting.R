library(dplyr)

# Set your input and output directory paths here
input_dir  <- "your/input/directory/path"
output_dir <- "your/output/directory/path"

csv_files <- list.files(input_dir, pattern = "\\.csv$", full.names = TRUE)

segments_list <- lapply(csv_files, function(f) {
  df <- read.csv(f, stringsAsFactors = FALSE)
  df <- df[, !grepl("^X\\d+$", names(df)), drop = FALSE]
  
  required_cols <- c("total_route", "single_distance",
                     "single_cargo_weight", "single_cargo_volume",
                     "total_travel_time")
  
  if (!all(required_cols %in% names(df))) {
    warning(paste("File missing required columns, skipped:", basename(f)))
    return(NULL)
  }
  
  df$source_file <- basename(f)
  df$row_order   <- seq_len(nrow(df))
  df$prev_route  <- lag(df$total_route)
  df$prev_row    <- lag(df$row_order)
  
  # Only remove the first row; all segments with total_travel_time = 0 are retained
  df <- df %>% filter(!is.na(prev_route))
  
  df$segment_index <- seq_len(nrow(df))
  df$segment_id    <- paste0(df$source_file, "_seg_", df$segment_index)
  
  df %>%
    select(
      segment_id, source_file, segment_index,
      from_route = prev_route,
      to_route   = total_route,
      single_distance,
      single_cargo_weight,
      single_cargo_volume,
      total_travel_time
    )
})

segments_list <- Filter(Negate(is.null), segments_list)
link_flow <- bind_rows(segments_list)

link_summary <- link_flow %>%
  group_by(source_file) %>%
  summarise(
    total_segments    = n(),
    total_distance    = sum(single_distance, na.rm = TRUE),
    total_weight_flow = sum(single_cargo_weight, na.rm = TRUE),
    total_volume_flow = sum(single_cargo_volume, na.rm = TRUE),
    total_time        = sum(total_travel_time, na.rm = TRUE),
    .groups           = "drop"
  )

write.csv(link_flow,
          file = file.path(output_dir, "link_flow.csv"),
          row.names = FALSE)
write.csv(link_summary,
          file = file.path(output_dir, "link_summary.csv"),
          row.names = FALSE)

cat("Number of segments:", nrow(link_flow), "\n")
head(link_flow, 10)
