library(dplyr)
library(tidyr)
library(Matrix)
library(Rsymphony)
library(igraph)

# ===================== 0. Read Data =====================

cat("[", format(Sys.time(), "%H:%M:%S"), "] Reading data...\n")

# Set your charging station file path here
stations <- read.csv(
  "yourpath.csv",
  stringsAsFactors = FALSE
)

# Set your link flow file path here
segments <- read.csv(
  "yourpath.csv",
  stringsAsFactors = FALSE
)

# Set your suburban (jiaoqu) and urban (shiqu) directory paths here
jiaoqu_dir <- "your/jiaoqu/directory/path"
shiqu_dir  <- "your/shiqu/directory/path"

jiaoqu_files <- list.files(jiaoqu_dir, pattern = "\\.csv$", full.names = TRUE)
shiqu_files  <- list.files(shiqu_dir,  pattern = "\\.csv$", full.names = TRUE)

# Read urban/suburban customer points and record the source file name
read_points_with_source <- function(files) {
  if (length(files) == 0) return(data.frame())
  do.call(rbind, lapply(files, function(f) {
    df <- read.csv(f, stringsAsFactors = FALSE)
    df$source_file <- basename(f)
    df
  }))
}

jiaoqu_points <- read_points_with_source(jiaoqu_files)
shiqu_points  <- read_points_with_source(shiqu_files)

# Standardize column names
standardize_points <- function(df) {
  if ("id" %in% names(df)) {
    df <- df %>% rename(route_id = id)
  }
  if (!"longitude" %in% names(df) && "lon" %in% names(df)) {
    df <- df %>% rename(longitude = lon)
  }
  if (!"latitude" %in% names(df) && "lat" %in% names(df)) {
    df <- df %>% rename(latitude = lat)
  }
  df
}

jiaoqu_points <- standardize_points(jiaoqu_points)
shiqu_points  <- standardize_points(shiqu_points)

# Calibrate longitude/latitude
check_coord <- function(df, label) {
  if (nrow(df) == 0) return(df)
  lon_range <- range(df$longitude, na.rm = TRUE)
  lat_range <- range(df$latitude,  na.rm = TRUE)
  lon_ok <- lon_range[1] >= 73  & lon_range[2] <= 136
  lat_ok <- lat_range[1] >= 15  & lat_range[2] <= 55
  if (!lon_ok && lat_ok) {
    warning(label, " longitude column values look like latitude; longitude and latitude have been automatically swapped")
    tmp <- df$longitude
    df$longitude <- df$latitude
    df$latitude  <- tmp
  } else if (!lat_ok && lon_ok) {
    warning(label, " latitude column values look like longitude; longitude and latitude have been automatically swapped")
    tmp <- df$longitude
    df$longitude <- df$latitude
    df$latitude  <- tmp
  } else if (!lon_ok && !lat_ok) {
    warning(label, " both longitude and latitude ranges are abnormal; please manually check the raw data")
  }
  df
}

jiaoqu_points <- check_coord(jiaoqu_points, "jiaoqu")
shiqu_points  <- check_coord(shiqu_points,  "shiqu")

if (nrow(stations) > 0) {
  lon_range <- range(stations$longitude, na.rm = TRUE)
  lat_range <- range(stations$latitude,  na.rm = TRUE)
  lon_ok <- lon_range[1] >= 73  & lon_range[2] <= 136
  lat_ok <- lat_range[1] >= 15  & lat_range[2] <= 55
  if (!lon_ok && lat_ok) {
    warning("longitude column values in the charging station table look like latitude; automatically swapped")
    tmp <- stations$longitude
    stations$longitude <- stations$latitude
    stations$latitude  <- tmp
  } else if (!lat_ok && lon_ok) {
    warning("latitude column values in the charging station table look like longitude; automatically swapped")
    tmp <- stations$longitude
    stations$longitude <- stations$latitude
    stations$latitude  <- tmp
  }
}

cat("[", format(Sys.time(), "%H:%M:%S"), "] Data reading completed; matching coordinates...\n")

# ===================== 1. File Name Suffix Handling =====================

clean_file_name <- function(x) {
  x <- sub("\\.csv$", "", x, ignore.case = TRUE)
  x <- sub("_\\d+$", "", x)
  x
}

jiaoqu_points$area_name <- clean_file_name(jiaoqu_points$source_file)
shiqu_points$area_name  <- clean_file_name(shiqu_points$source_file)

jiaoqu_points$area <- "jiaoqu"
shiqu_points$area  <- "shiqu"

all_points <- bind_rows(jiaoqu_points, shiqu_points)

cat("[", format(Sys.time(), "%H:%M:%S"), "] Coordinate matching completed; building graph...\n")

# ===================== 2. Match from/to Coordinates Using source_file =====================

if (!"source_file" %in% names(segments)) {
  stop("link_flow.csv is missing the source_file column; cannot match customer coordinates by district")
}

segments$source_file_clean <- clean_file_name(segments$source_file)

segments <- segments %>%
  left_join(
    all_points %>%
      select(route_id, longitude, latitude, area_name, source_file) %>%
      mutate(source_file_clean = clean_file_name(source_file)),
    by = c("from_route" = "route_id", "source_file_clean" = "source_file_clean")
  ) %>%
  rename(
    from_lon   = longitude,
    from_lat   = latitude,
    from_area  = area_name
  ) %>%
  left_join(
    all_points %>%
      select(route_id, longitude, latitude, area_name, source_file) %>%
      mutate(source_file_clean = clean_file_name(source_file)),
    by = c("to_route" = "route_id", "source_file_clean" = "source_file_clean")
  ) %>%
  rename(
    to_lon   = longitude,
    to_lat   = latitude,
    to_area  = area_name
  )

segments$distance_km <- ifelse(
  !is.na(segments$from_lon) & !is.na(segments$to_lon),
  sqrt((segments$from_lon - segments$to_lon)^2 +
         (segments$from_lat - segments$to_lat)^2) * 111,
  segments$single_distance
)

segments$area <- ifelse(
  segments$from_route %in% jiaoqu_points$route_id |
    segments$to_route   %in% jiaoqu_points$route_id,
  "jiaoqu", "shiqu"
)

segments$segment_id <- ifelse(
  is.na(segments$segment_id) | segments$segment_id == "",
  paste0("seg_", row_number()),
  as.character(segments$segment_id)
)

# Each row is still treated as one directed segment for graph construction
G <- graph_from_data_frame(
  segments %>% select(
    from   = from_route,
    to     = to_route,
    dist   = distance_km,
    seg_id = segment_id
  ),
  directed = TRUE
)

E(G)$name <- E(G)$seg_id

cat("[", format(Sys.time(), "%H:%M:%S"), "] Graph construction completed; number of OD pairs:", nrow(segments), "\n")

# ===================== 3. OD Flow: OD = from_route -> to_route =====================

od_pairs <- segments %>%
  mutate(
    od_id = paste0(from_route, "->", to_route),
    flow  = single_cargo_weight
  ) %>%
  select(
    od_id,
    origin      = from_route,
    destination = to_route,
    flow,
    area,
    segment_id,
    distance_km
  )

######################

# ===================== Debug: Locate the Cause of Empty Paths =====================

cat("=== Debug Information ===\n")
cat("Number of segments rows:", nrow(segments), "\n")
cat("segments column names:", paste(names(segments), collapse = ", "), "\n")
cat("Number of non-null from_lon:", sum(!is.na(segments$from_lon)), "\n")
cat("Number of non-null to_lon:", sum(!is.na(segments$to_lon)), "\n")
cat("Number of nodes in graph G:", vcount(G), "\n")
cat("Number of edges in graph G:", ecount(G), "\n")
cat("Number of OD pairs:", nrow(od_pairs), "\n")

# Check whether OD origins and destinations are in the graph
if (nrow(od_pairs) > 0) {
  o_in <- od_pairs$origin %in% V(G)$name
  d_in <- od_pairs$destination %in% V(G)$name
  cat("OD origins in graph:", sum(o_in), "/", nrow(od_pairs), "\n")
  cat("OD destinations in graph:", sum(d_in), "/", nrow(od_pairs), "\n")
}

# Manually test one OD to see if a path can be found
if (nrow(od_pairs) > 0) {
  test_o <- od_pairs$origin[1]
  test_d <- od_pairs$destination[1]
  cat("Test OD:", test_o, "->", test_d, "\n")
  cat("  Origin in graph:", test_o %in% V(G)$name, "\n")
  cat("  Destination in graph:", test_d %in% V(G)$name, "\n")
  if (test_o %in% V(G)$name && test_d %in% V(G)$name) {
    sp <- tryCatch(
      shortest_paths(G, from = test_o, to = test_d, weights = E(G)$dist),
      error = function(e) { cat("  Error:", e$message, "\n"); NULL }
    )
    if (!is.null(sp)) cat("  Number of nodes in found path:", length(sp$vpath[[1]]), "\n")
  }
}


########################

# ===== Single OD Diagnosis (Revised Version) =====
i <- 1
o <- od_pairs$origin[i]
d <- od_pairs$destination[i]

sp <- shortest_paths(
  G,
  from   = o,
  to     = d,
  weights = E(G)$dist,
  output  = "both"
)

cat("vpath length:", length(sp$vpath), "\n")
cat("epath length:", length(sp$epath), "\n")

if (length(sp$vpath) == 0) {
  cat("Warning: this OD has no path; it may be disconnected or weights contain NA/Inf\n")
} else {
  vseq <- sp$vpath[[1]]
  cat("vseq class:", class(vseq), "\n")
  
  path_nodes <- V(G)$name[vseq]
  cat("Nodes:", paste(path_nodes, collapse = " -> "), "\n")
  
  edges_on_path <- E(G, path = path_nodes)
  cat("Number of edges retrieved:", length(edges_on_path), "\n")
  
  if (length(sp$epath) > 0) {
    epath_seq <- sp$epath[[1]]
    cat("Number of edges in epath:", length(epath_seq), "\n")
    cat("segment_id examples:", head(E(G)$name[epath_seq], 5), "\n")
  }
}








##############################
# ===================== 4. Generate Candidate Paths =====================

generate_paths <- function(od_pairs, G, k = 1) {
  all_paths <- list()
  debug_hit <- FALSE
  
  for (i in seq_len(nrow(od_pairs))) {
    o <- od_pairs$origin[i]
    d <- od_pairs$destination[i]
    
    if (!(o %in% V(G)$name) || !(d %in% V(G)$name)) next
    
    sp <- tryCatch(
      shortest_paths(G, from = o, to = d, weights = E(G)$dist, output = "both"),
      error = function(e) NULL
    )
    
    if (is.null(sp) || length(sp$vpath) == 0) next
    
    for (j in seq_along(sp$vpath)) {
      vseq <- sp$vpath[[j]]
      epath_seq <- sp$epath[[j]]
      
      path_nodes <- V(G)$name[vseq]
      if (length(path_nodes) < 2) next
      if (length(epath_seq) == 0) next
      
      path_segs <- E(G)$name[epath_seq]
      path_dist <- sum(E(G)$dist[epath_seq], na.rm = TRUE)
      
      row_i <- tryCatch(
        data.frame(
          od_id     = od_pairs$od_id[i],
          path_id   = paste0("p", i, "_", j),
          flow      = od_pairs$flow[i],
          area      = od_pairs$area[i],
          path_dist = path_dist,
          segments  = paste(path_segs, collapse = ";"),
          stringsAsFactors = FALSE
        ),
        error = function(e) {
          cat("[Error] OD", i, "failed to build:", e$message, "\n")
          NULL
        }
      )
      if (is.null(row_i)) next
      
      all_paths[[length(all_paths) + 1]] <- row_i
      
      if (!debug_hit) {
        debug_hit <- TRUE
        cat("[Debug] OD", i, "successfully generated path\n")
        cat("  Nodes:", paste(path_nodes, collapse = " -> "), "\n")
        cat("  Number of edges:", length(epath_seq), ", distance:", round(path_dist, 2), "km\n")
        cat("  segment_id examples:", head(path_segs, 5), "\n")
      }
    }
    
    if (i %% 5000 == 0) {
      cat("[", format(Sys.time(), "%H:%M:%S"), "] Progress:", i, "/", nrow(od_pairs),
          "; generated", length(all_paths), "paths\n")
    }
  }
  
  if (length(all_paths) == 0) return(data.frame())
  bind_rows(all_paths)
}

cat("[", format(Sys.time(), "%H:%M:%S"), "] Generating candidate paths...\n")
paths_df <- generate_paths(od_pairs, G, k = 1)
cat("[", format(Sys.time(), "%H:%M:%S"), "] Path generation completed; total paths generated:", nrow(paths_df), "\n")

# ===================== 5. Path-Station Coverage Matrix =====================

RANGE <- 150

station_xy <- stations %>%
  mutate(station_id = as.character(station_id))

cat("[", format(Sys.time(), "%H:%M:%S"), "] Building coverage matrix...\n")

# First check whether paths_df is empty
if (nrow(paths_df) == 0) {
  stop("paths_df is empty; please check whether path generation in step 4 succeeded")
}

# Force conversion to character to avoid strsplit errors
paths_df$segments <- as.character(paths_df$segments)

# Check for NA or empty strings
bad_rows <- is.na(paths_df$segments) | paths_df$segments == ""
if (any(bad_rows)) {
  warning("There are", sum(bad_rows), "paths with empty segments; they have been removed")
  paths_df <- paths_df[!bad_rows, ]
}

path_station_cover <- paths_df %>%
  mutate(seg = strsplit(segments, ";")) %>%
  unnest(seg) %>%
  rename(segment_id = seg) %>%
  left_join(
    segments %>% select(segment_id, from_route, to_route, from_lon, from_lat, to_lon, to_lat),
    by = "segment_id"
  ) %>%
  left_join(
    station_xy %>% select(station_id, longitude, latitude),
    by = character(0)
  ) %>%
  mutate(
    d_from = sqrt((from_lon - longitude)^2 + (from_lat - latitude)^2) * 111,
    d_to   = sqrt((to_lon   - longitude)^2 + (to_lat   - latitude)^2) * 111,
    min_d  = pmin(d_from, d_to, na.rm = TRUE)
  ) %>%
  filter(!is.na(min_d), min_d <= RANGE / 2) %>%
  mutate(cover = 1L) %>%
  distinct(od_id, path_id, station_id, .keep_all = TRUE)

if (nrow(path_station_cover) == 0) {
  stop("Coverage matrix is empty; please check whether station coordinates and customer point coordinates are in the same coordinate system")
}

cover_wide <- path_station_cover %>%
  select(od_id, path_id, station_id, cover) %>%
  pivot_wider(
    names_from  = station_id,
    values_from = cover,
    values_fill = 0
  )

sta_cols <- setdiff(names(cover_wide), c("od_id", "path_id"))

cat("[", format(Sys.time(), "%H:%M:%S"), "] Coverage matrix built; total", nrow(cover_wide), "paths ×", length(sta_cols), "stations\n")
# ===================== 6. IFDLM Solver Function =====================

solve_ifdlm <- function(cover_wide, p = 8) {
  n_sta  <- length(sta_cols)
  n_path <- nrow(cover_wide)
  od_ids <- sort(unique(cover_wide$od_id))
  n_od   <- length(od_ids)
  
  flow_vec <- cover_wide %>%
    distinct(od_id, flow) %>%
    arrange(od_id) %>%
    pull(flow)
  
  n_vars <- n_sta + n_path + n_od
  c_obj  <- c(rep(0, n_sta + n_path), flow_vec)
  
  con1_rows <- c()
  con1_cols <- c()
  con1_vals <- c()
  
  for (r in seq_len(n_path)) {
    s_idx <- which(cover_wide[r, sta_cols] == 1)
    for (s in s_idx) {
      con1_rows <- c(con1_rows, length(con1_rows) + 1)
      con1_cols <- c(con1_cols, s, n_sta + r)
      con1_vals <- c(con1_vals, -1, 1)
    }
  }
  
  con1_mat <- sparseMatrix(
    i = con1_rows, j = con1_cols, x = con1_vals,
    dims = c(length(con1_rows), n_vars)
  )
  
  con2_rows <- integer(0)
  con2_cols <- integer(0)
  con2_vals <- numeric(0)
  
  for (q in seq_len(n_od)) {
    idx <- which(cover_wide$od_id == od_ids[q])
    con2_rows <- c(con2_rows, rep(q, length(idx)))
    con2_cols <- c(con2_cols, n_sta + idx)
    con2_vals <- c(con2_vals, rep(1, length(idx)))
  }
  
  con2_mat <- sparseMatrix(
    i = con2_rows, j = con2_cols, x = con2_vals,
    dims = c(n_od, n_vars)
  )
  
  con3_mat <- Matrix(0, nrow = n_od, ncol = n_vars, sparse = TRUE)
  for (q in seq_len(n_od)) {
    idx <- which(cover_wide$od_id == od_ids[q])
    con3_mat[q, n_sta + idx] <- -1
    con3_mat[q, n_sta + n_path + q] <- 1
  }
  
  con4 <- Matrix(0, nrow = 1, ncol = n_vars, sparse = TRUE)
  con4[1, 1:n_sta] <- 1
  
  con_mat <- rbind2(con1_mat, con2_mat, con3_mat, con4)
  con_dir <- c(
    rep("<=", nrow(con1_mat)),
    rep("<=", n_od),
    rep("<=", n_od),
    "<="
  )
  rhs <- c(
    rep(0, nrow(con1_mat)),
    rep(1, n_od),
    rep(0, n_od),
    p
  )
  
  var_types <- rep("B", n_vars)
  bounds <- list(
    lower = list(ind = seq_len(n_vars), val = rep(0, n_vars)),
    upper = list(ind = seq_len(n_vars), val = rep(1, n_vars))
  )
  
  result <- Rsymphony_solve_LP(
    obj    = c_obj,
    mat    = con_mat,
    dir    = con_dir,
    rhs    = rhs,
    types  = var_types,
    max    = TRUE,
    bounds = bounds
  )
  
  selected_stations <- sta_cols[result$solution[1:n_sta] > 0.5]
  selected_paths    <- which(result$solution > 0.5)
  served_od         <- od_ids[result$solution[(n_sta + n_path + 1):n_vars] > 0.5]
  
  list(
    status            = result$status,
    objval            = result$objval,
    selected_stations = selected_stations,
    selected_paths    = selected_paths,
    served_od         = served_od,
    served_flow       = sum(flow_vec[match(served_od, od_ids)]),
    n_od              = n_od,
    n_path            = n_path,
    n_sta             = n_sta
  )
}

# ===================== 7. Solve Urban and Suburban Scenarios Separately =====================

paths_shiqu  <- paths_df %>% filter(area == "shiqu")
paths_jiaoqu <- paths_df %>% filter(area == "jiaoqu")

cat("Number of urban paths:", nrow(paths_shiqu), "\n")
cat("Number of suburban paths:", nrow(paths_jiaoqu), "\n")

cover_shiqu  <- cover_wide %>% filter(od_id %in% paths_shiqu$od_id)
cover_jiaoqu <- cover_wide %>% filter(od_id %in% paths_jiaoqu$od_id)

cat("[", format(Sys.time(), "%H:%M:%S"), "] Solving urban IFDLM...\n")
start_shiqu <- Sys.time()
result_shiqu <- solve_ifdlm(cover_shiqu, p = 8)
cat("[", format(Sys.time(), "%H:%M:%S"), "] Urban solving completed; time elapsed:", round(difftime(Sys.time(), start_shiqu, units = "mins"), 2), "minutes\n")

cat("[", format(Sys.time(), "%H:%M:%S"), "] Solving suburban IFDLM...\n")
start_jiaoqu <- Sys.time()
result_jiaoqu <- solve_ifdlm(cover_jiaoqu, p = 8)
cat("[", format(Sys.time(), "%H:%M:%S"), "] Suburban solving completed; time elapsed:", round(difftime(Sys.time(), start_jiaoqu, units = "mins"), 2), "minutes\n")

cat("\n=== Urban IFDLM Results ===\n")
cat("Selected stations:", paste(result_shiqu$selected_stations, collapse = ", "), "\n")
cat("Number of served ODs:", length(result_shiqu$served_od), "/", result_shiqu$n_od, "\n")
cat("Served flow:", round(result_shiqu$served_flow, 2), "\n")
cat("Objective value:", result_shiqu$objval, "\n")

cat("\n=== Suburban IFDLM Results ===\n")
cat("Selected stations:", paste(result_jiaoqu$selected_stations, collapse = ", "), "\n")
cat("Number of served ODs:", length(result_jiaoqu$served_od), "/", result_jiaoqu$n_od, "\n")
cat("Served flow:", round(result_jiaoqu$served_flow, 2), "\n")
cat("Objective value:", result_jiaoqu$objval, "\n")
