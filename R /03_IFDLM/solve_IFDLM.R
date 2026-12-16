
library(data.table)
library(Matrix)
library(Rsymphony)

# ===================== 0. Parameters =====================

DATA_DIR  <- "your/data/directory/path"
OUT_DIR   <- DATA_DIR

P_STATION     <- 8
TIME_LIMIT    <- 1800
OD_BATCH_SIZE <- 5000
if (!exists("D_MAX")) D_MAX <- 3    # km, charging service radius; sensitivity analysis also uses 2 and 5

# Cache file paths
CACHE_CP   <- file.path(OUT_DIR, "cover_pairs_raw.rds")
CACHE_PO   <- file.path(OUT_DIR, "path_od.rds")
CACHE_FLOW <- file.path(OUT_DIR, "flow_vec.rds")
CACHE_IDS  <- file.path(OUT_DIR, "ids.rds")
CACHE_AREA <- file.path(OUT_DIR, "area_dt.rds")

# ===================== 1. Data loading: cache-first =====================

need_full_read <- !all(file.exists(CACHE_CP, CACHE_PO, CACHE_FLOW,
                                   CACHE_IDS, CACHE_AREA))

if (!need_full_read) {
  cat("All caches hit, reading directly...\n")
  cover_pairs <- readRDS(CACHE_CP)
  path_od     <- readRDS(CACHE_PO)
  flow_vec    <- readRDS(CACHE_FLOW)
  area_dt     <- readRDS(CACHE_AREA)
  list2env(readRDS(CACHE_IDS), envir = .GlobalEnv)
  cat("Cache loading completed\n")
} else {
  cat("Incomplete caches, start reading 399 coverage files...\n")
  
  files <- list.files(DATA_DIR, pattern = "^path_station_cover_.*\\.csv$", full.names = TRUE)
  cat("Number of coverage files found:", length(files), "\n")
  
  path_info   <- data.table(path_id = character(), od_id = character(),
                            flow = numeric(), area = character())
  cover_pairs <- data.table(path_id = character(), station_id = character(),
                            min_dist = numeric())
  need_cols <- c("od_id", "path_id", "station_id", "min_dist", "flow", "area")
  
  for (i in seq_along(files)) {
    dt <- tryCatch(fread(files[i], select = need_cols, stringsAsFactors = FALSE),
                   error = function(e) NULL)
    if (is.null(dt) || nrow(dt) == 0) next
    
    setnames(dt, c("od_id", "path_id", "station_id", "min_dist", "flow", "area"))
    if (!"flow" %in% names(dt)) dt[, flow := 1]
    if (!"area" %in% names(dt)) dt[, area := NA_character_]
    
    dt[, `:=`(od_id = as.character(od_id), path_id = as.character(path_id),
              station_id = as.character(station_id), area = as.character(area))]
    
    pi <- unique(dt[, .(path_id, od_id, flow, area)])
    cp <- dt[, .(min_dist = min(min_dist)), by = .(path_id, station_id)]
    
    path_info   <- rbindlist(list(path_info, pi),   fill = TRUE)
    cover_pairs <- rbindlist(list(cover_pairs, cp), fill = TRUE)
    
    rm(dt, pi, cp); gc()
    if (i %% 50 == 0 || i == length(files)) {
      cat("[", format(Sys.time(), "%H:%M:%S"), "] Processed:", i, "/", length(files), "\n")
    }
  }
  
  # Build indices + construct path_od / flow_vec / area_dt
  path_info   <- unique(path_info,   by = "path_id")
  cover_pairs <- unique(cover_pairs, by = c("path_id", "station_id"))
  
  path_ids <- path_info$path_id
  od_ids   <- sort(unique(path_info$od_id))
  sta_ids  <- sort(unique(cover_pairs$station_id))
  n_path <- length(path_ids); n_od <- length(od_ids); n_sta <- length(sta_ids)
  path_map <- setNames(seq_len(n_path), path_ids)
  od_map   <- setNames(seq_len(n_od),   od_ids)
  sta_map  <- setNames(seq_len(n_sta),  sta_ids)
  
  flow_dt  <- unique(path_info[, .(od_id, flow)])
  flow_agg <- flow_dt[!is.na(flow), .(flow = max(flow)), by = od_id]
  setkey(flow_agg, od_id)
  flow_vec <- setNames(rep(0, n_od), od_ids)
  flow_vec[flow_agg$od_id] <- flow_agg$flow
  
  path_od <- path_info[, .(path_id, od_id)]
  path_od[, od_i := as.integer(od_map[od_id])]
  path_od[, path_i := as.integer(path_map[path_id])]
  setkey(path_od, od_i)
  
  cover_pairs[, path_i := as.integer(path_map[path_id])]
  cover_pairs[, sta_i  := as.integer(sta_map[station_id])]
  cover_pairs <- cover_pairs[!is.na(path_i) & !is.na(sta_i)]
  setkey(cover_pairs, path_i)
  
  area_dt <- unique(path_info[, .(od_id, area)])
  area_dt[, area := as.character(area)]
  rm(path_info); gc()
  
  saveRDS(cover_pairs, CACHE_CP)
  saveRDS(path_od,     CACHE_PO)
  saveRDS(flow_vec,    CACHE_FLOW)
  saveRDS(area_dt,     CACHE_AREA)
  saveRDS(list(path_ids = path_ids, od_ids = od_ids, sta_ids = sta_ids,
               n_path = n_path, n_od = n_od, n_sta = n_sta,
               path_map = path_map, od_map = od_map, sta_map = sta_map),
          CACHE_IDS)
  cat("Caches written\n")
}

# ===================== 2. Filtering + scenario split =====================

# 2.1 Coverage filtering (core fix)
cat("\nNumber of paths:", n_path, "  Number of coverage pairs (before filtering):", nrow(cover_pairs),
    "  Number of candidate stations:", n_sta, "\n")

n_before <- nrow(cover_pairs)
cover_pairs <- cover_pairs[min_dist <= D_MAX]
cat("--- Coverage filtering (D_MAX =", D_MAX, "km) ---\n")
cat("Before filtering:", n_before, "  After filtering:", nrow(cover_pairs),
    " (", round(100 * nrow(cover_pairs) / n_before, 2), "% )\n")
cat("Average number of covering stations per path:", round(nrow(cover_pairs) / n_path, 2), "/", n_sta, "\n")

cov_pp <- cover_pairs[, .N, by = path_id]
cat("Summary of coverage count per path:\n"); print(summary(cov_pp$N))
cat("Number of paths not covered by any station:", n_path - nrow(cov_pp),
    " (", round(100 * (n_path - nrow(cov_pp)) / n_path, 2), "% )\n")
rm(cov_pp); gc()

# 2.2 Scenario split
# Normalize area labels to English; original Chinese aliases are kept for source-data compatibility
area_dt[, area := ifelse(area %in% c("shiqu", "市区"), "urban",
                         ifelse(area %in% c("jiaoqu", "郊区"), "suburban", area))]
od_i_shiqu  <- sort(as.integer(od_map[area_dt[area == "urban", od_id]]))
od_i_jiaoqu <- sort(as.integer(od_map[area_dt[area == "suburban", od_id]]))
cat("Urban OD:", length(od_i_shiqu), "  Suburban OD:", length(od_i_jiaoqu), "\n")
rm(area_dt); gc()

# ===================== 3. Build IFDLM sparse constraints in batches =====================

diag_na <- function(x, name) {
  if (anyNA(x)) stop(sprintf("[build] %s contains NA", name))
}

build_ifdlm_triplets_batch <- function(od_i_vec, path_od, cover_pairs,
                                       flow_vec, n_sta, p_station) {
  od_i_vec <- sort(unique(od_i_vec))
  path_part <- path_od[od_i %in% od_i_vec]
  if (nrow(path_part) == 0) stop("No corresponding paths in this batch.")
  
  n_path_part <- nrow(path_part); n_od_part <- length(od_i_vec)
  n_vars <- n_sta + n_path_part + n_od_part
  od_part_offset <- n_sta + n_path_part
  
  cp_part <- cover_pairs[path_i %in% path_part$path_i]
  setorder(cp_part, path_i)
  
  # ---- Constraint 1: path_p - Σ station ≤ 0, rows 1..n_path_part ----
  con1_i_path <- seq_len(n_path_part)
  con1_j_path <- n_sta + seq_len(n_path_part)
  con1_j_sta  <- cp_part$sta_i
  con1_i_cov  <- match(cp_part$path_i, path_part$path_i)
  con1_vals   <- c(rep(1, n_path_part), -rep(1, nrow(cp_part)))
  
  # ---- Constraint 2: Σ_{p∈OD} path_p ≤ 1, rows n_path_part+1 .. n_path_part+n_od_part ----
  path_part[, od_batch_i := match(od_i, od_i_vec)]
  con2_i <- n_path_part + path_part$od_batch_i          # <<< Fix: add row offset
  con2_j <- n_sta + seq_len(n_path_part)
  con2_vals <- rep(1, n_path_part)
  
  # ---- Constraint 3: od_served - Σ path ≤ 0, rows n_path_part+n_od_part+1 .. n_path_part+2*n_od_part ----
  con3_i_od   <- n_path_part + n_od_part + seq_len(n_od_part)          # <<< Fix: add row offset
  con3_j_od   <- od_part_offset + seq_len(n_od_part)
  con3_i_path <- n_path_part + n_od_part + path_part$od_batch_i        # <<< Fix: add row offset
  con3_j_path <- n_sta + seq_len(n_path_part)
  
  # ---- Constraint 4: Σ station ≤ p_station, row n_con ----
  n_con <- n_path_part + n_od_part + n_od_part + 1L
  con4_i    <- rep(n_con, n_sta)
  con4_j    <- seq_len(n_sta)
  con4_vals <- rep(1, n_sta)
  
  all_i <- c(con1_i_path, con1_i_cov,
             con2_i,
             con3_i_od, con3_i_path,
             con4_i)
  all_j <- c(con1_j_path, con1_j_sta,
             con2_j,
             con3_j_od, con3_j_path,
             con4_j)
  all_x <- c(con1_vals,
             con2_vals,
             rep(1, n_od_part), -rep(1, n_path_part),
             con4_vals)
  
  diag_na(all_i, "all_i"); diag_na(all_j, "all_j"); diag_na(all_x, "all_x")
  stopifnot(length(all_i) == length(all_j), length(all_i) == length(all_x),
            all(all_i >= 1L), all(all_i <= n_con),
            all(all_j >= 1L), all(all_j <= n_vars))
  
  con_mat <- sparseMatrix(i = all_i, j = all_j, x = all_x,
                          dims = c(n_con, n_vars))
  con_dir <- c(rep("<=", n_path_part),
               rep("<=", n_od_part),
               rep("<=", n_od_part),
               "<=")
  rhs <- c(rep(0, n_path_part),
           rep(1, n_od_part),
           rep(0, n_od_part),
           p_station)
  
  od_flow_part <- flow_vec[od_ids[od_i_vec]]
  c_obj <- c(rep(0, n_sta + n_path_part), od_flow_part)
  
  list(con_mat = con_mat, con_dir = con_dir, rhs = rhs, c_obj = c_obj,
       var_types = rep("B", n_vars),
       bounds = list(lower = list(ind = seq_len(n_vars), val = rep(0, n_vars)),
                     upper = list(ind = seq_len(n_vars), val = rep(1, n_vars))),
       n_vars = n_vars, n_sta = n_sta,
       n_path_part = n_path_part, n_od_part = n_od_part,
       od_i_vec = od_i_vec)
}

solve_ifdlm_sparse <- function(trip, time_limit = TIME_LIMIT) {
  cat("  Variables:", trip$n_vars, "  Constraints:", nrow(trip$con_mat),
      "  Non-zeros:", length(trip$con_mat@x), "\n")
  result <- Rsymphony_solve_LP(
    obj = trip$c_obj, mat = trip$con_mat, dir = trip$con_dir, rhs = trip$rhs,
    types = trip$var_types, max = TRUE, bounds = trip$bounds,
    time_limit = time_limit)
  cat("  Status:", result$status, "\n")
  sol <- result$solution
  selected_stations <- sta_ids[sol[1:trip$n_sta] > 0.5]
  od_sol <- sol[(trip$n_sta + trip$n_path_part + 1):trip$n_vars]
  served_od <- od_ids[trip$od_i_vec[od_sol > 0.5]]
  list(status = result$status, objval = result$objval,
       selected_stations = selected_stations, served_od = served_od,
       served_flow = sum(flow_vec[served_od]))
}

# ===================== 4. Solve in OD batches =====================

solve_by_od_batches <- function(od_i_all, label = "") {
  cat("\n=== Start solving", label, "===\n")
  od_batches <- split(od_i_all, ceiling(seq_along(od_i_all) / OD_BATCH_SIZE))
  all_sta <- character(); all_od <- character(); all_flow <- 0
  
  for (b in seq_along(od_batches)) {
    cat("[", format(Sys.time(), "%H:%M:%S"), "] Batch", b, "/", length(od_batches), "\n")
    trip <- tryCatch(build_ifdlm_triplets_batch(od_batches[[b]], path_od,
                                                cover_pairs, flow_vec, n_sta, P_STATION),
                     error = function(e) { message("Build error: ", conditionMessage(e)); NULL })
    if (is.null(trip)) next
    res <- tryCatch(solve_ifdlm_sparse(trip, time_limit = TIME_LIMIT),
                    error = function(e) { message("Solve error: ", conditionMessage(e)); NULL })
    if (!is.null(res)) {
      all_sta  <- union(all_sta, res$selected_stations)
      all_od   <- union(all_od,  res$served_od)
      all_flow <- all_flow + res$served_flow
      cat("  Objective value:", res$objval, "  Served OD:", length(res$served_od),
          "  Selected stations:", length(res$selected_stations), "\n")
    }
    rm(trip, res); gc()
  }
  list(selected_stations = all_sta, served_od = all_od, served_flow = all_flow)
}

result_shiqu  <- solve_by_od_batches(od_i_shiqu,  label = "urban")
result_jiaoqu <- solve_by_od_batches(od_i_jiaoqu, label = "suburban")

# ===================== 5. Output results =====================

out_file <- file.path(OUT_DIR, sprintf("selection_results_Dmax%s.csv", D_MAX))
result_dt <- data.table(
  scenario = c(rep("urban", length(result_shiqu$selected_stations)),
               rep("suburban", length(result_jiaoqu$selected_stations))),
  station_id = c(result_shiqu$selected_stations,
                 result_jiaoqu$selected_stations)
)
fwrite(result_dt, out_file, row.names = FALSE)
cat("\nResults saved:", out_file, "\n")

cat("\n===== Summary (D_MAX =", D_MAX, "km) =====\n")
cat("Urban selected stations(", length(result_shiqu$selected_stations), "):",
    paste(result_shiqu$selected_stations, collapse = ", "), "\n")
cat("Urban served OD:", length(result_shiqu$served_od),
    "  Served flow:", result_shiqu$served_flow, "\n")
cat("Suburban selected stations(", length(result_jiaoqu$selected_stations), "):",
    paste(result_jiaoqu$selected_stations, collapse = ", "), "\n")
cat("Suburban served OD:", length(result_jiaoqu$served_od),
    "  Served flow:", result_jiaoqu$served_flow, "\n")
cat("Total served flow:", result_shiqu$served_flow + result_jiaoqu$served_flow, "\n")
