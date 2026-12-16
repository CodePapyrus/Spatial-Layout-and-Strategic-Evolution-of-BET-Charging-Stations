# ============ 9-Station Saturation Validation: K=8 vs K=9 under D_MAX=3 ============
library(data.table); library(Matrix); library(Rsymphony)

# Set your output directory path here
OUT_DIR <- "your/output/directory/path"

# ---- Load cached data ----
cover_pairs_raw <- readRDS(file.path(OUT_DIR, "cover_pairs_raw.rds"))
path_od_base    <- readRDS(file.path(OUT_DIR, "path_od.rds"))
flow_vec        <- readRDS(file.path(OUT_DIR, "flow_vec.rds"))
ids             <- readRDS(file.path(OUT_DIR, "ids.rds"))
list2env(ids, envir = .GlobalEnv)

# ---- Global LP function (fixed row-index offset version, consistent with the sensitivity analysis script) ----
solve_global_lp <- function(cp, path_od_base, flow_vec, sta_ids, od_ids, K) {
  path_part <- copy(path_od_base)
  setorder(path_part, path_i)
  path_part[, path_local := seq_len(.N)]
  path_part[, od_local   := od_i]
  
  n_path <- nrow(path_part)
  n_od   <- length(od_ids)
  n_cand <- length(sta_ids)
  
  cp_part <- copy(cp[, .(path_i, sta_i)])
  cp_part <- merge(cp_part, path_part[, .(path_i, path_local)], by = "path_i")
  cp_part[, sta_local := sta_i]
  
  n_vars <- n_cand + n_path + n_od
  od_offset <- n_cand + n_path
  n_con <- n_path + n_od + n_od + 1
  
  # C1: rows 1..n_path
  c1_i <- c(seq_len(n_path), cp_part$path_local)
  c1_j <- c(n_cand + seq_len(n_path), cp_part$sta_local)
  c1_x <- c(rep(1, n_path), -rep(1, nrow(cp_part)))
  
  # C2: rows n_path+1 .. n_path+n_od (fixed offset)
  c2_i <- n_path + path_part$od_local
  c2_j <- n_cand + seq_len(n_path)
  c2_x <- rep(1, n_path)
  
  # C3: rows n_path+n_od+1 .. n_path+2*n_od (fixed offset)
  c3_i <- c(n_path + n_od + path_part$od_local, n_path + n_od + seq_len(n_od))
  c3_j <- c(n_cand + seq_len(n_path), od_offset + seq_len(n_od))
  c3_x <- c(rep(-1, n_path), rep(1, n_od))
  
  # C4: row n_con
  c4_i <- rep(n_con, n_cand); c4_j <- seq_len(n_cand); c4_x <- rep(1, n_cand)
  
  con_mat <- sparseMatrix(i = c(c1_i, c2_i, c3_i, c4_i),
                          j = c(c1_j, c2_j, c3_j, c4_j),
                          x = c(c1_x, c2_x, c3_x, c4_x),
                          dims = c(n_con, n_vars))
  con_dir <- c(rep("<=", n_path), rep("<=", n_od), rep("<=", n_od), "<=")
  rhs     <- c(rep(0, n_path), rep(1, n_od), rep(0, n_od), K)
  c_obj   <- c(rep(0, n_cand + n_path), as.numeric(flow_vec[as.character(od_ids)]))
  
  t0 <- Sys.time()
  res <- Rsymphony_solve_LP(
    obj = c_obj, mat = con_mat, dir = con_dir, rhs = rhs,
    types = rep("B", n_vars), max = TRUE,
    bounds = list(lower = list(ind = seq_len(n_vars), val = rep(0, n_vars)),
                  upper = list(ind = seq_len(n_vars), val = rep(1, n_vars))),
    time_limit = 1200)
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  
  sta_sel <- sta_ids[res$solution[1:n_cand] > 0.5]
  served_mask <- res$solution[(od_offset + 1):n_vars] > 0.5
  
  list(status = res$status, objval = res$objval, elapsed = elapsed,
       stations = sta_sel, n_od_served = sum(served_mask))
}

# ---- D_MAX = 3 filter ----
cp3 <- cover_pairs_raw[min_dist <= 3]
cat("Coverage pairs at D_MAX=3:", nrow(cp3), "\n\n")

# ---- K = 8 ----
cat("========== K = 8 ==========\n")
r8 <- solve_global_lp(cp3, path_od_base, flow_vec, sta_ids, od_ids, K = 8)
cat("Elapsed time:", round(r8$elapsed, 1), "s | Status:", r8$status,
    " | Objective value:", r8$objval, " | ODs served:", r8$n_od_served, "\n")
cat("Selected 8 stations:", paste(r8$stations, collapse = ", "), "\n\n")

# ---- K = 9 ----
cat("========== K = 9 ==========\n")
r9 <- solve_global_lp(cp3, path_od_base, flow_vec, sta_ids, od_ids, K = 9)
cat("Elapsed time:", round(r9$elapsed, 1), "s | Status:", r9$status,
    " | Objective value:", r9$objval, " | ODs served:", r9$n_od_served, "\n")
cat("Selected 9 stations:", paste(r9$stations, collapse = ", "), "\n\n")

# ---- Comparison ----
delta_flow <- r9$objval - r8$objval
delta_pct  <- 100 * delta_flow / r8$objval
cat("========== 8-Station Saturation Analysis ==========\n")
cat(sprintf("Objective value with 8 stations: %d\n", r8$objval))
cat(sprintf("Objective value with 9 stations: %d\n", r9$objval))
cat(sprintf("Difference: +%d\n", delta_flow))
cat(sprintf("Relative increase: +%.3f%%\n", delta_pct))
cat(sprintf("(For the paper: 9 stations improve over 8 stations by only %.2f%%)\n", delta_pct))
cat(sprintf("Newly added stations: %s\n", paste(setdiff(r9$stations, r8$stations), collapse = ", ")))
cat(sprintf("Dropped stations: %s\n", paste(setdiff(r8$stations, r9$stations), collapse = ", ")))

# Save
fwrite(data.table(
  K          = c(8, 9),
  objval     = c(r8$objval, r9$objval),
  n_od       = c(r8$n_od_served, r9$n_od_served),
  elapsed_s  = round(c(r8$elapsed, r9$elapsed), 1),
  stations   = c(paste(r8$stations, collapse = ","),
                 paste(r9$stations, collapse = ","))
), file.path(OUT_DIR, "saturation_validation_8_vs_9_stations.csv"), row.names = FALSE)
cat("\nSaved: saturation_validation_8_vs_9_stations.csv\n")
