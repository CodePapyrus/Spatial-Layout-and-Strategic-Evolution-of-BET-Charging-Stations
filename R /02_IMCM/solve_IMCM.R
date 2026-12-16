# Load packages
library(dplyr)
library(Rsymphony)
library(Matrix)

# --- 0. Parameter Settings ---
p_stations <- 8                    # Number of stations to locate (can be adjusted based on sensitivity analysis)
electric_range_km <- 150           # Electric heavy truck one-way maximum range (km)

# --- 1. Read Coverage Matrix ---
# Set your coverage matrix file path here
coverage_file <- "your/coverage/matrix/file/path.csv"
coverage <- read.csv(coverage_file, stringsAsFactors = FALSE)

cat("Data reading completed\n")
cat("Total records:", nrow(coverage), "\n")
cat("Column names:", paste(names(coverage), collapse = ", "), "\n")

# --- 2. Build Coverage Relationship (with Electric Truck Distance Limit Improvement) ---
# Filter conditions:
#   covered == TRUE (already within service radius)
#   distance_km <= electric_range_km (within electric truck drivable range)
coverage_valid <- coverage %>%
  filter(covered == TRUE, distance_km <= electric_range_km)

cat("\nNumber of valid coverage relationships after improvement:", nrow(coverage_valid), "\n")
cat("Number of original coverage relationships:", nrow(filter(coverage, covered == TRUE)), "\n")
cat("Removed by electric truck distance limit:", nrow(filter(coverage, covered == TRUE)) - nrow(coverage_valid), "entries\n")

# --- 3. Prepare Model Data ---
segments <- sort(unique(coverage$segment_id))
stations <- sort(unique(coverage$station_id))
n_seg <- length(segments)
n_sta <- length(stations)

cat("\nTotal number of segments:", n_seg, "\n")
cat("Total number of candidate stations:", n_sta, "\n")

# Calculate weights (based only on valid coverage relationships)
seg_weights_tbl <- coverage_valid %>%
  group_by(segment_id) %>%
  summarise(w = max(single_cargo_weight, na.rm = TRUE), .groups = "drop")

seg_weights <- setNames(seg_weights_tbl$w, seg_weights_tbl$segment_id)
seg_weights <- seg_weights[segments]
seg_weights[is.na(seg_weights)] <- 0

cat("Number of segments with weight 0 (no coverage relationship):", sum(seg_weights == 0), "\n")

# [Added] Generate index mapping for coverage relationships (used to build sparse matrix)
seg_idx <- match(coverage_valid$segment_id, segments)
sta_idx <- match(coverage_valid$station_id, stations)

cat("Number of valid coverage relationships:", length(seg_idx), "\n")

# [Fix] Build the sparse coverage matrix A'
A_sparse <- sparseMatrix(
  i = seg_idx,
  j = sta_idx,
  x = 1,
  dims = c(n_seg, n_sta)
)

# --- 4. Build MCLP Model ---
cat("\nBuilding sparse constraint matrix...\n")

n_vars <- n_sta + n_seg
c_obj <- c(rep(0, n_sta), seg_weights)  # The modified point is here

# Use bdiag to build the constraint matrix, avoiding cbind dimension alignment issues
# Constraint 1: sum(y[j]) <= p  →  [1,...,1 | 0,...,0]
# Constraint 2: z[i] - sum A'[i,j]*y[j] <= 0  →  [-A' | I]

# First build the [-A' | 0] part (n_seg × n_vars)
zero_block <- sparseMatrix(i = integer(0), j = integer(0),
                           dims = c(n_seg, n_seg))
block_left <- cbind(-A_sparse, zero_block)

# Then build the [0 | I] part (n_seg × n_vars)
zero_block2 <- sparseMatrix(i = integer(0), j = integer(0),
                            dims = c(n_seg, n_sta))
I_block <- sparseMatrix(i = 1:n_seg, j = 1:n_seg, x = 1,
                        dims = c(n_seg, n_seg))
block_right <- cbind(zero_block2, I_block)

# Coverage constraint = [-A' | I]
con2 <- block_left + block_right

# Location quantity constraint row: [1,...,1 (n_sta entries), 0,...,0 (n_seg entries)]
row1 <- Matrix(0, nrow = 1, ncol = n_vars, sparse = TRUE)
row1[1, 1:n_sta] <- 1

# Combine
con_matrix <- rbind(row1, con2)

con_dir <- c("<=", rep("<=", n_seg))
con_rhs <- c(p_stations, rep(0, n_seg))
var_types <- c(rep("B", n_sta), rep("B", n_seg))
var_low <- rep(0, n_vars)
var_up <- rep(1, n_vars)

cat("Constraint matrix built\n")
cat("  Number of variables:", n_vars, "\n")
cat("  Number of constraints:", nrow(con_matrix), "\n")
cat("  Number of non-zero elements:", nnzero(con_matrix), "\n")

# --- 5. Solve ---
cat("\nSolving MCLP model (with electric truck distance limit)...\n")
cat("Total variables:", n_vars, "\n")
cat("Total constraints:", n_seg + 1, "\n")

result <- Rsymphony_solve_LP(
  obj = c_obj,
  mat = con_matrix,
  dir = con_dir,
  rhs = con_rhs,
  types = var_types,
  max = TRUE,
  bounds = list(lower = list(ind = 1:n_vars, val = var_low),
                upper = list(ind = 1:n_vars, val = var_up))
)

#########################
cat("Status code:", result$status, "\n")
cat("Objective value:", result$objval, "\n")
cat("First 20 solution vectors:", head(result$solution, 20), "\n")
cat("Are there any 1s in the solution vector:", any(result$solution == 1), "\n")

################################

cat("Solving completed, status code:", result$status, "\n")
cat("Objective function value:", result$objval, "\n")

####################################

cat("=== Model Input Diagnostics ===\n")
cat("p_stations =", p_stations, "\n")
cat("n_sta =", n_sta, "\n")
cat("n_seg =", n_seg, "\n")
cat("seg_weights summary:\n")
print(summary(seg_weights))
cat("Number of positive seg_weights:", sum(seg_weights > 0), "\n")
cat("Number of non-zero c_obj:", sum(c_obj != 0), "\n")
cat("c_obj summary:\n")
print(summary(c_obj))
cat("Number of non-zero elements in con_matrix:", nnzero(con_matrix), "\n")
cat("First 5 con_rhs:", head(con_rhs, 5), "\n")
cat("First 5 con_dir:", head(con_dir, 5), "\n")

#####################################

# --- 6. Extract Results ---
y_sol <- result$solution[1:n_sta]
z_sol <- result$solution[(n_sta + 1):n_vars]

selected_stations <- stations[y_sol > 0.5]
covered_segments <- segments[z_sol > 0.5]

# --- 7. Output Results ---
cat("\n")
cat("========================================\n")
cat("MCLP Location Optimization Results\n")
cat("========================================\n")
cat("Location quantity upper limit p:    ", p_stations, "\n")
cat("Electric truck range limit:         ", electric_range_km, "km\n")
cat("Total candidate stations:           ", n_sta, "\n")
cat("Total segments:                     ", n_seg, "\n")
cat("Number of selected stations:        ", length(selected_stations), "\n")
cat("Selected station IDs:               ", paste(selected_stations, collapse = ", "), "\n")
cat("Number of covered segments:         ", length(covered_segments), "\n")
cat("Coverage ratio:                     ", round(length(covered_segments) / n_seg * 100, 2), "%\n")
cat("Objective function value:           ", round(result$objval, 4), "\n")
cat("Solving status:                     ", result$status, "\n")

# --- 8. Save Result Files ---
# Selected station detailed information
selected_detail <- coverage_valid %>%
  filter(station_id %in% selected_stations) %>%
  select(segment_id, station_id, distance_km, area, radius, covered,
         single_cargo_weight, single_cargo_volume, single_distance, total_travel_time)

write.csv(selected_detail, "selected_stations.csv", row.names = FALSE)

# Coverage results
coverage_out <- coverage_valid %>%
  mutate(
    segment_covered = ifelse(segment_id %in% covered_segments, TRUE, FALSE),
    station_selected = ifelse(station_id %in% selected_stations, TRUE, FALSE)
  ) %>%
  select(segment_id, station_id, segment_covered, station_selected)

write.csv(coverage_out, "coverage_result.csv", row.names = FALSE)

# Model summary statistics table (can be directly used for the paper)
model_summary <- data.frame(
  metric = c(
    "Location quantity upper limit p",
    "Number of selected stations",
    "Electric truck range limit (km)",
    "Service radius - urban (km)",
    "Service radius - suburban (km)",
    "Total candidate stations",
    "Total segments",
    "Number of valid coverage relationships after improvement",
    "Number of covered segments",
    "Coverage ratio (%)",
    "Objective function value (total covered cargo weight)"
  ),
  value = c(
    p_stations,
    length(selected_stations),
    electric_range_km,
    10,  # Urban radius
    20,  # Suburban radius
    n_sta,
    n_seg,
    nrow(coverage_valid),
    length(covered_segments),
    round(length(covered_segments) / n_seg * 100, 2),
    round(result$objval, 4)
  ),
  stringsAsFactors = FALSE
)
write.csv(model_summary, "model_summary.csv", row.names = FALSE)

cat("\nResult files saved:\n")
cat("  - selected_stations.csv  (Selected station detailed info)\n")
cat("  - coverage_result.csv    (Coverage results)\n")
cat("  - model_summary.csv      (Model summary statistics)\n")

# --- 9. Paper Text Description (Optional) ---
cat("\n========================================\n")
cat("Paper Description Reference:\n")
cat("========================================\n")
cat("Based on the Maximal Covering Location Problem (MCLP), this paper aims to maximize the total cargo weight of covered segments as the objective function, solving for the optimal station location scheme under the location quantity upper limit constraint and coverage relationship constraint.\n")
cat("The model improvement lies in: adding an electric truck one-way travel distance limit constraint on the basis of the standard MCLP coverage relationship, that is, only segment-station pairs that simultaneously meet the service radius requirement and are within the electric truck one-way maximum range\n")
cat(paste0("(", electric_range_km, "km) are included in the coverage relationship, "), sep = "")
cat("thereby making the location scheme more aligned with actual electric truck operational constraints. The model is solved using the Rsymphony integer programming solver, ultimately selecting\n")
cat(length(selected_stations), "stations,\n")
cat("covering", length(covered_segments), "segments (accounting for",
    round(length(covered_segments) / n_seg * 100, 2), "%),\n")
# [Fix] Changed result$obj to result$objval
cat("with an objective function value (total covered cargo weight) of", round(result$objval, 4), ".\n")
