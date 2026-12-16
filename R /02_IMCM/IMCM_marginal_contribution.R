library(dplyr)
library(Rsymphony)
library(Matrix)
library(ggplot2) # Added for plotting

# Read previously saved results
# Set your selected stations file path here
selected_stations_file <- "file/path.csv"
selected_stations <- read.csv(selected_stations_file, stringsAsFactors = FALSE)
selected_ids <- sort(unique(selected_stations$station_id))
cat("Current 8 optimal stations:", paste(selected_ids, collapse = ", "), "\n\n")

# Reuse previously built A_sparse, segments, stations, seg_weights, n_seg, n_sta, n_vars
# (If these objects are still in the current environment, no need to rebuild; if not, you need to run steps 1-4 of the full model first)

# Pre-build constraint matrix (same as sensitivity analysis)
row1 <- Matrix(0, nrow = 1, ncol = n_vars, sparse = TRUE)
row1[1, 1:n_sta] <- 1
row2 <- cbind(-A_sparse, Diagonal(n_seg))
con_matrix <- rbind2(row1, row2)
con_dir <- c("<=", rep("<=", n_seg))
var_types <- c(rep("B", n_sta), rep("B", n_seg))
var_low <- rep(0, n_vars)
var_up <- rep(1, n_vars)
c_obj <- c(rep(0, n_sta), seg_weights)

# p=7 baseline (solve after removing 1 station)
con_rhs_7 <- c(7, rep(0, n_seg))

marginal_results <- data.frame(
  removed_station = character(),
  covered_segments = integer(),
  coverage_rate = numeric(),
  objective = numeric(),
  drop_vs_full = numeric(),   # Coverage rate drop relative to the full p=8 solution
  stringsAsFactors = FALSE
)

# Coverage count of the full p=8 solution (known as 39630)
full_covered <- 39630

for (sid in selected_ids) {
  cat("Evaluating removal of station", sid, "...\n")
  
  # Force this station to be unselected in constraints: add a row y[sid] = 0
  # i.e., add constraint: y[sid] <= 0
  extra_row <- Matrix(0, nrow = 1, ncol = n_vars, sparse = TRUE)
  sta_col <- which(stations == sid)
  extra_row[1, sta_col] <- 1
  
  con_mat_mod <- rbind2(con_matrix, extra_row)
  con_dir_mod <- c(con_dir, "<=")
  con_rhs_mod <- c(con_rhs_7, 0)
  
  result <- Rsymphony_solve_LP(
    obj = c_obj, mat = con_mat_mod, dir = con_dir_mod, rhs = con_rhs_mod,
    types = var_types, max = TRUE,
    bounds = list(lower = list(ind = 1:n_vars, val = var_low),
                  upper = list(ind = 1:n_vars, val = var_up))
  )
  
  z_sol <- result$solution[(n_sta + 1):n_vars]
  n_cov <- sum(z_sol > 0.5)
  rate <- round(n_cov / n_seg * 100, 2)
  drop <- round((full_covered - n_cov) / full_covered * 100, 2)
  
  marginal_results <- rbind(marginal_results, data.frame(
    removed_station = sid,
    covered_segments = n_cov,
    coverage_rate = rate,
    objective = round(result$objval, 2),
    drop_vs_full = drop
  ))
  
  cat("  Coverage after removal:", n_cov, "segments (", rate, "%), dropped", drop, "%\n")
}

# Sort by contribution from largest to smallest (larger drop means more critical)
marginal_results <- marginal_results[order(-marginal_results$drop_vs_full), ]

cat("\n=== Marginal Contribution Ranking of Single Stations ===\n")
print(marginal_results, row.names = FALSE)

write.csv(marginal_results, "marginal_contribution.csv", row.names = FALSE)
cat("\nMarginal contribution analysis results saved as marginal_contribution.csv\n")

# Draw bar chart
p2 <- ggplot(marginal_results, aes(x = reorder(factor(removed_station), -drop_vs_full),
                                   y = drop_vs_full, fill = drop_vs_full)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0(drop_vs_full, "%")), vjust = -0.5, size = 4) +
  labs(x = "Removed Station ID", y = "Coverage Rate Drop (%)",
       title = "Marginal Contribution of Each Station in the p=8 Optimal Solution") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5)) +
  scale_fill_gradient(low = "#FFEB3B", high = "#F44336")

ggsave("marginal_contribution_bar.png", p2, width = 10, height = 6, dpi = 300)
print(p2)
cat("Marginal contribution bar chart saved as marginal_contribution_bar.png\n")
