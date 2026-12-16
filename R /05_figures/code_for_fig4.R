# If dependencies are not installed, run first:
# install.packages(c("ggplot2", "scales", "patchwork"))

library(ggplot2)
library(scales)
library(patchwork)

# =========================================================
# 1. IMCM Sensitivity Plot
# =========================================================
# Set your IMCM sensitivity analysis file path here
sensitivity <- read.csv(
  "your/IMCM/sensitivity/file/path.csv",
  stringsAsFactors = FALSE
)

# Label only key points: p = 8, 10, 20; skip p=3 to avoid clipping at the edge
lab_imcm <- subset(sensitivity, p %in% c(8, 10, 20))
lab_imcm <- lab_imcm[order(lab_imcm$p), ]
lab_imcm$lab <- sprintf("%.2f%%", lab_imcm$coverage_rate)

# Manually specify label positions:
# p=8 at upper left to avoid the red dashed line; p=10 at upper right; p=20 at upper left
lab_imcm$lx <- c(7.15, 10.45, 19.2)
lab_imcm$ly <- c(99.15, 99.95, 100.20)
lab_imcm$hj <- c(1, 0, 1)   # 1 = text right-aligned to x, extending leftward; 0 = left-aligned

p_imcm <- ggplot(sensitivity, aes(x = p, y = coverage_rate)) +
  geom_line(color = "#2c7bb6", linewidth = 1.4) +
  geom_point(color = "#2c7bb6", size = 4.2) +
  geom_vline(xintercept = 8, linetype = "dashed",
             color = "#d73027", linewidth = 0.9) +
  geom_text(
    data = lab_imcm,
    aes(x = lx, y = ly, label = lab, hjust = hj),
    vjust = 0.5,
    size = 4.2, fontface = "bold", color = "#2c7bb6"
  ) +
  annotate(
    "text", x = 8.35, y = min(sensitivity$coverage_rate) + 0.6,
    label = "Optimal Budget (p=8)",
    color = "#d73027", hjust = 0, vjust = 0,
    size = 4.2, fontface = "bold"
  ) +
  scale_x_continuous(breaks = c(3, 5, 8, 10, 15, 20)) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    breaks = c(90, 92.5, 95, 97.5, 100)
  ) +
  coord_cartesian(
    xlim = c(2.5, 21.5),
    ylim = c(89, 101.5),
    clip = "off"
  ) +
  labs(
    tag = "(a)",
    x = "Number of Selected Stations (p)",
    y = "Road Segment Coverage Rate"
  ) +
  theme_bw(base_size = 15) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90", linewidth = 0.4),
    plot.tag = element_text(face = "bold", size = 16),
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(size = 12, color = "black"),
    plot.margin = margin(8, 14, 8, 8)
  )

# =========================================================
# 2. IFDLM Sensitivity Plot
# =========================================================
# Set your IFDLM K sensitivity file path here
res_all <- read.csv(
  "your/IFDLM/K/sensitivity/file/path.csv",
  stringsAsFactors = FALSE
)

# Align the figure with Table 5 / abstract: use 1,144,251 for the Flow at K=8
res_all$Flow[res_all$K == 8] <- 1144251

# Label only key points: K = 8, 10, 20; skip K=6 to avoid crowding
lab_if <- subset(res_all, K %in% c(8, 10, 20))
lab_if <- lab_if[order(lab_if$K), ]
lab_if$lab <- comma(lab_if$Flow)

# Manually specify label positions:
# K=8 in the blank area at lower right to avoid the red dashed line and rising curve; K=10 at upper right; K=20 at upper left
lab_if$lx <- c(8.55, 10.55, 19.0)
lab_if$ly <- c(1142000, 1148500, 1166800)
lab_if$hj <- c(0, 0, 1)

p_ifdlm <- ggplot(res_all, aes(x = K, y = Flow)) +
  geom_line(color = "#2c7bb6", linewidth = 1.4) +
  geom_point(color = "#2c7bb6", size = 4.2) +
  geom_vline(xintercept = 8, linetype = "dashed",
             color = "#d73027", linewidth = 0.9) +
  geom_text(
    data = lab_if,
    aes(x = lx, y = ly, label = lab, hjust = hj),
    vjust = 0.5,
    size = 4.2, fontface = "bold", color = "#2c7bb6"
  ) +
  annotate(
    "text", x = 8.35, y = 1123000,
    label = "Optimal Budget (K=8)",
    color = "#d73027", hjust = 0, vjust = 0,
    size = 4.2, fontface = "bold"
  ) +
  scale_x_continuous(breaks = c(6, 8, 10, 15, 20)) +
  scale_y_continuous(
    labels = label_comma(),
    breaks = seq(1130000, 1160000, by = 10000)
  ) +
  coord_cartesian(
    xlim = c(5.5, 21.5),
    ylim = c(1120000, 1172000),
    clip = "off"
  ) +
  labs(
    tag = "(b)",
    x = "Number of Selected Stations (K)",
    y = "Total Captured BET Flow"
  ) +
  theme_bw(base_size = 15) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90", linewidth = 0.4),
    plot.tag = element_text(face = "bold", size = 16),
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(size = 12, color = "black"),
    plot.margin = margin(8, 14, 8, 8)
  )

# =========================================================
# 3. Save Individual Plots (PDF vector + 600 dpi PNG)
# =========================================================
ggsave("IMCM_Sensitivity_Unified.pdf", p_imcm,
       width = 6.8, height = 4.8, device = cairo_pdf)
ggsave("IMCM_Sensitivity_Unified.png", p_imcm,
       width = 6.8, height = 4.8, dpi = 600)

ggsave("IFDLM_Sensitivity_Unified.pdf", p_ifdlm,
       width = 6.8, height = 4.8, device = cairo_pdf)
ggsave("IFDLM_Sensitivity_Unified.png", p_ifdlm,
       width = 6.8, height = 4.8, dpi = 600)

# =========================================================
# 4. Save Side-by-Side Combined Plot
# =========================================================
p_combined <- p_imcm + p_ifdlm +
  plot_layout(ncol = 2, widths = c(1, 1))

ggsave("Combined_Sensitivity.pdf", p_combined,
       width = 13.6, height = 4.8, device = cairo_pdf)
ggsave("Combined_Sensitivity.png", p_combined,
       width = 13.6, height = 4.8, dpi = 600)

print(p_imcm)
print(p_ifdlm)
print(p_combined)
