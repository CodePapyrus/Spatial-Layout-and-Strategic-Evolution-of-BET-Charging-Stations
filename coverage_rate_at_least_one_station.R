seg_covered <- coverage %>%
  group_by(segment_id) %>%
  summarise(any_covered = any(covered), .groups = "drop")

cat("Proportion of segments covered by at least one station:", mean(seg_covered$any_covered), "\n")
