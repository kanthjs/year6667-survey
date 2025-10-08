  map_idw <- create_spatial_map(grid_ll, "sev_idw", "IDW Interpolation", pts_ll)
  map_ok <- create_spatial_map(grid_ll, "sev_ok", "Ordinary Kriging", pts_ll)
  map_ok_se <- create_spatial_map(grid_ll, "sev_ok_se", "OK Standard Error", palette = "plasma")
  map_ik <- create_spatial_map(grid_ll, "prob_ge_threshold", 
                               paste0("Probability (Severity ≥ ", CONFIG$ik_threshold, "%)"),
                               pts_ll, limits = c(0, 1), palette = "magma")

var_name <- "sev_idw"
title <- "IDW Interpolation"
limits <- NULL
palette = "viridis"
pts_data <- pts_ll