# =========================
# RBD Spatial Analysis Pipeline (Enhanced Version)
# Spatial epidemiology analysis for Rice Blast Disease
# =========================

# -------------------------
# Package Management
# -------------------------
required_packages <- c(
  "sf", "spdep", "spatstat.geom", "spatstat.explore", 
  "gstat", "terra", "dplyr", "classInt", 
  "ggplot2", "viridis", "readr", "tibble"
)

# Function to safely install and load packages
install_and_load <- function(packages) {
  new_packages <- packages[!packages %in% rownames(installed.packages())]
  if(length(new_packages) > 0) {
    message("Installing missing packages: ", paste(new_packages, collapse = ", "))
    install.packages(new_packages, dependencies = TRUE)
  }
  
  loaded <- sapply(packages, function(pkg) {
    tryCatch({
      library(pkg, character.only = TRUE)
      TRUE
    }, error = function(e) {
      warning(paste("Failed to load package:", pkg, "\nError:", e$message))
      FALSE
    })
  })
  
  if(!all(loaded)) {
    stop("Some packages failed to load. Please check the warnings above.")
  }
  invisible(loaded)
}

install_and_load(required_packages)

# -------------------------
# Configuration Parameters
# -------------------------
CONFIG <- list(
  # Spatial analysis parameters
  k_neighbors = 8,              # Number of neighbors for LISA
  idp = 2,                       # Inverse distance power for IDW
  ik_threshold = 20,             # Severity threshold for Indicator Kriging
  grid_resolution = 5000,        # Grid resolution in meters
  
  # Variogram models to try (in order of preference)
  vgm_models = c("Sph", "Exp", "Gau"),
  
  # Cross-validation
  cv_nfolds = 10,                # Number of folds for cross-validation
  
  # CRS codes
  crs_geographic = 4326,         # WGS84
  crs_projected = 3857          # Web Mercator (meters)
  
  # File paths
#  input_file = "rbd_thailand.csv",
#  output_points = "rbd_points.gpkg",
#  output_surfaces = "rbd_surfaces.gpkg",
#  output_diagnostics = "rbd_diagnostics.rds"
)


fit_best_variogram <- function(formula, data, models = CONFIG$vgm_models) {
  vgm_emp <- variogram(formula, data)
  best_fit <- NULL
  best_sse <- Inf
  best_model <- NULL
  
  for(model_name in models) {
    fit <- tryCatch({
      fit.variogram(vgm_emp, vgm(model_name))
    }, error = function(e) NULL)
    
    if(!is.null(fit)) {
      # Calculate SSE
      pred <- variogramLine(fit, maxdist = max(vgm_emp$dist))
      interp_gamma <- approx(pred$dist, pred$gamma, xout = vgm_emp$dist)$y
      sse <- sum((vgm_emp$gamma - interp_gamma)^2, na.rm = TRUE)
      
      if(sse < best_sse) {
        best_sse <- sse
        best_fit <- fit
        best_model <- model_name
      }
    }
  }
  
  if(is.null(best_fit)) {
    stop("Failed to fit any variogram model")
  }
  
  message("Best variogram model: ", best_model, " (SSE = ", round(best_sse, 4), ")")
  
  return(list(model = best_fit, type = best_model, sse = best_sse, empirical = vgm_emp))
}

#' Create standardized spatial map
#' @param grid_data Grid data with predictions
#' @param var_name Variable name to plot
#' @param title Plot title
#' @param pts_data Optional point data to overlay

create_spatial_map <- function(grid_data, var_name, title, pts_data = NULL, 
                               limits = NULL, palette = "viridis") {
  
  coords_df <- as.data.frame(st_coordinates(grid_data))
  coords_df[[var_name]] <- grid_data[[var_name]]
  
  p <- ggplot() +
    geom_raster(data = coords_df, aes(x = X, y = Y, fill = .data[[var_name]])) +
    coord_equal() +
    theme_minimal() +
    theme(
      legend.position = "right",
      panel.grid = element_blank(),
      axis.title = element_blank()
    ) +
    labs(title = title)
  
  # Add color scale
  if(!is.null(limits)) {
    p <- p + scale_fill_viridis_c(name = var_name, limits = limits, option = palette)
  } else {
    p <- p + scale_fill_viridis_c(name = var_name, option = palette)
  }
  
  # Overlay points if provided
  if(!is.null(pts_data)) {
    pts_coords <- cbind(as.data.frame(st_coordinates(pts_data)), 
                        severity = pts_data$leaf_blast_pc)
    p <- p + geom_point(data = pts_coords, aes(x = X, y = Y), 
                        size = 0.5, alpha = 0.4, color = "white")
  }
  
  return(p)
}

# -------------------------
### Main Analysis Pipeline ####
# -------------------------

#' Main function to run complete spatial analysis
run_spatial_analysis <- function(input_file, 
                                  use_simulated = FALSE) {
  
   df <- input_file
   # -------------------------
  # 2. Create Spatial Objects
  # -------------------------
  message("\nCreating spatial objects...")
  pts <- st_as_sf(df, coords = c("lon", "lat"), crs = CONFIG$crs_geographic)
  pts_m <- st_transform(pts, CONFIG$crs_projected)
  
  # -------------------------
  # 3. Spatial Autocorrelation Analysis
  # -------------------------
  message("\nPerforming spatial autocorrelation analysis...")
  
  coords <- st_coordinates(pts_m)
  nb <- knearneigh(coords, k = CONFIG$k_neighbors) |> knn2nb()
  lw <- nb2listw(nb, style = "W")
  
  # Global Moran's I
  m_global <- moran.test(pts_m$leaf_blast_pc, lw)
  message("Global Moran's I: ", round(m_global$estimate[1], 4), 
          " (p-value: ", format.pval(m_global$p.value, digits = 3), ")")
  
  # Local Moran's I (LISA)
  li <- localmoran(pts_m$leaf_blast_pc, lw)
  pts_m$Ii <- li[, 1]
  pts_m$Ii_pval <- li[, 5]
  pts_m$Z <- scale(pts_m$leaf_blast_pc)[, 1]
  
  # LISA classification
  pts_m$LISA_class <- case_when(
    pts_m$Ii_pval > 0.05 ~ "Not significant",
    pts_m$Z > 0 & pts_m$Ii > 0 ~ "High-High",
    pts_m$Z < 0 & pts_m$Ii > 0 ~ "Low-Low",
    pts_m$Z > 0 & pts_m$Ii < 0 ~ "High-Low",
    pts_m$Z < 0 & pts_m$Ii < 0 ~ "Low-High",
    TRUE ~ "Not significant"
  )
  
  lisa_summary <- table(pts_m$LISA_class)
  message("LISA clusters: ", paste(names(lisa_summary), "=", lisa_summary, collapse = ", "))
  
  # Getis-Ord G* hotspot analysis
  gstar <- localG(pts_m$leaf_blast_pc, lw)
  pts_m$Gi_star <- as.numeric(gstar)
  
  # -------------------------
  # 4. Ripley's K Function
  # -------------------------
  message("\nCalculating Ripley's K function...")
  
  win <- as.owin(st_bbox(pts_m))
  pp <- ppp(x = coords[, 1], y = coords[, 2], window = win, marks = pts_m$leaf_blast_pc)
  Kest_res <- Kest(pp)
  
  # -------------------------
  # 5. Create Prediction Grid
  # -------------------------
  message("\nCreating prediction grid...")
  
  bbox <- st_bbox(pts_m)
  rast <- rast(
    xmin = bbox["xmin"], xmax = bbox["xmax"],
    ymin = bbox["ymin"], ymax = bbox["ymax"],
    resolution = CONFIG$grid_resolution,
    crs = paste0("EPSG:", CONFIG$crs_projected)
  )
  grid <- as.points(rast) |> st_as_sf()
  message("Grid size: ", nrow(grid), " cells")
  
  # -------------------------
  # 6. Inverse Distance Weighting (IDW)
  # -------------------------
  message("\nPerforming IDW interpolation...")
  
  g_idw <- gstat(id = "sev", formula = leaf_blast_pc ~ 1, data = pts_m,
                 set = list(idp = CONFIG$idp))
  idw_pred <- predict(g_idw, newdata = grid)
  grid$sev_idw <- idw_pred$sev.pred
  
  # -------------------------
  # 7. Ordinary Kriging (OK)
  # -------------------------
  message("\nPerforming Ordinary Kriging...")
  
  vgm_ok <- fit_best_variogram(leaf_blast_pc ~ 1, pts_m)
  
  ok_pred <- krige(leaf_blast_pc ~ 1, pts_m, grid, model = vgm_ok$model, nmax = 30)
  grid$sev_ok <- ok_pred$var1.pred
  grid$sev_ok_se <- sqrt(ok_pred$var1.var)
   
  # -------------------------
  # 8. Indicator Kriging (IK)
  # -------------------------
  message("\nPerforming Indicator Kriging (threshold = ", CONFIG$ik_threshold, "%)...")
  
  pts_m$ind_threshold <- as.integer(pts_m$leaf_blast_pc >= CONFIG$ik_threshold)
  
  vgm_ik <- fit_best_variogram(ind_threshold ~ 1, pts_m)
  
  ik_pred <- krige(ind_threshold ~ 1, pts_m, grid, model = vgm_ik$model, nmax = 30)
  grid$prob_ge_threshold <- pmin(pmax(ik_pred$var1.pred, 0), 1)
  
  # -------------------------
  # 9. Generate Maps
  # -------------------------
  message("\nGenerating spatial maps...")
  
  grid_ll <- st_transform(grid, CONFIG$crs_geographic)
  pts_ll <- st_transform(pts_m, CONFIG$crs_geographic)
  
  map_idw <- create_spatial_map(grid_ll, "sev_idw", "IDW Interpolation", pts_ll)
  map_ok <- create_spatial_map(grid_ll, "sev_ok", "Ordinary Kriging", pts_ll)
  map_ok_se <- create_spatial_map(grid_ll, "sev_ok_se", "OK Standard Error", palette = "plasma")
  map_ik <- create_spatial_map(grid_ll, "prob_ge_threshold", 
                               paste0("Probability (Severity ≥ ", CONFIG$ik_threshold, "%)"),
                               pts_ll, limits = c(0, 1), palette = "magma")
  
  # -------------------------
  # 10. Export Results
  # -------------------------
  message("\nExporting results...")
  
  st_write(pts_m, CONFIG$output_points, delete_dsn = TRUE, quiet = TRUE)
  st_write(grid, CONFIG$output_surfaces, delete_dsn = TRUE, quiet = TRUE)
  
  diagnostics <- list(
    config = CONFIG,
    moran_global = m_global,
    lisa_summary = lisa_summary,
    ripley_k = Kest_res,
    vgm_ok = vgm_ok,
    vgm_ik = vgm_ik,
    ok_cv = list(
      rmse = rmse_ok,
      mae = mae_ok,
      r2 = r2_ok,
      results = cv_ok
    ),
    maps = list(
      idw = map_idw,
      ok = map_ok,
      ok_se = map_ok_se,
      ik = map_ik
    )
  )
  
  saveRDS(diagnostics, CONFIG$output_diagnostics)
  
  message("\n========== Analysis Complete ==========")
  message("Output files:")
  message("  - Points: ", CONFIG$output_points)
  message("  - Surfaces: ", CONFIG$output_surfaces)
  message("  - Diagnostics: ", CONFIG$output_diagnostics)
  
  return(diagnostics)
}

# -------------------------
# Execute Analysis
# -------------------------

# Run with simulated data (set to FALSE to use real data)
results <- run_spatial_analysis(use_simulated = TRUE)

# Display maps
print(results$maps$idw)
print(results$maps$ok)
print(results$maps$ok_se)
print(results$maps$ik)
