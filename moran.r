
# ใช้ k-nearest neighbors (k=8) ตามวิธี “optimized by nearest locations”
coords <- st_coordinates(pts)
nb  <- knearneigh(coords, k = 8) |> knn2nb()
lw  <- nb2listw(nb, style = "W")

# Global Moran’s I
m_global <- moran.test(pts$leaf_blast_pc, lw)

# Local Moran’s I (LISA) + จัดหมวด HH/LL/HL/LH
li <- localmoran(pts$leaf_blast_pc, lw)
pts$Ii   <- li[,1]
pts$Z    <- scale(pts$leaf_blast_pc)[,1]
# จำแนกคลัสเตอร์แบบมาตรฐาน
pts$LISA_class <- dplyr::case_when(
  pts$Z > 0 & pts$Ii > 0 ~ "High-High",
  pts$Z < 0 & pts$Ii > 0 ~ "Low-Low",
  pts$Z > 0 & pts$Ii < 0 ~ "High-Low",
  pts$Z < 0 & pts$Ii < 0 ~ "Low-High",
  TRUE ~ "Not sig"
)

# showing map of pts at differnt LISA class
# Plot points by LISA class
ggplot() +
  geom_sf(data = thai_prov_sf, fill = NA, color = "gray60", linewidth = 0.3) +
  geom_sf(data = pts, aes(color = LISA_class), size = 2, alpha = 0.8) +
  scale_color_manual(
    values = c(
      "High-High" = "#D73027",
      "Low-Low" = "#2166AC",
      "High-Low" = "#FDAE61",
      "Low-High" = "#92C5DE",
      "Not sig" = "gray80"
    ),
    name = "LISA Cluster"
  ) +
  labs(
    title = "Local Moran's I (LISA) Cluster Map",
    x = NULL, y = NULL
  ) +
  theme_minimal()

# within one province showing many class, i want to selct the province that have class most frequncy


pts %>% filter(LISA_class == "High-High")

# want to show province not point showing cluster and if that province is high-high and high-low
# Aggregate LISA class for each province (most frequent class)
prov_lisa <- pts |>
  st_drop_geometry() |>
  group_by(province) |>
  count(LISA_class) |>
  # slice_max(n, n = 1, with_ties = FALSE) |>
  dplyr::select(province, LISA_class)

# datatable of table frequency 
lisa.dat <- table(prov_lisa$LISA_class, prov_lisa$province) %>% as.data.frame()

# select the province where highest frequency
prov.moranI <- lisa.dat %>% filter(Freq > 0) %>% group_by(Var2) %>% 
  slice_max(order_by = Freq, n = 1, with_ties = FALSE)

write.csv(prov.moranI, "prov.moranI.csv")

#============================

HH <- lisa.dat %>% filter(Freq > 0) %>% group_by(Var1, Var2) %>% 
  slice_max(order_by = Freq, n = 1, with_ties = FALSE) %>% 
  filter(Var1 == "High-High")

LL <- lisa.dat %>% filter(Freq > 0) %>% group_by(Var1, Var2) %>% 
  slice_max(order_by = Freq, n = 1, with_ties = FALSE) %>% 
  filter(Var1 == "Low-Low")

HL <- lisa.dat %>% filter(Freq > 0) %>% group_by(Var1, Var2) %>% 
  slice_max(order_by = Freq, n = 1, with_ties = FALSE) %>% 
  filter(Var1 == "High-Low")

LH <- lisa.dat %>% filter(Freq > 0) %>% group_by(Var1, Var2) %>% 
  slice_max(order_by = Freq, n = 1, with_ties = FALSE) %>% 
  filter(Var1 == "Low-High")






HH <- prov_lisa %>% filter(LISA_class == "High-High")
LL <- prov_lisa %>% filter(LISA_class == "Low-Low")
HL <- prov_lisa %>% filter(LISA_class == "High-Low")
LH <- prov_lisa %>% filter(LISA_class == "Low-High")



LH <- pts |>
  st_drop_geometry() |>
  group_by(province) |>
  count(LISA_class) |>
  filter(LISA_class == "High-High" | LISA_class == "Low-High") |>
  slice_max(n, n = 1, with_ties = FALSE) |>
    select(province, LISA_class) |>
  filter(LISA_class == "Low-High")



HH <- pts |>
  st_drop_geometry() |>
  group_by(province) |>
  count(LISA_class) |>
  filter(LISA_class == "High-High" | LISA_class == "Low-High") |>
  slice_max(n, n = 1, with_ties = FALSE) |>
    select(province, LISA_class) |>
  filter(LISA_class == "High-High")



prov_lisa %>% filter(LISA_class == "High-High")
# Join LISA class to province polygons
thai_prov_sf_lisa <- thai_prov_sf |>
  left_join(prov_lisa, by = "province")

# Plot provinces colored by LISA class
ggplot(thai_prov_sf_lisa) +
  geom_sf(aes(fill = LISA_class), color = "gray40", linewidth = 0.3) +
  scale_fill_manual(
    values = c(
      "High-High" = "#D73027",
      "High-Low" = "#FDAE61",
      "Low-Low" = "#2166AC",
      "Low-High" = "#92C5DE",
      "Not sig" = "gray80"
    ),
    name = "LISA Cluster"
  ) +
  labs(
    title = "Province-level LISA Cluster Map",
    x = NULL, y = NULL
  ) +
  theme_minimal()

thai_prov_sf_lisa %>% filter(LISA_class == "High-High")