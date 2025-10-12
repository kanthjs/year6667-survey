# =============================================================================
# Spatial Interpolation of Soil CFU using IDW Method
# Fixed Version by P'Tonkhao for N'Kan
# =============================================================================

#  โหลด Package
library(sf)
library(dplyr)
library(ggplot2)
library(gstat)
library(stars)
library(ggspatial)
library(geodata)
library(terra)
# level = 1 คือจังหวัด
#thai_prov <- geodata::gadm(country = "THA", level = 1, path = "data")
thai_prov <- readRDS("D:/Github/year6667-survey/data/gadm/gadm41_THA_1_pk.rds")
# แปลงจาก SpatVector เป็น sf
thai_prov_sf <- st_as_sf(thai_prov)

# แปลงพิกัดเป็น UTM Zone 47N (หน่วยเมตร)
thai_prov_utm <- st_transform(thai_prov_sf, 32647) # UTM Zone 47N สำหรับไทย

# 4. จำลองข้อมูลจุดตัวอย่าง (100 จุด)
set.seed(123)
sample_points <- st_sample(thai_prov_utm, 100) %>%
  st_as_sf() %>%
  mutate(severity = runif(100, 0, 100))

# 5. สร้างกริดสำหรับ Interpolation
# ใช้ st_bbox และแปลงเป็น stars object
grid <- st_as_stars(st_bbox(thai_prov_utm), dx = 10000, dy = 10000)

# ตั้งค่า CRS ให้ตรงกับข้อมูลต้นทาง
st_crs(grid) <- st_crs(thai_prov_utm)

# 6. ทำ IDW Interpolation
idw_result <- gstat::idw(
  formula = severity ~ 1,
  locations = sample_points,
  newdata = grid,
  idp = 2 # inverse distance power (ค่าเริ่มต้น)
)

# ---- 5) จุด → raster stars (นี่แหละ idw_ras) ----
idw_ras <- st_rasterize(idw_result["var1.pred"], dx = 10000, dy = 10000)

# 7. Mask ให้แสดงเฉพาะพื้นที่ที่สนใจ
idw_masked <- idw_result
# แปลง polygon ให้มี CRS ตรงกับ IDW raster
thai_prov_utm <- st_transform(thai_prov_utm, st_crs(idw_result))

# ใช้ st_intersects() แบบ vectorized แล้วให้ผลขนาดตรงกัน
mask <- st_intersects(idw_result, thai_prov_utm, sparse = FALSE)

# mask เป็น matrix TRUE/FALSE มีขนาดเท่ากับ raster grid
idw_masked <- idw_result
idw_masked[!mask] <- NA


# 8. สร้างแผนที่
final_map <- ggplot() +
  # พื้นหลัง: ค่า CFU ที่ประมาณได้
  geom_stars(data = idw_result, aes(fill = var1.pred), alpha = 0.8) +

  # สเกลสี: Blue (ต่ำ) -> Yellow (กลาง) -> Red (สูง)
  scale_fill_gradientn(
    colors = c(
      "#2166AC",
      "#4393C3",
      "#92C5DE",
      "#FFFFBF",
      "#FDAE61",
      "#F46D43",
      "#D73027"
    ),
    name = "Severity",
    na.value = "transparent",
    limits = c(0, 100)
  ) +

  # เส้นขอบเขตจังหวัด
  geom_sf(data = thai_prov_utm, fill = NA, color = "black", linewidth = 0.3) +

  # จุดตัวอย่าง
  #geom_sf(data = sample_points, shape = 21, fill = "white",
  #        color = "black", size = 2, stroke = 0.5) +

  # มาตราส่วนและทิศเหนือ
  annotation_scale(
    location = "bl",
    width_hint = 0.3,
    text_cex = 0.8
  ) +
  annotation_north_arrow(
    location = "tr",
    which_north = "true",
    style = north_arrow_fancy_orienteering(),
    height = unit(1.2, "cm"),
    width = unit(1.2, "cm")
  ) +

  # ชื่อและรายละเอียด
  labs(
    title = "Spatial Distribution of Leaf Blast Severity",
    subtitle = "Inverse Distance Weighted (IDW) Interpolation from 100 Survey Points",
    x = "Easting (m)",
    y = "Northing (m)"
  ) +

  # ธีมแผนที่
  theme_minimal() +
  theme(
    panel.grid = element_line(color = "gray90", linewidth = 0.2),
    panel.background = element_rect(fill = "white", color = NA),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    axis.text = element_text(size = 8),
    legend.position = "right",
    legend.key.height = unit(1.5, "cm")
  )

# แสดงแผนที่
print(final_map)


## croppc
thai_prov_sf <- if (inherits(thai_prov, "SpatVector")) {
  st_as_sf(thai_prov)
} else {
  thai_prov
}

thai_prov_sf <- st_transform(thai_prov_sf, st_crs(idw_ras))

# 2) stars -> SpatRaster, sf -> SpatVector
r_idw <- rast(idw_ras)
poly <- vect(thai_prov_sf)

# 3) ตัดนอกขอบเขตทิ้ง + บีบกรอบ
r_masked <- mask(r_idw, poly) |> crop(poly)

# 4) กลับเป็น stars เพื่อ ggplot/stars ต่อ
idw_masked <- st_as_stars(r_masked)

###

library(spdep)
library(spatstat.geom)
library(spatstat.explore)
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

pts$LISA_class

# want to show province not point showing cluster and if that province is high-high and high-low
# Aggregate LISA class for each province (most frequent class)
prov_lisa <- pts |>
  st_drop_geometry() |>
  group_by(province) |>
  count(LISA_class) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  select(province, LISA_class)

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