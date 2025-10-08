# =============================================================================
# Spatial Interpolation of Soil CFU using IDW Method
# Fixed Version by P'Tonkhao for N'Kan
# =============================================================================

# 1. ติดตั้ง Package (รันครั้งเดียว แล้ว comment ทิ้ง)
# install.packages(c("sf", "dplyr", "ggplot2", "gstat", "stars", "ggspatial"))

# 2. โหลด Package
library(sf)
library(dplyr)
library(ggplot2)
library(gstat)
library(stars)
library(ggspatial)

# โหลดข้อมูลจังหวัดไทย (สมมติว่ามี shapefile อยู่แล้ว)
thai_prov <- st_read("path/to/thailand_provinces.shp")
thai_prov_utm <- st_transform(thai_prov, crs = 32647) # UTM Zone 47N สำหรับไทย

# แล้วใช้ thai_prov_utm แทน nc_utm ในโค้ดทั้งหมด

# 4. จำลองข้อมูลจุดตัวอย่าง (100 จุด)
set.seed(123)
sample_points <- st_sample(nc_utm, 100) %>%
  st_as_sf() %>%
  mutate(cfu_g_soil = runif(100, 0, 200))

# 5. สร้างกริดสำหรับ Interpolation
# ใช้ st_bbox และแปลงเป็น stars object
grid <- st_as_stars(st_bbox(nc_utm), dx = 10000, dy = 10000)

# ตั้งค่า CRS ให้ตรงกับข้อมูลต้นทาง
st_crs(grid) <- st_crs(nc_utm)

# 6. ทำ IDW Interpolation
idw_result <- gstat::idw(
  formula = cfu_g_soil ~ 1,
  locations = sample_points,
  newdata = grid,
  idp = 2  # inverse distance power (ค่าเริ่มต้น)
)

# 7. Mask ให้แสดงเฉพาะพื้นที่ที่สนใจ
idw_masked <- idw_result
idw_masked[[1]][is.na(st_intersects(st_as_sf(idw_result, as_points = FALSE), 
                                     nc_utm, sparse = FALSE))] <- NA

# 8. สร้างแผนที่
final_map <- ggplot() +
  # พื้นหลัง: ค่า CFU ที่ประมาณได้
  geom_stars(data = idw_result, aes(fill = var1.pred), alpha = 0.8) +
  
  # สเกลสี: Blue (ต่ำ) -> Yellow (กลาง) -> Red (สูง)
  scale_fill_gradientn(
    colors = c("#2166AC", "#4393C3", "#92C5DE", "#FFFFBF", 
               "#FDAE61", "#F46D43", "#D73027"),
    name = "CFU/g of soil",
    na.value = "transparent",
    limits = c(0, 200)
  ) +
  
  # เส้นขอบเขตจังหวัด
  geom_sf(data = nc_utm, fill = NA, color = "black", linewidth = 0.5) +
  
  # จุดตัวอย่าง
  geom_sf(data = sample_points, shape = 21, fill = "white", 
          color = "black", size = 2, stroke = 0.5) +
  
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
    title = "Spatial Distribution of Soil CFU in North Carolina",
    subtitle = "Inverse Distance Weighted (IDW) Interpolation from 100 Sample Points",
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

# =============================================================================
# หมายเหตุสำหรับน้องกันต์:
# - หากต้องการใช้ข้อมูลจริงจากไทย ให้โหลด shapefile ของจังหวัดไทยด้วย st_read()
# - ปรับค่า dx, dy ในการสร้างกริดตามความละเอียดที่ต้องการ
# - ค่า idp (inverse distance power) สามารถปรับได้ (2-3 เป็นค่าทั่วไป)
# =============================================================================