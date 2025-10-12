# ---- Packages ----
library(sf)
library(gstat)
library(stars)
library(terra) # ใช้ mask/crop ให้จบสวย

# ---- 1) ขอบเขตประเทศไทย (thai_prov) ----
# ถ้าเป็น SpatVector (จาก .rds ของ geodata) ให้แปลงเป็น sf ก่อน
thai_prov <- readRDS("data/gadm/gadm41_THA_1_pk.rds") # เปลี่ยน path ตามไฟล์ของคุณ

thai_prov_sf <- if (inherits(thai_prov, "SpatVector")) {
  st_as_sf(thai_prov)
} else {
  thai_prov
}

# ใช้ UTM Zone 47N เพื่อให้หน่วยเป็น "เมตร"
thai_prov_sf <- st_transform(thai_prov_sf, 32647)
thai_union <- st_union(thai_prov_sf) # รวมเป็น polygon เดียวเพื่อทำกริด/ตัดขอบ

# ---- 2) จุดตัวอย่าง (ตัวอย่าง: ใช้ centroid จังหวัดแทน) ----
# ถ้าคุณมีจุดจริงอยู่แล้ว ให้ใช้จุดจริง + คอลัมน์ค่าที่จะ interpolate แทนบล็อกนี้

#set.seed(123)
#sample_points <- st_centroid(thai_prov_sf) |>
#  st_as_sf() |>
#  mutate(value = runif(n(), 0, 100)) # แทนที่ด้วยคอลัมน์จริงของคุณ เช่น risk

# ---- 3) กริดสำหรับพยากรณ์ (ศูนย์กลางเซลล์) ----
cell_m <- 20000 # ขนาดเซลล์ 20 กม. ปรับได้
grid_pts <- st_make_grid(
  thai_union,
  cellsize = cell_m,
  what = "centers",
  square = TRUE
)

grid_sf <- st_as_sf(grid_pts)
st_crs(grid_sf) <- st_crs(thai_union)

# เอาเฉพาะจุดกริดที่อยู่ “ในประเทศ”
grid_sf <- grid_sf[st_within(grid_sf, thai_union, sparse = FALSE), , drop = FALSE]

# ---- 4) IDW → ได้ค่าที่จุดกริด (ยังเป็นจุด) ----
idw_pt <- gstat::idw(
  value ~ 1,
  locations = sample_points,
  newdata = grid_sf,
  idp = 2
) # ปรับ idp ได้

# ---- 5) จุด → raster stars (นี่แหละ idw_ras) ----
idw_ras <- st_rasterize(idw_pt["var1.pred"], dx = cell_m, dy = cell_m)
# ถึงตรงนี้คุณมี 'idw_ras' แล้ว

# ---- 6) ตัดขอบนอกประเทศ (cut-out) ----
# วิธี robust: ใช้ terra mask + crop แล้วแปลงกลับ stars
r_idw <- rast(idw_ras) # stars -> SpatRaster
poly_vect <- vect(thai_union) # sf    -> SpatVector
r_masked <- mask(r_idw, poly_vect) |> crop(poly_vect)
idw_masked <- st_as_stars(r_masked) # กลับมาเป็น stars พร้อม plot

# ---- 7) Plot โทนสีฟ้า-เหลือง-ส้ม-แดง ----
pal <- c("#2c7bb6", "#abd9e9", "#ffffbf", "#fdae61", "#d7191c")
library(ggplot2)

ggplot() +
  geom_stars(data = idw_masked, aes(fill = var1.pred)) +
  scale_fill_gradientn(
    colors = pal,
    name = "Severity",
    na.value = "transparent"
  ) +
  geom_sf(data = thai_prov_sf, fill = NA, color = "black", linewidth = 0.35) +
  coord_sf(expand = FALSE) +
  labs(title = "IDW Interpolation (Thailand)", x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())


#### ---- >
# go to each analysis
# load this library
required_packages <- c(
  "sf",
  "spdep",
  "spatstat.geom",
  "spatstat.explore",
  "gstat",
  "terra",
  "dplyr",
  "classInt",
  "ggplot2",
  "viridis",
  "readr",
  "tibble"
)

coords <- st_coordinates(pts)
  nb <- knearneigh(coords, k = 8) |> knn2nb()
  lw <- nb2listw(nb, style = "W")

  # Global Moran's I
  m_global <- moran.test(pts_m$leaf_blast_pc, lw)
  message(
    "Global Moran's I: ",
    round(m_global$estimate[1], 4),
    " (p-value: ",
    format.pval(m_global$p.value, digits = 3),
    ")"
  )