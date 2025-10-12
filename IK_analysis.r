# ---- 1) ข้อมูลจุดและกริด (ต้องมี CRS เดียวกันเป็นเมตร)
# pts  = จุดตัวอย่าง (sf POINT)
# grid = จุดกริด (sf POINT)
stopifnot(st_crs(pts) == st_crs(grid))

# ---- 2) สร้างตัวแปรบ่งชี้ (indicator variable)
# ตั้ง threshold ตามโจทย์ เช่น severity > 20 ถือว่า "เสี่ยงสูง"
threshold <- 5
pts <- pts |> mutate(I_value = ifelse(leaf_blast_pc > threshold, 1, 0))

# ---- 3) สร้าง empirical variogram จาก I(x)
vgm_emp_ik <- variogram(I_value ~ 1, pts)

# ---- 4) fit variogram model (เลือกแบบง่าย ๆ ก่อน เช่น Exponential)
vgm_fit_ik <- fit.variogram(vgm_emp_ik, model = vgm("Exp"))
plot(vgm_emp_ik, vgm_fit_ik, main = "Indicator Variogram")

# ---- 5) Indicator Kriging
ik_pred <- krige(I_value ~ 1,
                 locations = pts,
                 newdata   = grid,
                 model     = vgm_fit_ik,
                 nmax      = 30)

# ---- 6) แปลงผลพยากรณ์ (ความน่าจะเป็น) เป็น raster
cell_m <- 10000
ik_ras <- st_rasterize(ik_pred["var1.pred"], dx = cell_m, dy = cell_m)

# ---- 7) ตัดขอบประเทศ
r_masked   <- mask(rast(ik_ras), vect(thai_union)) |> crop(vect(thai_union))
ik_masked  <- st_as_stars(r_masked)
ik_masked$var1.pred[is.na(ik_masked$var1.pred)] <- 0
# ---- 8) วาดแผนที่ (พาเลตต์โทนเดียวจากฟ้า->แดง)
pal <- c("#2c7bb6","#abd9e9","#ffffbf","#fdae61","#d7191c")

ggplot() +
  geom_stars(data = ik_masked, aes(fill = var1.pred)) +
  scale_fill_gradientn(colors = pal, name = "P(Z > threshold)", na.value = "transparent",
                       limits = c(0,1)) +
  geom_sf(data = thai_prov_sf, fill = NA, color = "black", linewidth = 0.35) +
  coord_sf(expand = FALSE) +
  labs(title = paste0("Indicator Kriging: P(leaf_blast_pc > ", threshold, ")"),
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())


### test not to have NA
vgm_emp_ik <- variogram(I_value ~ 1, pts)
vgm_fit_ik <- fit.variogram(vgm_emp_ik, vgm("Sph"))

## 5) Indicator kriging — บังคับให้มีเพื่อนบ้านเสมอ
ik_pred <- krige(
  I_value ~ 1,
  locations = pts,
  newdata   = grid,
  model     = vgm_fit_ik,
  nmin      = 1,      # ยอมใช้เพื่อนบ้าน 1 จุดก็ยังคำนวณ
  nmax      = 50,     # เพดานเพื่อนบ้าน
  maxdist   = 1e7     # รัศมีค้นหาใหญ่พอ (เมตร)
)

## 6) raster + mask (ตอนนี้ควรแทบไม่มี NA แล้ว)
ik_ras   <- st_rasterize(ik_pred["var1.pred"], dx = cell_m, dy = cell_m)
r_masked <- mask(rast(ik_ras), vect(thai_union)) |> crop(vect(thai_union))
ik_masked <- st_as_stars(r_masked)

## (ออปชั่น) กัน NA หลุด: เติม 0 ให้ cell ที่ยังเป็น NA
ik_masked$var1.pred[is.na(ik_masked$var1.pred)] <- 0