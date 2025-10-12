# 1) ข้อมูลขอบเขตและจุดตัวอย่าง (ของนายมีอยู่แล้ว)
#    thai_prov_sf, thai_union, pts (มีคอลัมน์ severity)
#    ถ้ายังไม่มี ให้ใช้จุดที่สร้างจาก lat/lon เหมือนตอน IDW

# 2) กริดพยากรณ์
#cell_m <- 10000
grid <- st_make_grid(thai_union, cellsize = cell_m, what = "centers", square = TRUE) |>
        st_as_sf()
st_crs(grid) <- st_crs(thai_union)

# 3) สร้างโมเดล Kriging (ordinary)
#    ขั้นแรกคำนวณ variogram
vgm_emp <- variogram(leaf_blast_pc ~ 1, locations = pts)

# ดู variogram จริงก่อน (optional)
plot(vgm_emp, main = "Empirical Variogram")

# 4) fit variogram model (เลือกแบบ)
vgm_fit <- fit.variogram(vgm_emp, model = vgm("Sph"))  # Spherical model
plot(vgm_emp, vgm_fit)

# 5) Ordinary Kriging
kriged <- krige(formula = leaf_blast_pc ~ 1,
                locations = pts,
                newdata = grid,
                model = vgm_fit)
# ข้างบนไม่ได้
# 6) แปลงเป็น raster stars (สำหรับ plot)
kriged_ras <- st_rasterize(ok_pred["var1.pred"], dx = cell_m, dy = cell_m)

# 7) ตัดขอบนอกประเทศ
r_masked   <- mask(rast(kriged_ras), vect(thai_union)) |> crop(vect(thai_union))
kriged_masked <- st_as_stars(r_masked)

# 8) Plot แผนที่
pal <- c("#2c7bb6","#abd9e9","#ffffbf","#fdae61","#d7191c")

ggplot() +
  geom_stars(data = kriged_masked, aes(fill = var1.pred)) +
  scale_fill_gradientn(colors = pal, name = "Predicted Severity", na.value = "transparent") +
  geom_sf(data = thai_prov_sf, fill = NA, color = "black", linewidth = 0.35) +
  coord_sf(expand = FALSE) +
  labs(title = "Ordinary Kriging Prediction (Thailand)",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())

###----

# auto_map
# install.packages("automap")
library(automap)

ak <- automap::autoKrige(leaf_blast_pc ~ 1, pts, grid, nmax = 30)  # OK auto
ok_pred <- ak$krige_output  # sf ของจุดกริด มี var1.pred / var1.var

cell_m <- attr(st_geometry(grid), "cellsize") %||% 10000  # ถ้าไม่รู้ cellsize ตั้งเอง
ok_ras <- st_rasterize(ok_pred["var1.pred"], dx = cell_m, dy = cell_m)

r_masked    <- mask(rast(ok_ras), vect(thai_union)) |> crop(vect(thai_union))
ok_masked   <- st_as_stars(r_masked)

pal <- c("#2c7bb6","#abd9e9","#ffffbf","#fdae61","#d7191c")

ggplot() +
  geom_stars(data = ok_masked, aes(fill = var1.pred)) +
  scale_fill_gradientn(colors = pal, name = "Predicted (OK)", na.value = "transparent") +
  geom_sf(data = thai_prov_sf, fill = NA, color = "black", linewidth = 0.35) +
  coord_sf(expand = FALSE) +
  labs(title = "Ordinary Kriging (Thailand)", x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())