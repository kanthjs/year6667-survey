# start with
# 1.cleaning-data.r

# สร้างกริดพยากรณ์
# -----------------------------
cell_m <- 10000  # 20 กม. (ปรับละเอียดได้)
grid <- st_make_grid(thai_union, cellsize = cell_m, what = "centers", square = TRUE) |>
        st_as_sf()
st_crs(grid) <- st_crs(thai_union)

# -----------------------------
# 3) IDW (ค่าที่จุดกริด) -> raster stars
# -----------------------------
idw_pt  <- gstat::idw(leaf_blast_pc ~ 1, locations = pts, newdata = grid, 
  idp = 1,
  nmax = 1000,          # จำนวนเพื่อนบ้าน
  maxdist = 200000
)
idw_ras <- st_rasterize(idw_pt["var1.pred"], dx = cell_m, dy = cell_m)


# -----------------------------
# 4) ตัดขอบนอกประเทศ (cut-out)
# -----------------------------
r_masked   <- mask(rast(idw_ras), vect(thai_union)) |> 
  crop(vect(thai_union))
idw_masked <- st_as_stars(r_masked)

# -----------------------------
# 5) วาดแผนที่ (โทนสี ฟ้า-เหลือง-ส้ม-แดง)
# -----------------------------
pal <- c("#2c7bb6","#abd9e9","#ffffbf","#fdae61","#d7191c")

# blast epi with IDW interpolation 
ggplot() +
  geom_stars(data = idw_masked, aes(fill = var1.pred)) +
  scale_fill_gradientn(colors = pal, name = "Severity", na.value = "transparent") +
  geom_sf(data = thai_prov_sf, fill = NA, color = "black", linewidth = 0.35) +
  coord_sf(expand = FALSE) +
  labs(title = "IDW Interpolation (Thailand)", x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())