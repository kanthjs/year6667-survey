# ---- Packages ----
library(readxl)
library(dplyr)
library(sf)
library(ggplot2)
library(stringr)

# ---- 1) อ่านตาราง index จาก Excel ----
# ถ้าไฟล์อยู่โฟลเดอร์ทำงาน ให้ใช้ชื่อไฟล์ตรง ๆ
# setwd("โฟลเดอร์ที่มีไฟล์ moran_province.xlsx") # ถ้าจำเป็น
moran_df <- read_excel("moran_province.xlsx", sheet = "prov moranI") |>
  rename(index = indec) |>
  mutate(
    province = str_squish(province),
    index = factor(index,
                   levels = c("High-High","High-Low","Low-High","Low-Low"))
  )

# ---- 2) โหลดขอบเขตจังหวัดไทย (GeoJSON) ----
# แหล่งข้อมูลสาธารณะ: OpenGISData-Thailand
#th_prov <- st_read(
#  "https://raw.githubusercontent.com/chingchai/OpenGISData-Thailand/master/provinces.geojson",
#  quiet = TRUE, options = "ENCODING=UTF-8"
#) |>
  # ชื่อจังหวัดไทยในไฟล์อยู่คอลัมน์ name_th
#  mutate(name_th = str_squish(name_th))

# ---- 3) จูนชื่อจังหวัดให้ match กัน (กันช่องว่าง/วรรณยุกต์เพี้ยนเล็กน้อย) ----
# ถ้าเคสชื่อไม่ตรง ให้ทำ mapping เพิ่มตรงนี้ได้
# ตัวอย่างการแก้บางเคสที่พบบ่อย:
m_fix <- moran_df |>
  mutate(
    province = case_when(
      province == "กรุงเทพฯ" ~ "กรุงเทพมหานคร",
      TRUE ~ province
    )
  )

# remove "จังหวัด" outoff from NL_NAME_1
#thai_prov_sf$th_prov <- 

thai_prov_sf$NL_NAME_1 <- gsub("^จังหวัด", "", thai_prov_sf$NL_NAME_1)


# ---- 4) Join ตาราง index กับชั้นข้อมูลจังหวัด ----
th_map <- thai_prov_sf |>
  left_join(m_fix, by = c("NL_NAME_1" = "province"))

# เช็คจังหวัดที่ยัง join ไม่ติด (ถ้ามี)
not_matched <- th_map |>
  st_drop_geometry() |>
  filter(is.na(index)) |>
  pull(NL_NAME_1)
if (length(not_matched) > 0) {
  message("จังหวัดที่ยังไม่มี index: ", paste(not_matched, collapse = ", "))
}

# ---- 5) วาดแผนที่ด้วย ggplot2 ----
p.moran <- ggplot(th_map) +
  geom_sf(aes(fill = index), linewidth = 0.2, color = "grey40") +
scale_fill_manual(
  values = c(
    "High-High" = "#f4a3a3",  # แดงพาสเทล (hotspot นุ่ม)
    "High-Low"  = "#ffd37f",  # ส้มเหลืองพาสเทล
    "Low-High"  = "#a6dba0",  # เขียวมิ้นต์พาสเทล
    "Low-Low"   = "#9ecae1",  # ฟ้าพาสเทล
    "Not Significant" = "#fdfdfdff" # เทาอ่อนกลางๆ
  ),
  na.value = "white",  # สีสำหรับค่า NA
  drop = FALSE,
  name = "Local Moran's I Cluster"
) +
  coord_sf() +
  labs(
    title = "Moran Quadrant by Province",
    subtitle = "High-High / High-Low / Low-High / Low-Low",
    caption = "แหล่งขอบเขตจังหวัด: OpenGISData-Thailand"
  ) +
  theme_void(base_size = 13) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold")
  ) +
    annotation_scale(
    location = "bl",       # bottom left
    width_hint = 0.25      # ปรับความกว้าง scale bar
  ) +
  annotation_north_arrow(
    location = "bl",       # ตำแหน่งเดียวกันแต่จะเลื่อนขึ้นเล็กน้อย
    which_north = "true",
    pad_x = unit(0.15, "in"),
    pad_y = unit(0.5, "in"),
    style = north_arrow_fancy_orienteering
  )
p.moran
ggsave(
  filename = "moran_province_poster.png",  # หรือ .tiff / .pdf ก็ได้
  plot = p.moran,
  width = 12,       # หน่วยนิ้ว (inches)
  height = 16,      # ปรับตามแนวตั้ง/แนวนอนที่ต้องการ
  dpi = 600,        # ความละเอียดสูงสำหรับโปสเตอร์ (300 สำหรับทั่วไป, 600 สำหรับพิมพ์ชัด)
  bg = "white"      # ใส่พื้นหลังขาวกันพิมพ์แล้วมีโปร่งใส
)