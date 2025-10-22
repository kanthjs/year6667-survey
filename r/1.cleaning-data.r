# loading library
library(tidyverse)
library(readxl)
library(here)
library(sf)
library(spdep)
library(spatstat.geom)
library(spatstat.explore)
library(stringr)
library(stars)
library(raster)
library(terra)
library(ggspatial)


#data_path <- here("data", "ricepest_survey_6667ed-published.xlsx")
data_path <- here("data", "ricepest_survey_6667ed.xlsx")

survey6667 <- read_excel(path = data_path)

unkeep_var <- c("survey_date", "rice_ecosystem", "rice_stage", "rice_variety", "weed_infestration_pc",
"dominant_weed_type", "dominant_weed_species")

survey6667_keep <- survey6667 %>% dplyr::select(-all_of(unkeep_var))

# convert columns from rat_damage to orange_leaf_%
survey6667_keep_ed <- survey6667_keep %>% mutate(across(rat_damage_pc:orange_leaf_pc, as.numeric))

# ok i will work only with leaf_blast_pc
blast_epi <- survey6667_keep_ed %>% dplyr::select(province, lat, lon, leaf_blast_pc)

# showing histrogram of leaf_blast_pc
# ggplot(data = blast_epi, aes(x = leaf_blast_pc)) +
#  geom_histogram()

# change to leaf_blast_pc to to 0 or 1 if leaf_blast_pc is 0, 0 then
# less than 10 is 1, less than 30 is 2, less than 50 is 3, more than 50 is 4
blast_epi <- blast_epi %>% 
  mutate(leaf_blast_idx = cut(leaf_blast_pc, 
                                   breaks = c(-Inf, 0, 10, 30, 50, Inf), 
                                   labels = c("0", "1-10", "11-30", "31-50", ">50"), 
                                   right = TRUE, include.lowest = TRUE))

# ---- 1) ขอบเขตประเทศไทย (thai_prov) ----
# ถ้าเป็น SpatVector (จาก .rds ของ geodata) ให้แปลงเป็น sf ก่อน
thai_prov <- readRDS("data/gadm/gadm41_THA_1_pk.rds") # เปลี่ยน path ตามไฟล์ของคุณ

if (inherits(thai_prov, "PackedSpatVector")) {
  thai_prov <- terra::unwrap(thai_prov)
}

# แปลงเป็น sf
thai_prov_sf <- st_as_sf(thai_prov)

# ใช้ UTM Zone 47N เพื่อให้หน่วยเป็น "เมตร"
thai_prov_sf <- st_transform(thai_prov_sf, 32647)
thai_union <- st_union(thai_prov_sf) # รวมเป็น polygon เดียวเพื่อทำกริด/ตัดขอบ

# convert survey datafram to sf
pts <- st_as_sf(blast_epi,
                coords = c("lon","lat"),
                crs = 4326,         # ข้อมูล lat/lon ปกติอยู่ใน WGS84
                remove = FALSE) |>
       st_transform(32647) |>
       mutate(leaf_blast_pc = as.numeric(leaf_blast_pc)) |>
       filter(!is.na(leaf_blast_pc))

# กันพัง: เก็บเฉพาะจุดที่อยู่ในประเทศไทย
pts <- pts[st_within(pts, thai_union, sparse = FALSE), , drop = FALSE]
