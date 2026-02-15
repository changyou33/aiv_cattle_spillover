source("code/01_required_pkg.r") 

# Cattle CHR data is not public available
load("cattle/xxx.rda")

dim(dairy_bes_2024)
## find location of these herds
giskoord %>% filter(CHRNR %in% dairy_bes_2024$CHRNR) -> location
left_join(dairy_bes_2024, location, by = "CHRNR") -> dairy_bes_2024


# --- 1. Load mutswa grid and DK outline ---
bbwduc <- load_raster("bbwduc", resolution = "9km")
DK_outline <- read_sf("data/location/DK_shapefile/DK_outline.shp") %>%
  st_transform(crs(mutswa))  # transform DK outline to mutswa CRS
DK_outline <- st_buffer(DK_outline, dist = 4500)
# Take a single layer if mutswa is a raster stack
bbwduc <- bbwduc$'2022-01-04'

# --- 2. Extract grid cell centers from mutswa inside DK ---
dk_bbwduc <- terra::extract(bbwduc, DK_outline, xy = TRUE, na.rm = FALSE, weights = TRUE, ID = FALSE) %>% 
  mutate(id = row_number(),
         x_orig = x,
         y_orig = y) %>%
  st_as_sf(coords = c("x", "y"), crs = st_crs(bbwduc)) %>%
  st_buffer(dist = 4500, endCapStyle = "SQUARE")  # 9km grid -> buffer half cell

dim(dk_bbwduc) # 918 cells. 

# --- 3. Convert cattle data to sf points in mutswa CRS ---
dk_cattle_vetmn_sf <- dairy_bes_2024 %>% 
  mutate(x = XKOOR, y = YKOOR) %>%
  select(cattle, x, y) %>%
  st_as_sf(coords = c("x", "y"), crs = st_crs(32632)) %>% 
  st_transform(crs = st_crs(bbwduc))

mapview(dk_cattle_vetmn_sf)
# --- 4. Assign cattle to grid cells ---
# This assigns each farm to the grid cell whose polygon contains it
dk_bbwduc <- dk_bbwduc %>%
  mutate(cattle_cellid = row_number())
joined <- st_join(dk_cattle_vetmn_sf, dk_bbwduc, join = st_within)

# --- 5. Summarize total cattle per grid cell ---
NC_per_grid <- joined %>%
  group_by(cattle_cellid) %>%
  summarise(cattle = sum(cattle, na.rm = TRUE)) %>%
  st_drop_geometry()  # geometry of farms, not grid

# Merge with grid polygons
dairy_dk_grid <- left_join(dk_bbwduc, NC_per_grid, by = "cattle_cellid")

head(dairy_dk_grid)
# --- 6. Visualization ---
cols <- brewer.pal(9, "YlOrRd")

# Optional: define custom breaks for better contrast at low values
breaks <- c(0, 500, 1000,1500,2000, 2500, 3000, 3500, 4000, max(dairy_dk_grid$cattle, na.rm = TRUE))
values <- scales::rescale(breaks, to = c(0, 1))

DK_outline_nobuffer <- read_sf("data/location/YF/Shapefiles/DK_shapefile/DK_outline.shp") %>%
  st_transform(crs(mutswa))  

ggplot(dairy_dk_grid[!is.na(dairy_dk_grid$cattle), ]) +
  geom_sf(aes(fill = cattle), color = NA) +
  geom_sf(data = DK_outline_nobuffer, fill = NA, color = "black", linewidth = 0.3) +
  scale_fill_gradientn(colors = cols, values = values, limits = c(0, max(dairy_dk_grid$cattle, na.rm = TRUE))) +
  labs(fill = "Dairy") +
  theme_void() -> dairy_density_dk

ggsave(dairy_density_dk, file = "figures/dairy_density.png", dpi = 300, width = 15, height = 15, units = "cm")
mapview(dairy_dk_grid, zcol = "cattle")

colnames(dairy_dk_grid)[4] <- "x" 
colnames(dairy_dk_grid)[5] <- "y" 
saveRDS(dairy_dk_grid, "results/dk_dairy.rds")

