# code to extrapolate spillover risk to denmark
# merge the P(introduction) with the cattle density 

source("code/01_required_pkg.R")
Pintro <- read_excel("data/bird radar/HPAI_model_data.xlsx", sheet = 3)
DK_outline <- read_sf("data/location/DK_shapefile/DK_outline.shp")

Pintro %>% 
   filter(NUTS_0_REGION %in% c("Danmark,Sverige",
         "Danmark", "Deutschland,Danmark")) -> Pintro_dk

extract_year <- function(data, year) {
   data %>% 
      filter(YEAR == year) %>%
      filter(NUTS_0_REGION %in% c("Danmark,Sverige","Danmark", "Deutschland,Danmark")) %>% 
      dplyr::select(-YEAR, -NUTS_0_REGION) -> result

  return(result)
}

Pintro_dk %>%
 mutate(week = as.numeric(ISO_WEEK),
         PINTRO = as.numeric(PINTRO)) %>%
  group_by(week,YEAR) %>%
  summarise(P = mean(PINTRO)) %>%
  mutate(YEAR = factor(YEAR, levels = c(2023, 2024, 2025))) %>%
  ungroup() %>% 
  ggplot() +
  geom_line(aes(x = week, y = P, group = 1)) +
 labs(x = "Week", y = "P_intro wild birds") +
  facet_wrap(~YEAR) +
  theme_bw() -> P_intro_wildbirds_temporal

# ggsave(plot = P_intro_wildbirds_temporal,
#     filename = "figures/wildbirds_Pintro_temporal.png", units = "cm", dpi= 300, 
#     width = 15, height = 7) 
  
# Define the function
plot_pintro <- function(data, year) {
  data %>%
    mutate(week = as.numeric(ISO_WEEK),
         PINTRO = as.numeric(PINTRO),
         # Convert week number to a date (assume Monday as start of the week)
         date = ISOdate(year, 1, 1) + weeks(week - 1),
         month = month(date, label = TRUE)) %>%
  group_by(month) %>%
  summarise(P = sum(PINTRO)) %>% 
  ungroup() %>% 
  ggplot() +
  geom_line(aes(x = month, y = P, group = 1)) +
  theme_bw() + 
  labs(x = "Month", y = "P_intro")
}
# Example usage for different years
# plot_pintro(Pintro_dk2023, 2023)
# plot_pintro(Pintro_dk2024, 2024)
# plot_pintro(Pintro_dk2025, 2025)

denmark_cells <- read_sf("data/location/ETRS/denmark_cells.shp")
denmark_cells %>% mutate(CELL50 = (noforgn - 3450000)/50000 * 155  + (eoforgn - 4150000)/50000 + 8613) -> denmark_cells

denmark_cells %>% filter(CELL50 %in% Pintro_dk$CELL50) %>%
     dplyr::select(CELL50) -> denmark_cells

## load the cattle density
dk_cattle <- read.csv("results/dk_cattle.csv")
dk_dairy <- readRDS("results/dk_dairy.rds")

          
dk_dairy %>% filter(!is.na(cattle)) -> dk_dairy
#dk_dairy <- dk_dairy %>% filter(cattle > 10)

sum(dk_dairy$cattle)
dk_dairy <- dk_dairy[,-c(3,4)] # remove the birds RA and the weight

head(dk_dairy)
dim(dk_dairy) # 652

bbwduc <- load_raster("bbwduc", resolution = "9km") # get the crs
dk_dairy %>% mutate(x = as.numeric(x), y = as.numeric(y)) %>% 
    st_as_sf(coords = c("x", "y"), crs = st_crs(bbwduc)) -> dk_dairy
st_crs(dk_dairy) == st_crs(bbwduc)

sum(dk_dairy$cattle)

dk_dairy[1,]
dk_dairy_noxy <- dk_dairy[, -c(4, 5)]
denmark_cells <- st_transform(denmark_cells, st_crs(dk_cattle))
denmark_cells_dairy <- st_transform(denmark_cells, st_crs(dk_dairy))

dk_dairy <- st_join(dk_dairy, denmark_cells_dairy, left = TRUE, join = st_nearest_feature)

View(dk_dairy)
mapview(dk_dairy)

unique(dk_dairy$cattle_cellid)
# Pintro_dk2024$CELL50 <- as.numeric(Pintro_dk2024$CELL50)
# dk_cattle %>%
#   left_join(Pintro_dk2024, by = "CELL50", relationship = "many-to-many") -> merged

# dk_dairy %>% 
#    left_join(Pintro_dk2024, by = "CELL50", relationship = "many-to-many") -> merged_dairy

# colnames(merged)[4] <- "week"
# colnames(merged_dairy)[8]<- "week"
# head(merged)
# dim(merged)
## try multiple years
Pintro_dk$CELL50 <- as.numeric(Pintro_dk$CELL50)
dk_dairy %>% left_join(Pintro_dk, by = "CELL50", 
             relationship = "many-to-many")-> merged_allyears_dairy 
unique(merged_allyears_dairy$cattle_cellid)
head(merged_allyears_dairy)

saveRDS(merged_allyears_dairy, file = "results/merged_allyears_dairyv2.rds")
merged_allyears_dairy <- readRDS("results/merged_allyears_dairyv2.rds")


sum(merged_allyears_dairy$cattle)
str(merged_allyears_dairy)
str(Pintro_dk)
merged_allyears_dairy <- merged_allyears_dairy %>%
  rename(week = ISO_WEEK) 
head(merged_allyears_dairy)
## load the relative abundace for 12 species
## merge the bird abundance data to it 

ra54 <- read.csv(file = "results/rel_abun_54_species.csv")
ra54 %>% mutate(cattle_cellid = row_number()) -> ra54
# 918 cells 
## change bird anundance data to long table as well.
birds_ra <-
  ra54 %>%
  pivot_longer(
    cols = starts_with("X2022"),   # Select all columns that start with "X2022"
    names_to = "date",             # Temporary column to hold the date
    values_to = "bird_ra"          # Column for bird relative abundance
  ) %>%
  mutate(
    date = str_remove(date, "^X"),          # Remove the "X" prefix
    date = as.Date(date, format = "%Y.%m.%d"),  # Convert to Date format
    week = isoweek(date)                    # Extract ISO week number
  ) %>%
  dplyr::select(-date)  # Remove date column if not needed
# View the transformed data
birds_ra %>% dplyr::select(-x,-y) -> birds_ra
table(birds_ra$week)

head(birds_ra)

merged_allyears_dairy$week <- as.numeric(merged_allyears_dairy$week)
left_join(merged_allyears_dairy, birds_ra, 
         by = c("cattle_cellid", "week")) -> dairy_bird_ra_allyears

saveRDS(dairy_bird_ra_allyears, file = "results/dairy_bird_ra_allyears.rds")
dairy_bird_ra_allyears <- readRDS("results/dairy_bird_ra_allyears.rds")


View(dairy_bird_ra_allyears)

# default scenario best fit beta, and prev from bird flu radar
prev1 <- 0.21 # during outbreak in DK
prev2 <- 0.01 # when no outbreak were found in DK 
relprev <- 1

beta <- 9.16e-6/(prev1*relprev) #2.08e-5  #5.07e-5# 1.96e-5  #5.07e-5 # 4.87e-6 #,1.96e-5 #
beta_lowCI <- 1.53e-6/(prev1*relprev) #7.04e-6 #5.20e-6
beta_highCI <- 2.84e-5/(prev1*relprev)  #1.30e-4 #5.41e-5


# state level, still need to devide the cell size 9*9 km
beta_den <- 1.25e-5
beta_den_lowCI<- 3.1e-6
beta_den_highCI <- 3.20e-5

# load functions to calcualte the expected cases
source("code/07_function.r")

dim(dairy_bird_ra_allyears)

cal_exp_case(dairy_bird_ra_allyears, beta, prev1, prev2) -> dairy_bird_ra_allyears
cal_exp_case(dairy_bird_ra_allyears, beta_lowCI, prev1, prev2) -> dairy_bird_ra_allyears_CIlow
cal_exp_case(dairy_bird_ra_allyears, beta_highCI, prev1, prev2) -> dairy_bird_ra_allyears_CIhigh

View(dairy_bird_ra_allyears) 
summary(dairy_bird_ra_allyears)
#dairy_bird_ra_allyears_30 <- dairy_bird_ra_allyears%>% filter(cattle> 50)
cal_case_per_year(dairy_bird_ra_allyears)
cal_case_per_year(dairy_bird_ra_allyears_CIlow)
cal_case_per_year(dairy_bird_ra_allyears_CIhigh)


## sensivity anaysis for prev DK and prev US

cal_exp_case(beta_highCI * 0.75, prev1, prev2) %>% cal_case_per_year()
cal_exp_case(beta_highCI * 0.5, prev1, prev2) %>% cal_case_per_year()
cal_exp_case(beta_lowCI * 1.25, prev1, prev2) %>% cal_case_per_year()
cal_exp_case(beta_highCI * 1.5, prev1, prev2) %>% cal_case_per_year()

range(cattle_bird_ra_allyears$Expect_cases_0.045)
hist(cattle_bird_ra_allyears$Expect_cases_0.045, probability = TRUE)
summary(cattle_bird_ra_allyears$Expect_cases_0.045)



### plot the CI for the expected cases 
# Prepare the main dataset

expected <- dairy_bird_ra_allyears  %>%
  st_drop_geometry() %>%
  filter(YEAR > 2023) %>%
  group_by(week, YEAR) %>% 
  summarise(Expect_cases_0.045 = sum(Expect_cases_0.045), .groups = "drop") 

# Prepare CI datasets
ci_low <- dairy_bird_ra_allyears_CIlow %>%
  st_drop_geometry() %>%
  filter(YEAR > 2023) %>%
  group_by(week, YEAR) %>% 
  summarise(low = sum(Expect_cases_0.045), .groups = "drop") 

ci_high <- dairy_bird_ra_allyears_CIhigh %>%
  st_drop_geometry() %>%
  filter(YEAR > 2023) %>%
  group_by(week, YEAR) %>% 
  summarise(high = sum(Expect_cases_0.045), .groups = "drop") 

# Combine into one dataset
plot_data <- expected %>%
  left_join(ci_low, by = c("week", "YEAR")) %>%
  left_join(ci_high, by = c("week", "YEAR"))

plot_data %>% filter(Expect_cases_0.045 > 0.1) %>% filter(YEAR ==2025) %>%View()

summary(plot_data)
# Plot
ggplot(plot_data, aes(x = week)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "grey80", alpha = 0.5) +  # CI bounds
  geom_line(aes(y = Expect_cases_0.045), color = "black") +      # expected
  facet_wrap(~ YEAR, nrow = 1) +
  theme_bw() +
  theme(panel.spacing = unit(0, "lines")) +
  labs(y = "Expected spillover events", x = "Week") +
  geom_hline(yintercept = 0.1, col = "red", linetype = "dashed") +
  scale_x_continuous(expand = c(0, 0)) -> P_temporal_changes_CI 

ggsave(plot = P_temporal_changes_CI,
    filename = "figures/P_temporal_changes_CI.png", units = "cm", dpi= 300,
    width = 12, height = 7)

ggsave(plot = P_temporal_changes_CI,
    filename = "figures/Supplement_P_temporal_changes_CI_den.png", units = "cm", dpi= 300,
    width = 12, height = 7)


cattle_bird_ra_allyears %>%
    mutate(x = st_coordinates(st_centroid(geometry))[, 1],
           y = st_coordinates(st_centroid(geometry))[, 2]) -> cattle_bird_ra_allyears


## show week 1 spatial risk
week_labels <- c("1" = "W1", "6" = "W6", "10" = "W10", "14" = "W14",
                 "18" = "W18", "23" = "W23", "27" = "W27", "32" = "W32",
                 "36" = "W36", "40" = "W40", "45" = "W45", "49" = "W49")

DK_outline <- read_sf("data/location/YF/Shapefiles/DK_shapefile/DK_outline.shp")
DK_outline<- st_transform(DK_outline, crs(mutswa))

## bin the values

color_breaks <- c(0, 0.0002, 0.0004, 0.0006, 0.008, Inf)
color_labels <- c("0-0.0002", "0.0002-0.0004", "0.0004-0.0006", #"0.0001-0.0002",
                  "0.0006-0.0008",  ">0.008")
cut_with_defaults <- function(x) {
  cut(x, breaks = color_breaks, labels = color_labels, include.lowest = TRUE, right = FALSE)
}
# Bin the values into the defined categories 

cal_bin <- function(cattle_bird_ra_allyears) {
    cattle_bird_ra_allyears %>% mutate(
    Expect_binned_0.045 = cut_with_defaults(Expect_cases_0.045),
    Expect_binned_0.03 = cut_with_defaults(Expect_cases_0.03),
    Expect_binned_0.015 = cut_with_defaults(Expect_cases_0.015),
    Expect_binned_0.065 = cut_with_defaults(Expect_cases_0.065)
  ) -> cattle_bird_ra_allyears 
  return(cattle_bird_ra_allyears)
}


cal_bin(dairy_bird_ra_allyears) -> dairy_bird_ra_allyears
palette <- RColorBrewer::brewer.pal(4, "YlOrRd")

# Bin the summed values
combined_map$Expect_binned <- cut(
  combined_map$expect_sum,
  breaks = c(0, 0.001, 0.002, 0.003, 0.004, Inf),
  labels = c("0-0.001", "0.001 - 0.002", "0.002-0.003", "0.003-0.004", ">0.004"),
  include.lowest = TRUE,
  right = FALSE
)

dairy_bird_ra_allyears %>% filter(!is.na(bird_ra)) -> dairy_bird_ra_allyears
### map for the dairy cattle
dairy_bird_ra_allyears %>%
  filter(YEAR == 2024) %>%
  #filter(week == 10) %>% filter(cattle_cellid == 856) #756 only 30 cattle and lots of birds
  filter(week %in% c(1, 6, 10, 14, 18, 23, 27, 32, 36, 40, 45, 49)) %>%
  ggplot() + 
  geom_sf(aes(fill = Expect_binned_0.045), color = NA) + # Fill color based on value
  scale_fill_manual(
    values = palette,
    name = "Expected cases",
    guide = guide_legend(reverse = TRUE)
  ) +
  theme_void() +
  facet_wrap(~ week, labeller = labeller(week = week_labels), ncol = 3, nrow = 4)+ 
   geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) +
  labs(x = "", y = "", fill = "Expected cases") -> spatial_risk_expected_cases_dairy

ggsave(spatial_risk_expected_cases_dairy, file = "figures/spatial_expected_cases_dairy.png", dpi = 300, units = "cm", width = 15, height = 15)


dairy_bird_ra_allyears %>%
  filter(YEAR == 2024) %>%
  group_by(cattle_cellid) %>% 
  summarise(Expect_cases_0.015 = sum(Expect_cases_0.015),
            Expect_cases_0.03 = sum(Expect_cases_0.03),
            Expect_cases_0.045 = sum(Expect_cases_0.045),
            Expect_cases_0.065 = sum(Expect_cases_0.065)) -> dairy_bird_agre2024



  ggplot(dairy_bird_agre2024 ) + 
  geom_sf(aes(fill = Expect_binned_0.045), color =NA) + # Fill color based on value
  theme_void() +
  geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) +
  labs(x = "", y = "", fill = "Expected cases")

# sum over time
dairy_bird_ra_allyears %>%
  filter(YEAR == 2024) %>%
  #filter(week %in% c(1, 6, 10, 14, 18, 23, 27, 32, 36, 40, 45, 49)) %>%
  group_by(cattle_cellid) %>% 
  summarise(Expect_cases_0.045 = sum(Expect_cases_0.045)) %>% 
  ggplot() + 
  geom_sf(aes(fill = Expect_cases_0.045), color = NA) + # Fill color based on value
  scale_fill_distiller(palette = "YlOrRd", direction = 1) +
  theme_void() +
   geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) +
  labs(x = "", y = "", fill = "Expected cases")


# plot cattle
dairy_bird_ra_allyears %>%
  filter(YEAR == 2024) %>%
  filter(week == 1) %>% 
  ggplot() + 
  geom_sf(aes(fill = cattle), color = NA) + # Fill color based on value
  scale_fill_distiller(palette = "YlOrRd", direction = 1) +
  theme_void() +
  #facet_wrap(~ week, labeller = labeller(week = week_labels), ncol = 3, nrow = 4)+ 
   geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) +
  labs(x = "", y = "", fill = "dairy")

View(dairy_bird_ra_allyears)


color_breaks <- c(0, 20, 40, 60, 80, 100, 150, 2000)  # Customize as needed
color_labels <- c("0-20", "21-40", "41-60", "61-80", "81-100", "101-150", ">151")  # 7 labels now
palette <- RColorBrewer::brewer.pal(7, "YlOrRd")



  dairy_bird_ra_allyears %>% filter(!is.na(bird_ra)) %>%
  filter(YEAR == 2024) %>%
  #filter(week == 49) %>%
  filter(week %in% c(1, 6, 10, 14, 18, 23, 27, 32, 36, 40, 45, 49)) %>%
  mutate(bird_ra_binned = cut(bird_ra,  breaks = color_breaks,
                              labels = color_labels,
                              include.lowest = TRUE,
                              right = FALSE)) %>%
  ggplot(aes(fill = bird_ra_binned)) +
  geom_sf( color = NA) + # Fill color based on value
  #scale_fill_distiller(palette = "YlOrRd", direction = 1) +
   scale_fill_manual(
    values = palette,  # Apply the YlOrRd palette to the custom breaks
    na.value = "transparent",  # Color for NAs
    guide = guide_legend(reverse = TRUE)) +
  theme_void() +
  facet_wrap(~ week, labeller = labeller(week = week_labels), ncol = 3, nrow = 4)+ 
   geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) +
  labs(x = "", y = "", fill = "bird")
