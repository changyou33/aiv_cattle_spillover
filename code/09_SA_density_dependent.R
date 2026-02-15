
# grid level # so do not need to devide the cell size
beta_den_grid <- 2.94e-7
beta_den_lowCI_grid <- 4.89e-8
beta_den_highCI_grid <- 9.08e-7
 
source("code/14_function.r")  
source("code/03_required_pkg.r")

DK_outline <- read_sf("data/location/YF/Shapefiles/DK_shapefile/DK_outline.shp")
mutswa <- load_raster("mutswa", resolution = "9km")
DK_outline<- st_transform(DK_outline, crs(mutswa))
# default scenario best fit beta, and prev from bird flu radar
prev1 <- 0.21 # during outbreak in DK
prev2 <- 0.01 # when no outbreak were found in DK
relprev <- 1 

beta_den_grid* prev1 
beta_den_lowCI_grid * prev1


merged_allyears_dairy <- readRDS("results/merged_allyears_dairyv2.rds") 
merged_allyears_dairy <- merged_allyears_dairy %>%
  rename(week = ISO_WEEK)  
merged_allyears_dairy$week <- as.numeric(merged_allyears_dairy$week) 
left_join(merged_allyears_dairy, birds_ra, by = c("cattle_cellid", "week")) -> dairy_bird_ra_allyears

cal_exp_case_den(dairy_bird_ra_allyears, beta_den_grid, prev1, prev2,1) -> dairy_bird_ra_allyears_den
cal_exp_case_den(dairy_bird_ra_allyears, beta_den_lowCI_grid, prev1, prev2, 1) -> dairy_bird_ra_allyears_den_CIlow
cal_exp_case_den(dairy_bird_ra_allyears, beta_den_highCI_grid, prev1, prev2, 1) -> dairy_bird_ra_allyears_den_CIhigh

beta <- 9.16e-6/(prev1*relprev) #2.08e-5  #5.07e-5# 1.96e-5  #5.07e-5 # 4.87e-6 #,1.96e-5 #
beta_lowCI <- 1.53e-6/(prev1*relprev) #7.04e-6 #5.20e-6
beta_highCI <- 2.84e-5/(prev1*relprev)  #1.30e-4 #5.41e-5

cal_exp_case(dairy_bird_ra_allyears, beta, prev1, prev2) -> dairy_bird_ra_allyears
cal_exp_case(dairy_bird_ra_allyears, beta_lowCI, prev1, prev2) -> dairy_bird_ra_allyears_CIlow
cal_exp_case(dairy_bird_ra_allyears, beta_highCI, prev1, prev2) -> dairy_bird_ra_allyears_CIhigh

summary(dairy_bird_ra_allyears_den)

cal_case_per_year(dairy_bird_ra_allyears_den)/cal_case_per_year(dairy_bird_ra_allyears)
cal_case_per_year(dairy_bird_ra_allyears_den_CIlow)/cal_case_per_year(dairy_bird_ra_allyears_CIlow)
cal_case_per_year(dairy_bird_ra_allyears_den_CIhigh)/cal_case_per_year(dairy_bird_ra_allyears_CIhigh)

color_breaks_den <- c(0, 0.01, 0.02, 0.03, 0.04, 0.06, Inf)
color_labels_den <- c("0-0.01", "0.01 - 0.02", "0.02-0.03", #"0.0001-0.0002",
                  "0.03-0.04", "0.04-0.06", ">0.06")
cut_with_defaults_den <- function(x) {
  cut(x, breaks = color_breaks_den, labels = color_labels_den, include.lowest = TRUE, right = FALSE)
}
# Bin the values into the defined categories

cal_bin_den <- function(cattle_bird_ra_allyears) {
    cattle_bird_ra_allyears %>% mutate(
    Expect_binned_0.045 = cut_with_defaults_den(Expect_cases_0.045),
    Expect_binned_0.03 = cut_with_defaults_den(Expect_cases_0.03),
    Expect_binned_0.015 = cut_with_defaults_den(Expect_cases_0.015),
    Expect_binned_0.065 = cut_with_defaults_den(Expect_cases_0.065)
  ) -> cattle_bird_ra_allyears 
  return(cattle_bird_ra_allyears)
}

dairy_bird_ra_allyears_den %>% 
   filter(YEAR == 2024) %>% 
   group_by(cattle_cellid) %>% 
   summarise(Expect_cases_0.015 = sum(Expect_cases_0.015), 
             Expect_cases_0.03 = sum(Expect_cases_0.03), 
             Expect_cases_0.045 = sum(Expect_cases_0.045), 
             Expect_cases_0.065 = sum(Expect_cases_0.065)) %>%
  cal_bin_den() -> dairy_2024_den

View(dairy_2024_den)

dairy_2024_den$Expected_0045_class <- cut(
     dairy_2024_den$Expect_cases_0.045,
     breaks = quantile(dairy_2024_den$Expect_cases_0.045, prob = seq(0, 1, 0.25), na.rm = TRUE), 
     include.lowest = TRUE,
     lables = c("Q1", "Q2", "Q3", "Q4")
)

palette <- RColorBrewer::brewer.pal(4, "YlOrRd")
dairy_2024_den %>% 
 ggplot() + 
  geom_sf(aes(fill = Expected_0045_class), color = NA) + # Fill color based on value
  scale_fill_manual(
    values = palette,
    name = "Expected cases (Quartiles)",
    labels = c("Q1", "Q2", "Q3", "Q4"),
    guide = guide_legend(reverse = TRUE)
  ) +
  theme_void()+
  geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) -> risk_map_quartile_den



## frequency map 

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
color_breaks <- c(0,0.008, 0.01, 0.015, 0.02, Inf)
color_labels <- c("0-0.0008", 
                  "0.0008-0.001", "0.001-0.015", "0.015 - 0.02", ">0.02")
cut_with_defaults <- function(x) {
  cut(x, breaks = color_breaks, labels = color_labels, include.lowest = TRUE, right = FALSE)
}

dairy_bird_ra_allyears %>% 
   filter(YEAR == 2024) %>% 
   group_by(cattle_cellid) %>% 
   summarise(Expect_cases_0.015 = sum(Expect_cases_0.015), 
             Expect_cases_0.03 = sum(Expect_cases_0.03), 
             Expect_cases_0.045 = sum(Expect_cases_0.045), 
             Expect_cases_0.065 = sum(Expect_cases_0.065)) %>% 
  cal_bin() -> dairy_2024


palette2 <- RColorBrewer::brewer.pal(4, "YlOrRd")


dairy_2024$Expected_0045_class <- cut(
     dairy_2024$Expect_cases_0.045,
     breaks = quantile(dairy_2024$Expect_cases_0.045, prob = seq(0, 1, 0.25), na.rm = TRUE), 
     include.lowest = TRUE,
     lables = c("Q1", "Q2", "Q3", "Q4")
)

dairy_2024 %>%
 ggplot() + 
  geom_sf(aes(fill = Expected_0045_class), color = NA) + # Fill color based on value
   scale_fill_manual(
    values = palette2,
    name = "Expected cases (Quartiles)",
    labels = c("Q1", "Q2", "Q3", "Q4"),
    guide = guide_legend(reverse = TRUE)
  ) +
  theme_void()+
  geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) -> risk_map_quartile_fre

str(dairy_2024_den$Expected_0045_class)

# Assuming df has both classifications
dairy_2024$diff_q <-  as.integer(dairy_2024$Expected_0045_class) -as.integer(dairy_2024_den$Expected_0045_class) 
ggplot(dairy_2024) +
  geom_sf(aes(fill = diff_q), color = NA) +
  scale_fill_gradient2(
    low = "blue", mid = "white", high = "red",
    midpoint = 0,
    name = "Quartile difference"
  ) +
  theme_void()+
  geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) -> p3

summary(dairy_2024$diff_q)
cor.test(dairy_2024$Expected_0045_class, dairy_2024_den$Expected_0045_class)
tbl <- table(dairy_2024$Expected_0045_class, dairy_2024_den$Expected_0045_class)
chisq.test(tbl)

library(ggpubr)
ggarrange(
  ggarrange(risk_map_quartile_fre, risk_map_quartile_den,
            ncol = 2, common.legend = TRUE, legend = "bottom", labels = c("A", "B")),
  p3,
  ncol = 1, widths = c(2, 1), common.legend = TRUE, legend = "bottom", labels = c("", "C")) -> Figure4


ggsave(Figure4, 
    file = "figures/Figure4.png",
    units = "cm", dpi= 300,
    width = 20, height = 20)

