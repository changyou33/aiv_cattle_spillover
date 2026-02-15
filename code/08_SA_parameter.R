# run code 06
# conduct sensitivity anaysis for RelPrev and threshold probability 


RelPrev <- c(0.5, 0.75, 1, 1.25, 1.5) 

ThresholdProb <- c(0.015, 0.030, 0.045, 0.060)

# Example data
df <- expand.grid(
  Threshold = c(0.015, 0.03, 0.045, 0.06),
  RelPrev = c(0.5, 0.75, 1, 1.25, 1.5)
) %>%
  mutate(
    MedianCases = 0,
    LowerCI = 0,
    UpperCI = 0)

## calcualte the expected cases for each parameter
prev1 <- 0.21 # during outbreak in DK
prev2 <- 0.01 # when no outbreak were found in DK
relprev <- 0.1
# DK relative to US

beta <- 9.16e-6/(prev1/relprev) #2.08e-5  #5.07e-5# 1.96e-5  #5.07e-5 # 4.87e-6 #,1.96e-5
beta_lowCI <- 1.53e-6/(prev1/relprev) #7.04e-6 #5.20e-6
beta_highCI <- 2.84e-5/(prev1/relprev) #1.30e-4 #5.41e-5

cal_exp_case(dairy_bird_ra_allyears, beta, prev1, prev2) -> dairy_bird_ra_allyears
cal_exp_case(dairy_bird_ra_allyears, beta_lowCI, prev1, prev2) -> dairy_bird_ra_allyears_CIlow
cal_exp_case(dairy_bird_ra_allyears, beta_highCI, prev1, prev2) -> dairy_bird_ra_allyears_CIhigh

# rel = 1
df[df$RelPrev == 1,]$MedianCases <- cal_case_per_year(dairy_bird_ra_allyears)[2, -1] %>%t()
df[df$RelPrev == 1,]$LowerCI <- cal_case_per_year(dairy_bird_ra_allyears_CIlow)[2, -1] %>%t() 
df[df$RelPrev == 1,]$UpperCI <- cal_case_per_year(dairy_bird_ra_allyears_CIhigh)[2, -1] %>%t() 
 
# change rel to 0.5 
df[df$RelPrev == 0.5,]$MedianCases <- cal_case_per_year(dairy_bird_ra_allyears)[2, -1] %>%t()
df[df$RelPrev == 0.5,]$LowerCI <- cal_case_per_year(dairy_bird_ra_allyears_CIlow)[2, -1] %>%t() 
df[df$RelPrev == 0.5,]$UpperCI <- cal_case_per_year(dairy_bird_ra_allyears_CIhigh)[2, -1] %>%t() 
 
# change rel to 0.75 
df[df$RelPrev == 0.75,]$MedianCases <- cal_case_per_year(dairy_bird_ra_allyears)[2, -1] %>%t()
df[df$RelPrev == 0.75,]$LowerCI <- cal_case_per_year(dairy_bird_ra_allyears_CIlow)[2, -1] %>%t() 
df[df$RelPrev == 0.75,]$UpperCI <- cal_case_per_year(dairy_bird_ra_allyears_CIhigh)[2, -1] %>%t() 
 
# change rel to 1.25
df[df$RelPrev == 1.25,]$MedianCases <- cal_case_per_year(dairy_bird_ra_allyears)[2, -1] %>%t()
df[df$RelPrev == 1.25,]$LowerCI <- cal_case_per_year(dairy_bird_ra_allyears_CIlow)[2, -1] %>%t() 
df[df$RelPrev == 1.25,]$UpperCI <- cal_case_per_year(dairy_bird_ra_allyears_CIhigh)[2, -1] %>%t()  

# change rel to 1.5
df[df$RelPrev == 1.5,]$MedianCases <- cal_case_per_year(dairy_bird_ra_allyears)[2, -1] %>%t()
df[df$RelPrev == 1.5,]$LowerCI <- cal_case_per_year(dairy_bird_ra_allyears_CIlow)[2, -1] %>%t() 
df[df$RelPrev == 1.5,]$UpperCI <- cal_case_per_year(dairy_bird_ra_allyears_CIhigh)[2, -1] %>%t()  


# Convert Value to factor for proper ordering
df <- df %>%
  mutate(Threshold = factor(Threshold, levels = unique(Threshold)),
         RelPrev = factor(RelPrev, levels = unique(RelPrev)))
write.csv(df, file = "results/expected_cases_SA.csv")
df <- read.csv("results/expected_cases_SA.csv") 

# Tornado plot
ggplot(df, aes(y = RelPrev, x = MedianCases, color = Threshold)) +
  # Thick CI bars
  geom_linerange(
    aes(xmin = LowerCI, xmax = UpperCI),
    size = 3, alpha = 0.4, position = position_dodge(width = 0.5)) +
  # Median dots
  geom_point(
    position = position_dodge(width = 0.5),
    size = 3, show.legend = TRUE) +
  labs(
    x = "Expected total cases in 2024",
    y = "Scaling parameter (r)",
    color = "Threshold probability") +
  theme_bw() +
  #scale_x_continuous(expand = c(0, 0.5), limits = c(0, NA)) + 
  theme(
    legend.position = "right") -> tornado_expect_cases


# df for the number of cells in high risk areas

dairy_bird_ra_allyears %>% st_drop_geometry() %>%
   filter(YEAR ==2024) %>% filter(!cattle_cellid == 756) %>%
   group_by(week, YEAR) %>% 
   summarise(Expect_cases_0.015 = sum(Expect_cases_0.015),
             Expect_cases_0.03 = sum(Expect_cases_0.03),
             Expect_cases_0.045 = sum(Expect_cases_0.045),
             Expect_cases_0.065 = sum(Expect_cases_0.065)
             ) -> peaks
    
    peaks %>% ggplot() + 
   geom_line(aes(x = week, y = Expect_cases_0.015, col = "0.015")) +
   geom_line(aes(x = week, y = Expect_cases_0.03, col = "0.030")) +
   geom_line(aes(x = week, y = Expect_cases_0.045), size = 1.2) +
   geom_line(aes(x = week, y = Expect_cases_0.065, col = "0.065"))

    which(peaks$Expect_cases_0.015 >= quantile(peaks$Expect_cases_0.015, prob = 0.75)) 
    which(peaks$Expect_cases_0.03 >= quantile(peaks$Expect_cases_0.03, prob = 0.75)) 
    which(peaks$Expect_cases_0.045 >= quantile(peaks$Expect_cases_0.045, prob = 0.75)) 
    which(peaks$Expect_cases_0.065 >= quantile(peaks$Expect_cases_0.065, prob = 0.75)) 

# change different relprev and run

peak_weeks <- expand.grid(
  Threshold = c(0.015, 0.03, 0.045, 0.06),
  RelPrev = c(0.5, 0.75, 1, 1.25, 1.5)
) %>%
  mutate(Weeks = 0)
relpre <- 1.5
 for(tb in ThresholdProb) { 
     peak_weeks[peak_weeks$RelPrev ==relpre,]$Weeks[1] <- list(which(peaks$Expect_cases_0.015 >= quantile(peaks$Expect_cases_0.015, prob = 0.75))) 
     peak_weeks[peak_weeks$RelPrev ==relpre,]$Weeks[2] <- list(which(peaks$Expect_cases_0.03 >= quantile(peaks$Expect_cases_0.03, prob = 0.75))) 
     peak_weeks[peak_weeks$RelPrev ==relpre,]$Weeks[3] <- list(which(peaks$Expect_cases_0.045 >= quantile(peaks$Expect_cases_0.045, prob = 0.75))) 
     peak_weeks[peak_weeks$RelPrev ==relpre,]$Weeks[4] <- list(which(peaks$Expect_cases_0.065 >= quantile(peaks$Expect_cases_0.065, prob = 0.75))) 
 }

peak_week_long <- peak_weeks %>%
  unnest(cols = c(Weeks)) %>%      # expand each list into rows
  rename(Week = Weeks)

write.csv(peak_week_long, file = "results/peak_week_long.csv")
peak_week_long <- read.csv("results/peak_week_long.csv")
ggplot(peak_week_long, aes(y = factor(RelPrev, levels = unique(RelPrev)),
               x = Week, fill = factor(Threshold))) +
  geom_tile(alpha = 0.4, height = 0.8, position = position_dodge(width = 0.5)) +
  labs(x = "High-risk weeks (week number)", y = "Scaling parameter (r)", fill = "Threshold Probability") +
  theme_bw() +
  theme(panel.grid = element_blank()) -> temporal_high_risk


library(ggpubr)
ggarrange(tornado_expect_cases, temporal_high_risk, labels = c("A", "B"), 
common.legend = TRUE, legend = "bottom") -> Fig_SA

ggsave(plot = Fig_SA,
       filename = "figures/Fig_SA.png", units = "cm", dpi= 300, width = 18, height = 10) 


df
## calcualte the spatial variation 
dairy_bird_ra_allyears %>% #filter(cattle > 100) %>%
filter(YEAR ==2024) %>%  
    filter(!is.na(bird_ra)) %>% 
   group_by(cattle_cellid) %>% 
   summarise(Expect_cases_0.015 = sum(Expect_cases_0.015),
             Expect_cases_0.03 = sum(Expect_cases_0.03), 
             Expect_cases_0.045 = sum(Expect_cases_0.045), 
             Expect_cases_0.065 = sum(Expect_cases_0.065)) %>% filter(!cattle_cellid == 756) %>%
   ungroup() %>%
   mutate(highrisk_0.015 = ifelse((Expect_cases_0.015 > quantile(Expect_cases_0.015, prob = 0.75)), 1, 0)) %>%  
   mutate(highrisk_0.03 = ifelse((Expect_cases_0.03 > quantile(Expect_cases_0.03, prob = 0.75)), 1, 0)) %>%  
   mutate(highrisk_0.045 = ifelse((Expect_cases_0.045 > quantile(Expect_cases_0.045, prob = 0.75)), 1, 0)) %>%  
   mutate(highrisk_0.065 = ifelse((Expect_cases_0.065 > quantile(Expect_cases_0.065, prob = 0.75)), 1, 0)) %>% 
   mutate(score = highrisk_0.015 + highrisk_0.03 + highrisk_0.045 + highrisk_0.065) -> spatial_high_risk


spatial_high_risk$score <- 
     spatial_high_risk_0.5$score + spatial_high_risk_0.75$score + spatial_high_risk_1$score + spatial_high_risk_1.25$score + spatial_high_risk$score

write.csv(spatial_high_risk, file = "results/spatial_high_risk.csv")

spatial_high_risk <- read.csv("results/spatial_high_risk.csv") 

library(data.table)
spatial_high_risk <- fread("results/spatial_high_risk.csv", fill = TRUE)


library(ggplot2)
   ggplot(spatial_high_risk) + 
   geom_sf(aes(fill = score/20)) +
   scale_fill_distiller(palette = "YlOrRd", direction = 1) +
   theme_void() +
   labs(fill = "% classfied high risk") -> SA_spatial_high_risk


ggsave(plot = SA_spatial_high_risk,
       filename = "figures/SA_spatial_high_risk.png", units = "cm", dpi= 300, width = 12, height = 10) 


mapview(dairy_bird_ra_allyears,
  zcol = "bird_ra",                 # column to color by
  col.regions = viridis::viridis(100),  # color palette
  alpha = 0.7,
  legend = TRUE,
  layer.name = "Wild bird abundance"
)
dairy_bird_ra_allyears %>% filter(cattle_cellid %in% c(410, 411)) %>% View()

df%>% filter(Threshold == 0.045)%>% 
      mutate(RelPrev= as.numeric(RelPrev)) -> lm_data

lm <- lm(lm_data$MedianCases~ lm_data$RelPrev, data = lm_data)
summary(lm)
