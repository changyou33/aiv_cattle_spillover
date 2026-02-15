## use Pintro as indicator instead just the direct value
cal_exp_case <- function(cattle_bird_ra_allyears, beta, prev1, prev2) {
  cattle_bird_ra_allyears%>%
    mutate(PINTRO = as.numeric(PINTRO)) %>%
    mutate(Ind_wb0.015 = ifelse(PINTRO > 0.015, 1, 0)) %>%
    mutate(Ind_wb0.03 = ifelse(PINTRO > 0.03, 1, 0)) %>%
    mutate(Ind_wb0.045 = ifelse(PINTRO > 0.045, 1, 0)) %>%
    mutate(Ind_wb0.065 = ifelse(PINTRO > 0.065, 1, 0)) %>%
    filter(cattle > 0) %>%
    mutate(P_perc = 1- exp(- beta * bird_ra / cattle * PINTRO),
           P = cattle * P_perc,
           P_perc0.015 = ifelse(Ind_wb0.015 == 1, (1- exp(-beta * bird_ra / cattle * prev1)), (1-exp(-beta * bird_ra / cattle * prev2))),
           P_perc0.03 = ifelse(Ind_wb0.03 == 1, (1- exp(-beta * bird_ra / cattle * prev1)), (1-exp(-beta * bird_ra / cattle * prev2))),
           P_perc0.045 = ifelse(Ind_wb0.045 == 1, (1- exp(-beta * bird_ra / cattle * prev1)), (1-exp(-beta * bird_ra / cattle * prev2))),
           P_perc0.065 = ifelse(Ind_wb0.065 == 1, (1- exp(-beta * bird_ra / cattle * prev1)), (1-exp(-beta * bird_ra / cattle * prev2))),
           Expect_cases_0.015 = cattle * P_perc0.015,
           Expect_cases_0.03 = cattle * P_perc0.03,
           Expect_cases_0.045 = cattle * P_perc0.045,
           Expect_cases_0.065 = cattle * P_perc0.065) -> cattle_bird_ra_allyears
  return(cattle_bird_ra_allyears)
}

cal_exp_case_den <- function(cattle_bird_ra_allyears, beta, prev1, prev2, A) {
  cattle_bird_ra_allyears %>%
    mutate(PINTRO = as.numeric(PINTRO)) %>%
    mutate(Ind_wb0.015 = ifelse(PINTRO > 0.015, 1, 0)) %>%
    mutate(Ind_wb0.03 = ifelse(PINTRO > 0.03, 1, 0)) %>%
    mutate(Ind_wb0.045 = ifelse(PINTRO > 0.045, 1, 0)) %>%
    mutate(Ind_wb0.065 = ifelse(PINTRO > 0.065, 1, 0)) %>%
    filter(cattle > 0) %>%
    mutate(P_perc = 1- exp(- beta * bird_ra / cattle * PINTRO),
           P = cattle * P_perc,
           P_perc0.015 = ifelse(Ind_wb0.015 == 1, (1- exp(-beta * bird_ra * prev1/A)), (1-exp(-beta * bird_ra * prev2/A))),
           P_perc0.03 = ifelse(Ind_wb0.03 == 1, (1- exp(-beta * bird_ra * prev1/A)), (1-exp(-beta * bird_ra * prev2/A))),
           P_perc0.045 = ifelse(Ind_wb0.045 == 1, (1- exp(-beta * bird_ra * prev1/A)), (1-exp(-beta * bird_ra * prev2/A))),
           P_perc0.065 = ifelse(Ind_wb0.065 == 1, (1- exp(-beta * bird_ra * prev1/A)), (1-exp(-beta * bird_ra * prev2/A))),
           Expect_cases_0.015 = cattle * P_perc0.015,
           Expect_cases_0.03 = cattle * P_perc0.03,
           Expect_cases_0.045 = cattle * P_perc0.045,
           Expect_cases_0.065 = cattle * P_perc0.065) -> cattle_bird_ra_allyears
  return(cattle_bird_ra_allyears)
}

cal_case_per_year <- function(data) {  
  data %>%
  st_drop_geometry() %>%
   group_by(week, YEAR) %>%
   summarise(P1= sum(Expect_cases_0.015),
             P2 = sum(Expect_cases_0.03), 
             P3 = sum(Expect_cases_0.045),
             P4 = sum(Expect_cases_0.065),) %>%
   ungroup() %>%
   group_by(YEAR) %>% 
   summarise(P1 = sum(P1), P2 = sum(P2),
             P3 = sum(P3), P4 =sum(P4)) -> result
  return(result)
}
