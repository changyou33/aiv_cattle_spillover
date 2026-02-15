# code to estimate parameter
# extract cattle data from US
# extract spillover case location
# construct data for GLM estimating transmission rate parameter

load("data/ebird/arizonal_total.Rda")
load("data/ebird/nevada_total.Rda")
cattle <- rast("data/cattle/5_ct_2015_Da.tif")

# Load mutswa raster (global)
mutswa <- load_raster("mutswa", resolution = "9km")

# step 1. resample cattle raster to match ebird
cattle_proj <- project(cattle, crs(mutswa))

cattle_resampled <- resample(cattle_proj, mutswa, method = "bilinear")

arizona_cattle <-
    extract(cattle_resampled, arizona_boundary,
            weights = TRUE, cells = TRUE, xy = TRUE)

nevada_cattle <-
    extract(cattle_resampled, nevada_boundary,
        weights = TRUE, cells = TRUE, xy = TRUE)

n_cell_az <- nrow(arizona_total[[1]])
n_cell_nv <- nrow(nevada_total[[1]])

arizona_total <-
    bind_rows(arizona_total) %>%
    mutate(week = c(rep(1, n_cell_az), rep(2, n_cell_az),
                    rep(3, n_cell_az), rep(4, n_cell_az),
                    rep(5, n_cell_az), rep(6, n_cell_az),
                    rep(7, n_cell_az), rep(8, n_cell_az)))

nevada_total <- 
    bind_rows(nevada_total) %>% 
    mutate(week = c(rep(1, n_cell_nv), rep(2, n_cell_nv),
                    rep(3, n_cell_nv), rep(4, n_cell_nv),
                    rep(5, n_cell_nv), rep(6, n_cell_nv),
                    rep(7, n_cell_nv), rep(8, n_cell_nv)))

nevada_tp2$'2021-01-25'

# find the location of spillover of arizon case
# extract from WOAH data 
WOAH <- read_excel("data/WOAH/infur_20250505.xlsx", sheet = "infur_20250505")

WOAH %>% filter(country %in% "United States of America") %>%
         filter(disease_eng %in% "Influenza A viruses of high pathogenicity (Inf. with) (non-poultry including wild birds) (2017-)") %>% 
         #select(Species) %>% pull()%>% unique()
         filter(Species %in% "Bovine") %>%
         filter(level1_name %in% "Nevada") %>%
         filter(Location_name %in% "Churchill County") %>%
         arrange(Outbreak_start_date) %>%
         head(1) %>% select(Longitude, Latitude) -> nevada_spillover


WOAH %>% filter(country %in% "United States of America") %>% 
         filter(disease_eng %in% "Influenza A viruses of high pathogenicity (Inf. with) (non-poultry including wild birds) (2017-)") %>% 
         #select(Species) %>% pull()%>% unique()
         filter(Species %in% "Bovine") %>%
         filter(level1_name %in% "Arizona") %>%
         select(Longitude, Latitude) -> arizona_spillover


sf_az_spillover <- st_as_sf(arizona_spillover, 
    coords = c("Longitude", "Latitude"), crs = 4326)

sf_nv_spillover <- st_as_sf(nevada_spillover, 
    coords = c("Longitude", "Latitude"), crs = 4326)


spillover_projected <- st_transform(sf_az_spillover, crs = st_crs(mutswa))
nv_spillover_proj <- st_transform(sf_nv_spillover, crs = st_crs(mutswa))

az_coord <- st_coordinates(spillover_projected)
nv_coord <- st_coordinates(nv_spillover_proj)


arizona_total %>% mutate(dist = sqrt((x - az_coord[1])^2 + (y - az_coord[2])^2)) -> arizona_total
nevada_total %>% mutate(dist = sqrt((x - nv_coord[1])^2 + (y - nv_coord[2])^2)) -> nevada_total

# find the cell that spillover occur
which.min(arizona_total$dist) -> az_spillover_cell
#arizona_total[az_spillover_cell,]$dist
which.min(nevada_total$dist) -> nv_spillover_cell
#nevada_total[nv_spillover_cell,]$dist


# week 4 has the outbreak in arizona
arizona_total$c <- 0
arizona_total$c[2163 + n_cell_az*3] <- 1
arizona_total[2163 + n_cell_az*3, ] 


arizona_total %>% mutate(cattle = rep(arizona_cattle$'5_Ct_2015_Da', 8)) -> arizona_glm
arizona_glm %>% mutate(cattle = round(cattle, 0)) -> arizona_glm
arizona_glm %>% mutate(cattle = ifelse(is.na(cattle), 1, cattle)) -> arizona_glm
arizona_glm %>% mutate(offset = log(abundance * 1 / cattle)) -> arizona_glm # 0.23
arizona_glm %>% mutate(offset_den = log(abundance * 1)) -> arizona_glm  # 0.23 
arizona_glm %>% filter(cattle > 0, abundance > 0) -> arizona_glm1



glm <- glm(cbind(c, cattle - c) ~ offset(log(abundance * 0.23/cattle)),
       family = binomial(link = cloglog), data = arizona_glm1)

glm <- glm(cbind(c, cattle - c) ~ 1,
       family = binomial(link = cloglog), offset = offset, data = arizona_glm1)

summary(glm)
exp(glm$coefficients)
exp(confint(glm))


glm_density <- glm(cbind(c,cattle-c) ~ offset(log(abundance * 0.23)), family = binomial(link = cloglog), data = arizona_glm1)
summary(glm_density)
exp(glm_density$coefficients)
exp(confint(glm_density))


### GLM anaysis for nv

which.min(nevada_total$dist) -> nv_spillover_cell
nevada_total$c <- 0
nevada_total$c[nv_spillover_cell + n_cell_nv*3] <- 1

nevada_total %>% mutate(cattle = rep(nevada_cattle$'5_Ct_2015_Da', 8)) -> nevada_glm
nevada_glm %>% mutate(cattle = round(cattle, 0)) -> nevada_glm
nevada_glm %>% mutate(cattle = ifelse(is.na(cattle), 1, cattle)) -> nevada_glm
nevada_glm %>% mutate(offset = log(abundance * 1 / cattle)) -> nevada_glm  # 0.21
nevada_glm %>% mutate(offset_den = log(abundance * 1)) -> nevada_glm   # 0.21

nevada_glm %>% filter(cattle > 0, abundance > 0) -> nevada_glm1


glm <- glm(cbind(c, cattle - c) ~ offset(log(abundance * 0.021/cattle)),
       family = binomial(link = cloglog), data = nevada_glm1)
summary(glm)
exp(glm$coefficients)
exp(confint(glm))


glm_density <- glm(cbind(c,cattle-c) ~ offset(log(abundance * 0.025)), family = binomial(link = cloglog), data = nevada_glm1)
summary(glm_density)
exp(glm_density$coefficients)
exp(confint(glm_density))
## try to plot the ebird grid and the spillover event

## combine two states
glm_grid <- rbind(nevada_glm1, arizona_glm1)

glm_total <- glm(cbind(c, cattle - c) ~ 1,
       family = binomial(link = cloglog), offset = offset, data = glm_grid)

glm_total_den <- glm(cbind(c, cattle - c) ~ 1,
       family = binomial(link = cloglog), offset = offset_den, data = glm_grid)

summary(glm_total)
exp(glm_total$coefficients)
exp(confint(glm_total))

summary(glm_total_den)
exp(glm_total_den$coefficients)
exp(confint(glm_total_den))

