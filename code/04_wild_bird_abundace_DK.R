# code to extract wild bird abundace in Denmark
# include all the waterfowl spieces
source("code/01_required_pkg.R")
species <- read_excel("../../../Desktop/AIV/Manuscript/Supplement table.xlsx")

species %>% filter(Include == "Yes")
## type 3 species 
sp_tp3 <- species[species$Include == "Yes" & species$availablity == 3, ]
# download data
# for (sp in sp_tp3$Species) {
#   status <- ebirdst_download_status(sp, pattern = "9km")
#   print(paste("Downloaded status for:", sp))
# }

## load these data
list <- list()
for (sp in sp_tp3$abvnames) {
  raster_data <- load_raster(sp, resolution = "9km")
  list[[sp]] <- raster_data
  print(paste("Loaded raster for:", sp))
  Sys.sleep(2)
} 
names(list)[1]
bbwduc <- list[["bbwduc"]]
DK_outline <- read_sf("data/location/DK_shapefile/DK_outline.shp")
DK_outline<- st_transform(DK_outline, crs(bbwduc))
DK_outline <- st_buffer(DK_outline, dist = 4500)


# Initialize summed_data with zeros using the first dataset

dk_mutswa <- terra::extract(mutswa, DK_outline,
      xy= TRUE, na.rm = FALSE, weights= TRUE, ID = FALSE) 

dk_bbwduc <- terra::extract(bbwduc, DK_outline,
      xy= TRUE, na.rm = FALSE, weights= TRUE, ID = FALSE)

dk_bbwduc[is.na(dk_bbwduc)] <- 0
summed_data <- dk_bbwduc[1:52]


# Loop over the rest of the datasets
# the species greater scaup look strange in one week [26]
for (i in c(2:25, 27:40)) {
  data <- list[[i]] 
  dk_data <- terra::extract(data, DK_outline,
      xy= TRUE, na.rm = FALSE, weights= TRUE, ID = FALSE)
  dk_data[is.na(dk_data)] <- 0
  dk_data <- dk_data[, c(1:52)]
  summed_data <- summed_data + dk_data
  print(paste("this is", i, "th type 3 species:", names(list)[i]))
}

# greater scaup has weried data on week 10, corrected it by averaging
  data <- list[[26]] 
  dk_data <- terra::extract(data, DK_outline,
      xy= TRUE, na.rm = FALSE, weights= TRUE, ID = FALSE)
  dk_data[is.na(dk_data)] <- 0 
  dk_data[, 10] <- (dk_data[ , 9] + dk_data[, 11])/2
  dk_data <- dk_data[, c(1:52)]
  summed_data <- summed_data + dk_data

View(summed_data)
# Add x and y columns back (columns 53 and 54) from the last dataset
#summed_data_with_location <- cbind(summed_data, datasets[[length(datasets)]][, 53:54])


## type 2 species 
sp_tp2 <- species[species$Include == "Yes" & species$availablity == 2 & species$DK == "Yes", ]

list_tp2 <- list()
for (sp in sp_tp2$abvnames) {
  # Find the files
  files <- list.files(file.path("data/ebird", sp),
                      pattern = paste0(sp, "_abundance_median_2021.*\\.tif$"),
                      full.names = TRUE)
  sp_stack <- rast(files)
  names(sp_stack) <- gsub(".*_(2021-\\d{2}-\\d{2})\\.tif$", "\\1", files)
  # Store in list
  list_tp2[[sp]] <- sp_stack
}

# type 2 does not have the same extent crs as type 1
# type 2 automatically has the 3km as the resolution

for (i in 1:length(list_tp2)) {
  data <- list_tp2[[i]] 
  data <- resample(data, bbwduc, method = "bilinear")
  crs(data) <- crs(bbwduc)
  terra::extract(data, DK_outline,
      xy= TRUE, na.rm = FALSE, weights= TRUE, ID = FALSE) -> dk_data 
  dk_data[is.na(dk_data)] <- 0
  dk_data <- dk_data[, c(1:52)]
  summed_data <- summed_data + dk_data
  print(paste("this is type 2", i, "species:", names(list_tp2)[i]))
}
View(summed_data)
View(dk_data)

# type 1 species
sp_tp1 <- species[species$Include == "Yes" & species$availablity == 1 & species$DK == "Yes", ]

process_species_data <- function(species, mutswa, DK_outline) {
  # Define seasons
  seasons <- c("breeding", "nonbreeding", "prebreeding-migration", "postbreeding-migration")
  
  # Generate file paths
  files <- paste0("data/ebird/tp1/", species, "/", species, "_abundance_seasonal_", seasons, "_mean_2021.tif")
  
  # Check which files exist
  existing_files <- files[file.exists(files)]
  existing_seasons <- seasons[file.exists(files)]
  
  # Load and process existing rasters
  rasters <- lapply(existing_files, rast)
  rasters <- lapply(rasters, function(r) {
    r <- resample(r, bbwduc, method = "bilinear") # Change resolution to 9km
    crs(r) <- crs(bbwduc)
    return(r)
  })
  
  # Extract data for DK_outline
  extracted_data <- lapply(rasters, function(r) {
    terra::extract(r, DK_outline, xy = TRUE, na.rm = FALSE, weights = TRUE, ID = FALSE)
  })
  
  names(extracted_data) <- existing_seasons
  return(extracted_data)
}


sp_tp1$abvnames 
list_tp1 <- list() 
for (sp in sp_tp1$abvnames) { 
  result <- process_species_data(sp, bbwduc, DK_outline) 
  assign(sp, result)
  message("the type 1", i,  "speices:", sp, "is read and saved")
}

# put value of each type 1 speices to summed data
dk_pifgoo <- dk_bbwduc
dk_pifgoo[, c(1:52)] <- 0
dk_pifgoo[, c(1:8)] <- pifgoo[["nonbreeding"]][,1]
dk_pifgoo[, c(9:19)] <- pifgoo[["prebreeding-migration"]][,1]
dk_pifgoo[, c(23: 28)] <- pifgoo[["breeding"]][,1] 
dk_pifgoo[, c(37: 47)] <- pifgoo[["postbreeding-migration"]][,1] 
dk_pifgoo[,c(48: 52)] <- pifgoo[["nonbreeding"]][,1] 
View(dk_pifgoo)

dk_taibeg <- dk_bbwduc
dk_taibeg[, c(1: 52)] <- 0
dk_taibeg[,c(5: 23)] <- taibeg[["prebreeding-migration"]][,1]
dk_taibeg[,c(23: 27)] <- taibeg[["breeding"]][,1]
dk_taibeg[, c(28: 50)] <- taibeg[["postbreeding-migration"]][,1]
View(dk_taibeg)

dk_compoc <- dk_bbwduc
dk_compoc[, c(1: 52)] <- 0
dk_compoc[, c(8: 18)] <- compoc[["prebreeding-migration"]][,1] 
dk_compoc[, c(19: 30)] <- compoc[["breeding"]][,1]
dk_compoc[, c(31: 46)] <- compoc[["postbreeding-migration"]][,1] 
View(dk_compoc)

dk_smew <- dk_bbwduc
dk_smew[, c(1: 52)] <- 0
dk_smew[, c(6)] <- smew[["nonbreeding"]][,1]
dk_smew[, c(10: 22)] <- smew[["prebreeding-migration"]][,1]
dk_smew[, c(31: 52)] <- smew[["postbreeding-migration"]][,1] 
View(dk_smew) 

dk_bargoo <- dk_bbwduc
dk_bargoo[, c(1: 52)] <- 0 
dk_bargoo[, c(1: 10)] <- bargoo[["nonbreeding"]][,1] 
dk_bargoo[, c(11: 19)] <- bargoo[["prebreedding-migration"]][,1] 
dk_bargoo[, c(26)] <- bargoo[["breeding"]][,1] 
dk_bargoo[, c(37: 52)] <- bargoo[["postbreeding-migration"]][,1] 
View(dk_bargoo)

dk_blksco1 <- dk_bbwduc 
dk_blksco1[, c(1: 52)] <- 0
dk_blksco1[, c(1: 9)] <- blksco1[["nonbreeding"]][,1] 
dk_blksco1[, c(28: 32)] <- blksco1[["breeding"]][,1] 
dk_blksco1[, c(47: 52)] <- blksco1[["postbreeding-migration"]][,1] 
View(dk_blksco1)

dk_rebgoo1 <- dk_bbwduc
dk_rebgoo1[, c(1: 52)] <- 0 
dk_rebgoo1[, c(1: 9)] <- rebgoo1[["nonbreeding"]][, 1]
dk_rebgoo1[, c(10: 21)] <- rebgoo1[["prebreeding-migration"]][, 1] 
dk_rebgoo1[, c(41: 52)] <- rebgoo1[["postbreeding-migration"]][,1]  
View(dk_rebgoo1)

dk_recpoc <- dk_bbwduc 
dk_recpoc[, c(1: 52)] <- 0 
dk_recpoc[, c(1: 9, 51, 52)] <- recpoc[["nonbreeding"]][,1] 
dk_recpoc[, c(10: 17)] <- recpoc[["prebreeding-migration"]][, 1] 
dk_recpoc[, c(25: 31)] <- recpoc[["breeding"]][, 1]
dk_recpoc[, c(42: 50)] <- recpoc[["postbreeding-migration"]][, 1]
View(dk_recpoc)

summed_data <- summed_data + dk_pifgoo[, c(1:52)]  + dk_taibeg[, c(1:52)] +
              dk_compoc[, c(1:52)]  + dk_smew[, c(1:52)] + 
              dk_bargoo[, c(1:52)]  + dk_blksco1[, c(1:52)] + 
              dk_rebgoo1[, c(1:52)] + dk_recpoc[, c(1:52)] 

summed_data_with_location <- cbind(summed_data, dk_bbwduc[,c(53:54)])
View(summed_data_with_location) 


write.csv(summed_data_with_location,
    file = "results/rel_abun_54_species.csv", row.names = FALSE)

summed_data_with_location <- read.csv("results/rel_abun_54_species.csv")
summed_data %>% select(9, 10, 11) %>% 
  mutate(n = row_number()) %>%
  ggplot() + 
  geom_point(aes(x = n, y = .data[["2022-03-08"]], col = "w10")) + 
  geom_point(aes(x = n, y = .data[["2022-03-01"]], col = "w9")) + 
  geom_point(aes(x = n, y = .data[["2022-03-15"]], col = "w11"))

plot(colSums(summed_data_with_location[, 1:52], na.rm = TRUE))
# temporal changes
#colSums(summed_data_with_location[, 1:52], na.rm = TRUE) %>%
colSums(summed_data[, 1:52], na.rm = TRUE) %>%
  data.frame(Week = 1:52, Sum = .) %>%
  ggplot(aes(x = Week, y = Sum)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  theme_bw() +
  labs(x = "Week", y = "Bird Abundance") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) -> birds_temporal_DK

ggsave(birds_temporal_DK, file = "figures/birds_temporal_dk.png", units = "cm", width = 15, height = 15)

sum_dataset_w1 <- summed_data_with_location[, c(5, 53, 54)] # plot it
colnames(sum_dataset_w1)[1] <- "RA"
ggplot(sum_dataset_w1, aes(x = x, y = y, fill = RA)) +
  geom_tile() +
  scale_fill_gradient(low = "yellow", high = "red", na.value = "black") +  # Custom color scale
  coord_fixed() +
  geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) +
  labs(x = "", y= "", fill = "birds") + 
  theme_void() -> birds54_relabu # week 5 

ggsave(birds54_relabu, file = "figures/birds54_w5.png", dpi = 300, units="cm", width = 15, height = 15)

# write loop to plot figures for each week.

# Create a function to generate a dataset for each month
generate_month_data <- function(summed_data, week_num, month_label) {
  # Select the week corresponding to the month
  sum_dataset <- summed_data[, c(week_num, 53, 54)]
  
  # Rename the columns for clarity
  colnames(sum_dataset)[1] <- "RA"
  
  # Add a column for the month (for faceting later)
  sum_dataset$month <- month_label
  
  # Return the modified dataset
  return(sum_dataset)
}

# Create a list of weeks corresponding to each month
months_and_weeks <- c(
  W1 = 1,  # Week 1 for Month 1
  W6 = 6,  # Week 5 for Month 2
  W10 = 10,  # Week 9 for Month 3
  W14 = 14, # Week 13 for Month 4
  W18 = 18, # Week 17 for Month 5
  W23 = 23, # Week 21 for Month 6
  W27 = 27, # Week 25 for Month 7
  W32 = 32, # Week 29 for Month 8
  W36 = 36, # Week 33 for Month 9
  W40 = 40, # Week 37 for Month 10
  W45 = 45, # Week 41 for Month 11
  W49 = 49  # Week 45 for Month 12
)

# Create a list to store all the dataframes
all_month_data <- lapply(names(months_and_weeks), function(month_label) {
  week_num <- months_and_weeks[month_label]
  generate_month_data(summed_data_with_location, week_num, month_label)
})
w10_data <- generate_month_data(summed_data_with_location, 10, "W10")
View(w10_data)
# Combine all month data into one dataframe
all_month_data_combined <- bind_rows(all_month_data) 

all_month_data_combined$month <- factor(all_month_data_combined$month, 
                                        levels = c("W1", "W6", "W10", "W14", "W18", "W23", 
                                                   "W27", "W32", "W36", "W40", "W45", "W49"))


# Define the color breaks and corresponding labels
color_breaks <- c(0, 20, 40, 60, 80, 100, 150, 2000)  # Customize as needed
color_labels <- c("0-20", "21-40", "41-60", "61-80", "81-100", "101-150", ">151")  # 7 labels now

# Create a new column with binned values based on the breaks
all_month_data_combined$RA_binned <- cut(all_month_data_combined$RA, 
                                          breaks = color_breaks, 
                                          labels = color_labels, 
                                          include.lowest = TRUE, 
                                          right = FALSE)

# Use the YlOrRed palette for discrete colors (7 colors)
palette <- RColorBrewer::brewer.pal(7, "YlOrRd")

# Plot with a discrete color scale using YlOrRed palette
all_month_data_combined %>% filter(!is.na(RA_binned)) %>%
ggplot( aes(x = x, y = y, fill = RA_binned)) +
  geom_tile() +
  scale_fill_manual(
    values = palette,  # Apply the YlOrRd palette to the custom breaks
    na.value = "transparent",  # Color for NAs
    guide = guide_legend(reverse = TRUE)) +
  theme_void() +
  coord_fixed() +
  geom_sf(data = DK_outline, inherit.aes = FALSE, color = "black", fill = NA) +
  labs(x = "", y = "", fill = "Abundance") +
  facet_wrap(~ month, ncol = 3, nrow = 4)  -> ra_54birds_permon
  # Facet by the month


ggsave(ra_54birds_permon, 
    file = "figures/ra_54birds_permon_dk.png",
    units = "cm", dpi= 300, 
    width = 18, height = 15)

