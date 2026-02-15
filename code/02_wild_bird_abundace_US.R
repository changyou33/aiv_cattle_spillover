
# code to extract wild bird abundace in U.S. during the study period
# download ebird data, clean and extract data for U.S.


source("code/01_required_pkg.r")
# ask for the access key at https://ebird.org/st/request 
#vtbnororlcpr
set_ebirdst_access_key("your_key", overwrite = TRUE)
species <- read_excel("../../../Desktop/AIV/Manuscript/Supplement table.xlsx")
View(species)

## dowloand species data (data avaibleibity = type 3. there are 40 species)
sp_tp3 <- species[species$Include == "Yes" & species$availablity == 3, ]
for (sp in sp_tp3$Species) {
  status <- ebirdst_download_status(sp, pattern = "9km")
  print(paste("Downloaded status for:", sp))
}

## load these data
list <- list()
for (sp in sp_tp3$abvnames) {
  raster_data <- load_raster(sp, resolution = "9km")
  list[[sp]] <- raster_data
  print(paste("Loaded raster for:", sp))
  Sys.sleep(2)
}

mutswa <- load_raster("mutswa", resolution = "9km")
########################################################
## first get the abundace for two states.
texas_boundary <- ne_states(iso_a2 = "US") |>
  filter(name == "Texas")
nevada_boundary <- ne_states(iso_a2 = "US") |>
  filter(name == "Nevada")
arizona_boundary <- ne_states(iso_a2 = "US") |>
  filter(name == "Arizona")


#texas_boundary <- st_transform(texas_boundary, crs(mutswa))
#texas_weeks <- as.Date(c("2022-12-06", "2022-12-13", "2022-12-20", "2022-12-27")) 

nevada_boundary <- st_transform(nevada_boundary, crs(mutswa))
arizona_boundary <- st_transform(arizona_boundary, crs(mutswa))

#define the risk periods
#the year depends on the ebird 
# at the time of extraction, it was 2022
# current ebird might have update to 2023
nevada_weeks <- as.Date(c("2022-12-13", "2022-12-20", "2022-12-27", "2022-01-04",
                          "2022-01-11", "2022-01-18", "2022-01-25", "2022-02-01")) 
# arizona outbreak start date 2025-01-27
arizona_weeks <- as.Date(c("2022-01-04","2022-01-11", "2022-01-18", "2022-01-25",
                           "2022-02-01","2022-02-08", "2022-02-15", "2022-02-22"))


# get per week relative abundance
extract_data_grid <- function(raster, week, boundary) {
  # Subset raster for the given weeks
  selected_raster <- raster[[which(names(raster) == week)]]
  #Extract data for the boundary region
  extracted_data <- terra::extract(selected_raster, boundary,
                              weights = TRUE, cells = TRUE, xy = TRUE)
   extracted_data_permon <- sum(extracted_data, na.rm = TRUE)
  return(extracted_data)
}


# Initialize the results list to store boundary results
cal_per_state_grid <- function(list, boundary, weeks) {
  week_results <- list()

  for (week in seq_along(weeks)) {
    species_data <- list()

    for (raster_name in names(list)) {
      # Extract values per species per week as a data frame
      extracted_df <- extract_data_grid(list[[raster_name]], weeks[[week]], boundary)

      # Keep only coordinates and values
      df <- extracted_df[, c(2,4,5)]
      colnames(df)[1] <- raster_name
      species_data[[raster_name]] <- df 

    }

    # Merge all species data on x and y
    merged <- Reduce(function(x, y) merge(x, y, by = c("x", "y"), all = TRUE), species_data)

    # Sum across species (row-wise)
    merged$abundance <- rowSums(merged[ , setdiff(names(merged), c("x", "y"))], na.rm = TRUE)

    # Optionally keep only x, y, and summed abundance
    #merged <- merged[, c("x", "y", "abundance")]

    # Store result
    week_results[[as.character(weeks[week])]] <- merged
  }

  return(week_results)
}

#cal_per_state_grid(list, texas_boundary, texas_weeks) -> texas
cal_per_state_grid(list, arizona_boundary, arizona_weeks) -> arizona
cal_per_state_grid(list, nevada_boundary, nevada_weeks) -> nevada


######################################################
# load type 2 speices
sp_tp2 <- species[species$Include == "Yes" & species$availablity == 2 & species$US == "Yes", ]

nevada_2021 <- as.Date(c("2021-12-14", "2021-12-21", "2021-12-28", "2021-01-04",
                          "2021-01-11", "2021-01-18", "2021-01-25", "2021-02-01"))  

arizona_2021 <- as.Date(c("2021-01-04","2021-01-11", "2021-01-18", "2021-01-25",
                           "2021-02-01","2021-02-08", "2021-02-15", "2021-02-22"))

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


list_tp2_aligned <- list()
mutswa <- load_raster("mutswa", resolution = "9km")


for (sp in names(list_tp2)) {
 
  aligned_stack <- terra::resample(list_tp2[[sp]], mutswa, method = "bilinear")
  crs(aligned_stack) <- crs(mutswa)
  list_tp2_aligned[[sp]] <- aligned_stack
  cat("Resampled:", sp, "\n")
}

cal_per_state_grid(list_tp2_aligned, arizona_boundary, arizona_2021) -> arizona_tp2
cal_per_state_grid(list_tp2_aligned, texas_boundary, texas_2021) -> texas_tp2
cal_per_state_grid(list_tp2_aligned, nevada_boundary, nevada_2021) -> nevada_tp2


### type 3
sp_tp1 <- species[species$Include == "Yes" & species$availablity == 1 & species$US == "Yes", ] 
# no in US
str(arizona_2021)


sum_spatial_results <- function(list1, list2) {
  week_names <- names(list1)
  result <- list()

  for (wk in seq_along(names(list1))) {
    df1 <- list1[[wk]]
    df2 <- list2[[wk]]

    # Merge by x and y
    merged <- merge(df1, df2, by = c("x", "y"), suffixes = c("_1", "_2"))

    # Sum the abundance columns
    merged$abundance <- rowSums(merged[, c("abundance_1", "abundance_2")], na.rm = TRUE)

    # Optionally: drop original abundance columns
    merged <- merged[, c("x", "y", "abundance")]

    result[[wk]] <- merged
  }

  return(result)
}


arizona_total <- sum_spatial_results(arizona, arizona_tp2)
nevada_total <- sum_spatial_results(nevada, nevada_tp2) 

save(arizona_total, file= "results/arizonal_total.Rda")
save(nevada_total, file= "results/nevada_total.Rda")
