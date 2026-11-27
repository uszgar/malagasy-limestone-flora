#### README ####
# Script: 4 - Final Tweaking
# Author: Erik Uszpelkat 
# Date: 2026-11-26
# Description: Converts coordinates to DMS when needed, flags post-facto (PF) records, computes species, genus, and family endemism and protected area metrics, and splits bioclimatic subsets.

rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)
library(stringr)

#### Record Location Classification ####
points <- fread("points_madagascar.csv")

# Convert decimal coordinates to DMS and fill missing Coordinate.Display strings
decimal_to_dms <- function(decimal, is_lat = TRUE) {
  dir <- if (is_lat) ifelse(decimal >= 0, "N", "S") else ifelse(decimal >= 0, "E", "W")
  
  decimal <- abs(decimal)
  degrees <- floor(decimal)
  minutes <- floor((decimal - degrees) * 60)
  seconds <- round(((decimal - degrees) * 60 - minutes) * 60, 1)
  
  deg_fmt <- if (is_lat) "%02d" else "%03d"
  
  sec_str <- ifelse(
    seconds == round(seconds, 0),
    sprintf('%02d"', as.integer(seconds)),
    sprintf('%04.1f"', seconds)
  )
  
  paste0(
    sprintf(deg_fmt, degrees), "°",
    sprintf("%02d", minutes), "'",
    sec_str,
    dir
  )
}

points <- points |>
  mutate(
    Coordinate.Display = case_when(
      is.na(Coordinate.Display) | Coordinate.Display == "" ~
        paste0(
          decimal_to_dms(LatitudeDecimal, is_lat = TRUE),
          " ",
          decimal_to_dms(LongitudeDecimal, is_lat = FALSE)
        ),
      .default = Coordinate.Display
    )
  )

# Filter records with a valid species name
points_records <- points |> 
  filter(!Species == "")

# Flag post-facto (PF) records based on georeferencing method, coordinate format, and collection year
points_records <- points_records |>
  mutate(
    PF_method = case_when(
      Coordinate.Method %in% c(
        "google earth", "map", "not possible to assign coordinates", 
        "post facto, high", "post facto, low", "unknown") ~ "PF", 
      .default = NA
    ),
    PF_coord = case_when(
      str_detect(Coordinate.Display, "-")  ~ "PF",
      str_detect(Coordinate.Display, "°00'|'00\"")  ~ "PF",
      str_detect(Coordinate.Display, "'(\\d+\\.?\\d*)\".+?'\\1\"") ~ "PF",
      !str_detect(Coordinate.Display, '"')  ~ "PF", 
      .default = NA
      ),
    PF_year = case_when(
      Minimum.Year < 2001 ~ "PF"
    )
  )

#### Field classification ####
points_records <- points_records |>
  group_by(Binomial) |>
  mutate(
    # Endemic to Arid region
    endemic_arid = all(REGION == "Arid"),
    
    # Endemic to Limestone 
    endemic_limestone = all(LIMESTONE),
    
    # Endemic to Limestone 
    endemic_limestone_BZ = all(Buffer),
    
    ## Presence in Sectors
    # Count
    sector_count = n_distinct(Sector, na.rm = T),
    
    # List
    sector_list = Sector |>                                
      unique() |>
      sort() |>
      stringr::str_c(collapse = ", "),
    
    # Endemic to protected areas 
    endemic_protected_limestone = all(LIMESTONE & !is.na(PA_Name)),
    
    ## Presence in protected areas
    # Count
    protected_count = n_distinct(PA_Name, na.rm = T),
    
    # List
    protected_list = PA_Name |>                                
      unique() |>
      sort() |>
      stringr::str_c(collapse = ", "),
    
    # Endemic to unprotected Tsingy
    endemic_unprotected_limestone = all(LIMESTONE & is.na(PA_Name))
  ) |>
  ungroup() |> 
  group_by(Genus) |>
  mutate(
    # Endemic to Limestone 
    gen_endemic_limestone = all(LIMESTONE),
    
    # Endemic to Limestone 
    gen_endemic_limestone_BZ = all(Buffer)) |>
  ungroup() |> 
  group_by(FamilyName) |>
  mutate(
    # Endemic to Limestone 
    fam_endemic_limestone = all(LIMESTONE),
    
    # Endemic to Limestone 
    fam_endemic_limestone_BZ = all(Buffer)) |>
  ungroup()

write.csv(points_records, "points_records.csv", row.names = F)

#### Bioclimate datasets ####
#General datasets
arid <- points %>% 
  filter(REGION == "Arid")
arid_records <- arid %>% 
  filter(!Species == "") 
humid <- points %>% 
  filter(REGION == "Humid")

#All points of species present in arid dataset
points_records <- fread("points_records.csv")
arid_species_df <- points_records %>% 
  filter(REGION == "Arid") %>% 
  distinct(Binomial)

arid_species_records <- points_records %>% 
  filter(Binomial %in% arid_species_df$Binomial)
write.csv(arid_species_records, "arid_species_records.csv", 
          row.names = F)

