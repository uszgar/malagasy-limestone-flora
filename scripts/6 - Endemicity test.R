#### README ####
# Script: 6 - Endemicity search
# Author: Erik Uszpelkat 
# Date: 2026-11-26
# Description: Combines global species occurrence downloads, classifies country endemism for Madagascar, cleans spatial and locality records, and extracts records for endemic species.

rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)
library(terra)
library(stringr)
library(CoordinateCleaner)
library(countrycode)
library(readr)

#### Full Distribution Records Preparation ####
madagascarsp_fulldistb_1 <- fread("madagascarsp_fulldistb_1.csv")
madagascarsp_fulldistb_2 <- fread("madagascarsp_fulldistb_2.csv")
madagascarsp_fulldistb_3 <- fread("madagascarsp_fulldistb_3.csv")
madagascarsp_fulldistb_4 <- fread("madagascarsp_fulldistb_4.csv")

#Remove duplicates from each dataframe using CollectionNumber
madagascarsp_fulldistb_1 <- madagascarsp_fulldistb_1 %>% 
  filter(!duplicated(cbind(madagascarsp_fulldistb_1$recordNumber, madagascarsp_fulldistb_1$recordedBy)))
madagascarsp_fulldistb_2 <- madagascarsp_fulldistb_2 %>% 
  filter(!duplicated(cbind(madagascarsp_fulldistb_2$recordNumber, madagascarsp_fulldistb_2$recordedBy)))
madagascarsp_fulldistb_3 <- madagascarsp_fulldistb_3 %>% 
  filter(!duplicated(cbind(madagascarsp_fulldistb_3$recordNumber, madagascarsp_fulldistb_3$recordedBy)))
madagascarsp_fulldistb_4 <- madagascarsp_fulldistb_4 %>% 
  filter(!duplicated(cbind(madagascarsp_fulldistb_4$recordNumber, madagascarsp_fulldistb_4$recordedBy)))

madagascarsp_full <- rbind(madagascarsp_fulldistb_1,
                           madagascarsp_fulldistb_2,
                           madagascarsp_fulldistb_3,
                           madagascarsp_fulldistb_4)

#### Country endemicity test ####
endemic_test <- madagascarsp_full %>% 
  group_by(species) %>%
  mutate(Endemicity = case_when(
    all(countryCode == "MG") ~ "Endemic",
    all(!countryCode == "MG") ~ "Not Endemic",
    any(countryCode == "MG") & any(!countryCode == "MG") ~ "Not Endemic (Both)",
  )) %>%
  ungroup()

#### Full distribution points records preparation 
points_madagascarsp_fulldistb <- endemic_test %>% 
  filter(!is.na(decimalLatitude) & !is.na(decimalLongitude))

##### Clean the distribution #####
points_clean <- points_madagascarsp_fulldistb %>%
  filter(basisOfRecord %in% c("HUMAN_OBSERVATION", "OBSERVATION",
                              "PRESERVED_SPECIMEN")) %>%
  filter(!is.na(decimalLatitude) & !is.na(decimalLongitude)) %>%
  filter(!is.na(countryCode)) |> 
  filter(institutionCode == "P" | institutionCode == "G" |
           collectionCode == "Tropicos")

#CoordinateCleaner
points_clean <- points_clean %>%
  cc_inst(lat = "decimalLatitude", lon = "decimalLongitude", value = "clean") %>%   # botanical gardens
  cc_val(lat = "decimalLatitude", lon = "decimalLongitude", value = "clean") %>%    # invalid coord
  cc_cen(lat = "decimalLatitude", lon = "decimalLongitude", value = "clean") %>%    # centroid coord
  cc_zero(lat = "decimalLatitude", lon = "decimalLongitude", value = "clean")       # 0,0 coord

# Cultivated/ex situ in description 
keywords <- c("cultivated", "garden", "botanic", "ex situ", "nursery", "introduced", "horticult", "zoo")

if ("locality" %in% names(points_clean)) {
  points_clean <- points_clean %>%
    filter(
      !str_detect(tolower(locality), paste(keywords, collapse = "|")) |
        is.na(locality)
    )
}

write.csv(points_madagascarsp_fulldistb, 
          'points_madagascarsp_fulldistb.csv', 
          row.names=FALSE)
write.csv(points_clean, "points_madsp_full_clean.csv", 
          row.names = F)

#### Endemic species records retrieval ####
endemic_species_records <- points_clean %>% 
  filter(Endemicity == "Endemic") %>% 
  arrange(species)

write.csv(endemic_species_records, 'endemic_species_records.csv', row.names=FALSE)

