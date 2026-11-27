#### README ####
# Script: 1 - Dataframe fusion
# Author: Erik Uszpelkat 
# Date of last update: 2026-11-26
# Description: Harmonizes and merges herbarium occurrence records from Tropicos and GBIF into a single dataset (merged_df.csv) and checks basic family name formatting.

rm(list = objects())
setwd("./Data") 
library(dplyr)
library(data.table)
library(readr)
library(plyr)

#### Datasets creation ####
#Upload raw data
gbif_original <- fread("RGBIF_data.csv")
trop_original <- read_tsv("TropicosQuery(111)EDIT.tsv")
colnames(trop_original) <- gsub(" ", ".", colnames(trop_original)) #Eliminate column reading problems

#Test to see if there is any placement errors
count_non_ceae <- trop_original %>%
  filter(!grepl("^[A-Za-z]+ceae$", FamilyName) & !is.na(FamilyName))

#Extract a dataframe from the Tropicos original one with the important fields
trop_final <- trop_original %>% 
  filter(!is.na(SpecimenID)) %>% 
  select(FamilyName, Genus, Species, Minimum.Month, Minimum.Day,
         Minimum.Year, SeniorCollector, CollectionNumber, Locality,
         LatitudeDecimal, LongitudeDecimal, Coordinate.Display,
         Coordinate.Method, MinimumElevation, MaximumElevation,
         DeterminationYear)

#Extract a dataframe from the GBIF original one with the equivalent fields of the important fields in Tropicos
gbif_final <- gbif_original %>% 
  select(family, genus, species, month, day, year, recordedBy,
         recordNumber, locality, decimalLatitude, decimalLongitude,
         elevation, elevationAccuracy, dateIdentified) %>% 
  mutate(species = sub("^\\S+\\s+", "", species)) %>% 
  mutate(elevationAccuracy = ifelse(is.na(elevationAccuracy), 0,
                                    elevationAccuracy),
         MinimumElevation = elevation - elevationAccuracy,
         MaximumElevation = elevation + elevationAccuracy) %>% 
  select(-elevation, -elevationAccuracy) %>% 
  mutate(dateIdentified = format(dateIdentified, "%Y")) %>% 
  dplyr::rename(FamilyName = family, Genus = genus, Species = species,
         Minimum.Month = month, Minimum.Day = day, Minimum.Year =
           year, SeniorCollector = recordedBy, CollectionNumber =
           recordNumber, Locality = locality, LatitudeDecimal =
           decimalLatitude, LongitudeDecimal = decimalLongitude,
         DeterminationYear = dateIdentified)

#### Dataset merge ####  
#Merged the two dataframes for a sole database, sorted in alphabetical order
merged_df <- rbind.fill(trop_final, gbif_final) %>% 
  arrange(FamilyName, Genus, Species)
merged_df[merged_df == ""] <- NA
write.csv(merged_df, "merged_df.csv", row.names = F)
