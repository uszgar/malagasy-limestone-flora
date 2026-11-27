#### README ####
# Script: 2 - Data cleaning
# Author: Erik Uszpelkat
# Date: 2026-11-26
# Description: Filters invalid taxonomic strings, builds binomial names, standardizes field data types for dates, coordinates, and elevations, and saves clean_df.csv. 

rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)

merged_df <- fread("merged_df.csv")

#### Cleaning the taxonomic columns ####
#Create a column that combines genus and species for the binomial species' name
#Ensure that the family, genus and species fields contain each only one word
clean_df <- merged_df %>%
  filter(is.na(FamilyName) | grepl("^[A-Za-z]+ceae$", FamilyName)) %>% 
  mutate(FamilyName = ifelse(is.na(FamilyName), "", FamilyName)) %>%
  filter(is.na(Genus) | !grepl("\\s", Genus)) %>%
  mutate(Genus = ifelse(is.na(Genus), "", Genus)) %>%
  filter(is.na(Species) | !grepl("\\s", Species)) %>% 
  mutate(Species = ifelse(is.na(Species), "", Species)) %>% 
  mutate(Binomial = paste(Genus, Species, sep = " ")) %>%
  relocate(Binomial, .after = Species)

#Test to see if we were successful
count_non_ceae <- clean_df %>%
  filter(!grepl("^[A-Za-z]+ceae$", FamilyName) & !FamilyName == "")

#### Ensuring the right type of data for each field ####
clean_df$Minimum.Month <- as.integer(clean_df$Minimum.Month)
clean_df$Minimum.Day <- as.integer(clean_df$Minimum.Day)
clean_df$Minimum.Year <- as.integer(clean_df$Minimum.Year)
clean_df$DeterminationYear <- as.integer(clean_df$DeterminationYear)
clean_df$LatitudeDecimal <- as.numeric(clean_df$LatitudeDecimal)
clean_df$LongitudeDecimal <- as.numeric(clean_df$LongitudeDecimal)
clean_df$MinimumElevation <- as.numeric(clean_df$MinimumElevation)
clean_df$MaximumElevation <- as.numeric(clean_df$MaximumElevation)

write.csv(clean_df, "clean_df.csv", row.names = F)

#### Summary to each type of data ####
summary(clean_df)
