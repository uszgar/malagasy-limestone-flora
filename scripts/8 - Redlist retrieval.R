#### README ####
# Script: 8 - Redlist Retrieval
# Author: Erik Uszpelkat
# Date: 2026-11-26
# Description: Compiles the endemic species published categories list, standardizes IUCN Red List categories, merges published Red List and preliminary ConR assessments, and creates the final compilation with the creation of Appendix S5.

rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)

#### Redlist Categories Setup (Data extracted from Web) ####
endemic_species_redlist <- fread("assessments.csv") |> 
  arrange(scientificName)
iucn_cat_abrev <- c(
  "Extinct" = "EX",
  "Extinct in the Wild" = "EW",
  "Critically Endangered" = "CR",
  "Endangered" = "EN",
  "Vulnerable" = "VU",
  "Near Threatened" = "NT",
  "Least Concern" = "LC",
  "Data Deficient" = "DD",
  "Not Evaluated" = "NE"
)

endemic_species_redlist <- endemic_species_redlist %>% 
  mutate(iucn_abbr = recode(redlistCategory, !!!iucn_cat_abrev)) %>%
  relocate(iucn_abbr, .after = redlistCategory)

#### Merging of Redlist and ConApp ####
endemic_species_conapp <- fread("endemic_species_conapp.csv")

endemic_conservation_summary <- full_join(
  endemic_species_redlist %>% rename(taxa = scientificName, category = iucn_abbr) %>%  select(taxa, category), 
  endemic_species_conapp %>% select(taxa, category), 
  by = "taxa"
  ) %>% 
  arrange(taxa) %>% 
  rename(RLcategory = category.x, ConAppcategory = category.y)

endemic_conservation_summary <- endemic_conservation_summary %>% 
  mutate(
  IUCN_category = coalesce(RLcategory, ConAppcategory),
  Method = case_when(
    !is.na(RLcategory) ~ "Published",
    !is.na(ConAppcategory) ~ "Preliminary",
    TRUE ~ NA_character_
  )
) %>% 
  select(taxa, IUCN_category, Method)

write.csv(endemic_conservation_summary,
          "endemic_conservation_summary.csv", row.names = F)

#### Final compilation for Appendix S5 ####
endemic_conservation_summary <- fread(
  "endemic_conservation_summary.csv") %>% 
  rename(Binomial = taxa)
endemic_species_conapp <- fread("endemic_species_conapp.csv")%>% 
  rename(Binomial = taxa)
second_round_conapp <- fread("second_round_conapp.csv")%>% 
  rename(Binomial = taxa)
points_records <- fread("points_records.csv")

all_conapp <- bind_rows(endemic_species_conapp, second_round_conapp) %>% 
  distinct(Binomial, .keep_all = TRUE)

species_evaluations <- points_records %>%
  left_join(endemic_conservation_summary, by = "Binomial") %>%
  left_join(all_conapp, by = "Binomial")

appendix_s5 <- species_evaluations %>%
  filter(!is.na(IUCN_category) | !is.na(cat_codes)) %>% 
  select(
    `Taxon Name` = Binomial,
    `Record Count` = pair_unique_coordinates,        
    `EOO (km²)` = EOO,                  
    `AOO (km²)` = AOO,                  
    `Number of Locations` = locations, 
    `Conservation assessment` = IUCN_category,    
    `Assessment status` = Method               
  ) %>%
  distinct() %>%                         
  arrange(`Taxon Name`)
write.csv(appendix_s5, "Appendix_S5_IUCN_Conservation_Evaluations.csv", row.names = F)
