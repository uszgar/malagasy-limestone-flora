#### README ####
# Script: 9 - Conservation analyses
# Author: Erik Uszpelkat
# Date: 2026-11-26
# Description: Evaluates cumulative temporal coverage of threatened limestone species across historical periods and sectors, and summarizes cumulative protected limestone area before and after 2015 (Durban Vision).

rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)
library(tidyr)

appendix_s5 <- fread("Appendix_S5_IUCN_Conservation_Evaluations.csv") %>% 
  rename(Binomial = `Taxon Name`,
         IUCN_category = `Conservation assessment`) %>%
  select(Binomial, IUCN_category) %>%
  distinct()
arid_species_records <- fread("arid_species_records.csv")
arid_species_records <- left_join(arid_species_records, appendix_s5, by = "Binomial")
limestone_records <- arid_species_records |> 
  filter(LIMESTONE)

#### Cumulative temporal analysis of threatened species coverage for limestone as a whole ####

# Define threatened categories according to IUCN
threatened_categories <- c("CR", "EN", "VU", "VU+")

# Get total unique threatened species in the dataset
total_threatened_species <- limestone_records %>%
  filter(IUCN_category %in% threatened_categories) %>%
  summarise(total = n_distinct(Binomial)) %>%
  pull(total)

# Get unique species covered by each period
species_by_period <- limestone_records %>%
  filter(IUCN_category %in% threatened_categories) %>%
  select(Binomial, Period, IUCN_category) %>%
  distinct(Binomial, Period, IUCN_category)

## Cumulative coverage

# Get species for each cumulative period
colonial_species <- species_by_period %>%
  filter(Period == "Colonial") %>%
  pull(Binomial) %>%
  unique()

postcolonial_species <- species_by_period %>%
  filter(Period %in% c("Colonial", "Post-colonial")) %>%
  pull(Binomial) %>%
  unique()

convention_species <- species_by_period %>%
  filter(Period %in% c("Colonial", "Post-colonial", "Convention")) %>%
  pull(Binomial) %>%
  unique()

# Create cumulative analysis dataframe
cumulative_analysis <- tibble(
  Period = factor(c("Colonial", "Post-colonial", "Convention"), 
                  levels = c("Colonial", "Post-colonial", "Convention")),
  n_species = c(length(colonial_species), 
                length(postcolonial_species), 
                length(convention_species)),
  coverage_percentage = (n_species / total_threatened_species) * 100
)

## Detailed analysis by IUCN category (cumulative)
detailed_by_category <- bind_rows(
  # Colonial
  species_by_period %>%
    filter(Period == "Colonial") %>%
    distinct(Binomial, IUCN_category) %>%
    group_by(IUCN_category) %>%
    summarise(n_species = n(), .groups = 'drop') %>%
    mutate(Period = "Colonial"),
  
  # Post-colonial (cumulative)
  species_by_period %>%
    filter(Period %in% c("Colonial", "Post-colonial")) %>%
    distinct(Binomial, IUCN_category) %>%
    group_by(IUCN_category) %>%
    summarise(n_species = n(), .groups = 'drop') %>%
    mutate(Period = "Post-colonial"),
  
  # Convention (cumulative)
  species_by_period %>%
    filter(Period %in% c("Colonial", "Post-colonial", "Convention")) %>%
    distinct(Binomial, IUCN_category) %>%
    group_by(IUCN_category) %>%
    summarise(n_species = n(), .groups = 'drop') %>%
    mutate(Period = "Convention")
) %>%
  mutate(Period = factor(Period, levels = c("Colonial", "Post-colonial", "Convention")))


##### Divided by sectors (preparation for Figure S1) #####
rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)
library(tidyr)

appendix_s5 <- fread("Appendix_S5_IUCN_Conservation_Evaluations.csv") %>% 
  rename(Binomial = `Taxon Name`,
         IUCN_category = `Conservation assessment`) %>%
  select(Binomial, IUCN_category) %>%
  distinct()

arid_species_records <- fread("arid_species_records.csv")
arid_species_records <- left_join(arid_species_records, appendix_s5, by = "Binomial")
limestone_records <- arid_species_records |> 
  filter(LIMESTONE)

# Cumulative Temporal Analysis by SECTOR
sector_col <- "Sector"   
sector_levels <- c("Nord", "Ambongo-Boina", "Ouest moyen", "Sud-Ouest", "Mahafaly")
period_levels <- c("Colonial", "Convention")
threatened_categories <- c("CR", "EN", "VU", "VU+")

total_threatened_limestone <- 1146   

# Unique records by species, sector, and period
threat_records <- limestone_records %>%
  rename(Sector = all_of(sector_col)) %>%
  filter(IUCN_category %in% threatened_categories,
         Period %in% period_levels,
         Sector %in% sector_levels) %>%
  distinct(Sector, Binomial, IUCN_category, Period) %>%
  mutate(period_rank = match(Period, period_levels))

# First period in which each species appears in each sector
first_period <- threat_records %>%
  group_by(Sector, Binomial, IUCN_category) %>%
  summarise(first_rank = min(period_rank), .groups = "drop")

# Function: cumulative count up to period k
cumulate <- function(data, ...) {
  bind_rows(lapply(seq_along(period_levels), function(k) {
    data %>%
      filter(first_rank <= k) %>%
      group_by(...) %>%
      summarise(n_species = n_distinct(Binomial), .groups = "drop") %>%
      mutate(Period = period_levels[k])
  }))
}

# Cumulative count by sector
cumulative_by_sector <- cumulate(first_period, Sector) %>%
  complete(Sector = sector_levels, Period = period_levels,
           fill = list(n_species = 0)) %>%
  mutate(coverage_percentage = n_species / total_threatened_limestone * 100,
         Sector = factor(Sector, levels = sector_levels),
         Period = factor(Period, levels = period_levels)) %>%
  arrange(Sector, Period)

# Cumulative count by sector and IUCN category
detailed_by_sector_category <- cumulate(first_period, Sector, IUCN_category) %>%
  complete(Sector = sector_levels, IUCN_category = threatened_categories,
           Period = period_levels, fill = list(n_species = 0)) %>%
  mutate(coverage_percentage = n_species / total_threatened_limestone * 100,
         Sector = factor(Sector, levels = sector_levels),
         Period = factor(Period, levels = period_levels)) %>%
  arrange(Sector, IUCN_category, Period)

cumulative_by_sector
detailed_by_sector_category



sector_levels <- c("Nord", "Ambongo", "Ouest", "Sud-Ouest", "Mahafaly")
period_levels <- c("Pre-Durban", "Post-Durban")

# Total limestone area (km²) to calculate percentage coverage
total_limestone_km2 <- 52972

pa_data <- tribble(
  ~Sector,     ~PA_name,                                          ~Year, ~Limestone_km2,
  "Nord",      "Ambohitr'Antsingy Montagne des Francais",          2015,   61,
  "Nord",      "Analamerana",                                      1956,  456,
  "Nord",      "Andrafiamena Andavakoera",                         2015,  239,
  "Nord",      "Ankarana",                                         1956,  186,
  "Nord",      "Nosy Hara",                                        2011,   32,
  "Nord",      "Oronjia",                                          2015,    4,
  "Ambongo",   "Ampasindava",                                      2015,   44,
  "Ambongo",   "Ankarafantsika",                                   1927,  123,
  "Ambongo",   "Baie de Baly",                                     1997,    8,
  "Ambongo",   "Bombetoka Beloboka",                               2015,   52,
  "Ambongo",   "Complexe Zones Humides Mahavavy Kinkony",          2015,  453,
  "Ambongo",   "Corridor Forestier Bongolava",                     2015,   97,
  "Ambongo",   "Kasijy",                                           1956,  211,
  "Ambongo",   "Namoroka",                                         1927,  209,
  "Ambongo",   "Sahamalaza-Iles Radama",                           2007,   31,
  "Ambongo",   "Site Bioculturel d'Antrema",                       2015,    5,
  "Ouest",     "Beanka",                                           2015,  123,
  "Ouest",     "Bemaraha",                                         1927, 1539,
  "Ouest",     "Bemarivo",                                         1956,   25,
  "Ouest",     "Complexe Tsimembo Manambolomaty",                  2015,   36,
  "Ouest",     "Complexe Zones Humides Mangoky Ihotry (I/II)",     2015,  581,
  "Ouest",     "Kirindy Mitea",                                    1997,   72,
  "Ouest",     "Menabe Antimena",                                  2015,  117,
  "Sud-Ouest", "Complexe Zones Humides Mangoky Ihotry (II/II)",    2015,  492,
  "Sud-Ouest", "Foret Sacree Alandraza Analavelo",                 2015,    2,
  "Mahafaly",  "Amoron'i Onilahy",                                 2015,  811,
  "Mahafaly",  "Ranobe PK32",                                      2015, 1227,
  "Mahafaly",  "Tsimanampesotsa",                                  1927, 1886,
  "Mahafaly",  "Tsinjoriake",                                      2015,   27
)

# Period assigned by designation year
pa_data <- pa_data %>%
  mutate(period_rank = if_else(Year <= 2014, 1, 2))

# Cumulative area by sector and period
cumulative_area <- bind_rows(lapply(seq_along(period_levels), function(k) {
  pa_data %>%
    filter(period_rank <= k) %>%
    group_by(Sector) %>%
    summarise(area_km2 = sum(Limestone_km2), n_PA = n(), .groups = "drop") %>%
    mutate(Period = period_levels[k])
})) %>%
  complete(Sector = sector_levels, Period = period_levels,
           fill = list(area_km2 = 0, n_PA = 0)) %>%
  mutate(coverage_percentage = area_km2 / total_limestone_km2 * 100,
         Sector = factor(Sector, levels = sector_levels),
         Period = factor(Period, levels = period_levels)) %>%
  arrange(Sector, Period)
