#### README ####
# Script: 7 - ConApp Analyses
# Author: Erik Uszpelkat
# Date: 2026-11-26
# Description: Prepares coordinate subsets for all endemic species and a second preliminary assessment round, and consolidates ConR preliminary conservation assessment outputs.

rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)

#### All Country Endemic Records ####
endemic_species_records <- fread("endemic_species_records.csv")
endemic_species_records <- endemic_species_records %>% 
  filter(!duplicated(cbind(endemic_species_records$recordNumber, endemic_species_records$recordedBy)))

#ConApp requires at its minimum a taxon, latitude, and longitude columns
endemic_species_coord <- endemic_species_records %>% 
  select(species, decimalLatitude, decimalLongitude)
#Divide it because of the maximum number of rows
endemic_species_coord_1 <- endemic_species_coord[1:43271]
endemic_species_coord_2 <- endemic_species_coord[43272:86404]
write.csv(endemic_species_coord_1, "endemic_species_coord_1.csv", row.names = F)
write.csv(endemic_species_coord_2, "endemic_species_coord_2.csv", row.names = F)

##### Results #####
endemic_species_conapp_1 <- fread(
  "conr-criterion_b_endemic_species_1.csv")
endemic_species_conapp_2 <- fread(
  "conr-criterion_b_endemic_species_2.csv")
endemic_species_conapp <- rbind(endemic_species_conapp_1, endemic_species_conapp_2)
write.csv(endemic_species_conapp, "endemic_species_conapp.csv", 
          row.names = F)

#### Preliminary assessment round 2 ####
# For species that for some reason weren't included in the first round
points <- fread("points_madagascar.csv")
second_round_conapp_records <- points |> 
  filter(Binomial %in% c("Psychotria bernieri", "Turraea bardotiae", "Turraea gracilifolia", "Uncarina ankaranensis", "Tisonia danguyana", "Cynorkis leandriana", "Dicliptera hyalina", "Labramia luinoi", "Plukenetia analameranensis", "Dalbergia occidentalis", "Euphorbia neobosseri", "Euphorbia rossii", "Amorphophallus ankarana", "Bauhinia capuronii", "Chrysogonum leandrii", "Cyphochlaena madagascariensis", "Cyphostemma villosum", "Lankesteria glandulosa"))
second_round_conapp_records <- second_round_conapp_records %>% 
  filter(!duplicated(cbind(second_round_conapp_records$CollectionNumber, second_round_conapp_records$SeniorCollector)))
second_round_conapp_coord <- second_round_conapp_records %>% 
  select(Binomial, LatitudeDecimal, LongitudeDecimal)
write.csv(second_round_conapp_coord, "second_round_conapp_coord.csv", row.names = F)

##### Results #####
second_round_conapp <- fread(
  "second_round_conapp.csv")
