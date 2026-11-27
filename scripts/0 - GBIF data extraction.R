#### README ####
# Script: 0 - GBIF Data Extraction
# Author: Erik Uszpelkat
# Date of last update: 2026-11-26
# Description: Downloads plant occurrence records for Madagascar from Paris (P) and Geneva (G) herbaria via GBIF to complement Tropicos data, and retrieves full global occurrence records for Malagasy species to assess country endemism.

rm(list = objects())
setwd("./Data")
library(rgbif)
library(dplyr)
library(data.table)
library(readr)

user <- "user" 
pwd <- "password" 
email <- "email" 

#### Madagascar Raw Data of GBIF ####
occ_download(
    pred_in("country", "MG"),            
    pred_in("kingdomKey", 6), #Kingdom Plantae      
    pred_or(
      pred("institutionCode", "P"),  
      pred("institutionCode", "G")    
    ),
  format = "SIMPLE_CSV",
  user=user, pwd=pwd, email=email
)

occ_download_wait('0036814-241126133413365')
gbif_result <- occ_download_get('0036814-241126133413365') %>%
  occ_download_import()

#### Madagascar species full distribution search ####
points_records <- fread("points_records.csv")
endemic_search_list <- as.data.frame(table(points_records$Binomial)) %>% 
  rename(scientificName = Var1) %>% 
  select(-Freq)

# Madagascar species list divided into 4 for GBIF query, as it has a maximum of rows
endemic_search_list_1 <- endemic_search_list[1:2000, 
                                   "scientificName", drop = F]
endemic_search_list_2 <- endemic_search_list[2001:6000, 
                                   "scientificName", drop = F]
endemic_search_list_3 <- endemic_search_list[6001:10000, 
                                   "scientificName", drop = F]
endemic_search_list_4 <- endemic_search_list[10001:13999, 
                                   "scientificName", drop = F]

#Post GBIF species name matching and merging the 4 lists
endemic_search_gbif_keys <- fread("endemic_search_gbif_keys.csv")
keys <- readr::read_csv("endemic_search_gbif_keys.csv")$key

download_key <- occ_download(
  pred_in("taxonKey", keys),
  format = "SIMPLE_CSV",  
  user = user,
  pwd = pwd,
  email = email
)

occ_download_meta(download_key)
occ_download_wait(download_key)
Result.gbif <- occ_download_get(download_key) %>%
  occ_download_import()
