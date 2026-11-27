#### README ####
# Script: 3 - Data classification
# Author: Erik Uszpelkat 
# Date: 2026-11-26
# Description: Deduplicates records by collector and collection number, filters georeferenced points within Madagascar, extracts bioclimatic, geological, limestone buffer, and protected area attributes.

rm(list = objects())
setwd("./Data")
library(terra)
library(dplyr)
library(data.table)

clean_df <- fread("clean_df.csv")

#### Data preparation ####
#Remove duplicates from the dataframe using CollectionNumber and SeniorCollector
clean_df <- clean_df %>% 
  filter(!duplicated(cbind(clean_df$CollectionNumber, clean_df$SeniorCollector)))

#Upload the shp layer for the bioclimatic, geologic regions and protected areas of Madagascar
bioclimate_shape <- vect('Madagascar-burgund/bc5_clean.shp')
geology_shape <- vect('madagascar_geol/geolfull/full.shp')
tsingy_PA_shape <- vect('Madagascar-burgund/limestone_protected_areas.shp')
limestone_buffer <- vect('Madagascar-burgund/FINAL_WGS_limestone_buffer_clean_disol.shp')

#Create a dataframe from the fused one that only contains entries with coordinates
points <- clean_df %>% 
  filter(!is.na(LatitudeDecimal) & !is.na(LongitudeDecimal))
#Check 
sum(is.na(points$LatitudeDecimal))
sum(is.na(points$LongitudeDecimal))

#Reverse the order so it reads as Long, Lat (that's how it reads it)
org_points<- points[,c(12, 11)]

#### Values extraction and linking ####
#Extract the value of the points for the layers
bioclimate_values <- extract(bioclimate_shape, org_points)
geology_values <- extract(geology_shape, org_points)
PA_values <- extract(tsingy_PA_shape, org_points)
buffer_values <- extract(limestone_buffer, org_points)

#Full dataframe with all the information and the values for the layers
points <- cbind(points, bioclimate_values) 
points <- cbind(points, geology_values)
points <- cbind(points, buffer_values)
points <- cbind(points, PA_values)
points <- points %>% 
  select(-id.y)

#Eliminate any points that aren't inside the country's limits
points <- points |> 
  filter(!is.na(RECLASS_ID))

write.csv(points, 'points_madagascar.csv', row.names=FALSE)
