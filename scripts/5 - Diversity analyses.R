#### README ####
# Script: 5 - Diversity Analyses
# Author: Erik Uszpelkat García
# Date: 2026-11-26
# Description: Excludes non-angiosperms, builds sector by substrate/protection community matrices for arid-region species, computes alpha diversity and Bray-Curtis beta diversity, and generates PCoA and species-area plots.

rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)
library(vegan)
library(ggplot2)

#### Building the community matrix ####
arid_species_records <- fread("arid_species_records.csv")

# Review: take out species which are non-verifiable because they have very disjunct distributions
# 1. Start from valid records with LIMESTONE == TRUE
ls_dt <- arid_species_records[LIMESTONE == TRUE & !is.na(Sector) & !is.na(Binomial)]

# 2. Summarize species presence across limestone sectors
sp_summary <- ls_dt[, .(
  in_nord = any(Sector == "Nord"),
  has_inter = any(Sector %in% c("Ambongo-Boina", "Ouest moyen")),
  in_south  = any(Sector %in% c("Sud-Ouest", "Mahafaly", "Androy")),
  n_sectors = uniqueN(Sector)
), by = Binomial]

# 3. Remove only species connecting Nord and South without passing through intermediate sectors
sp_take_out <- sp_summary[in_nord & in_south & !has_inter, Binomial]

#Take out any non-angiosperm and 37 non-verifiable angiosperm species with disjunct distributions
arid_species_records <- arid_species_records |> 
  filter(!FamilyName %in% c("Aneuraceae", "Adelanthaceae", "Archidiaceae", "Bryaceae", "Calymperaceae", "Cephaloziellaceae", "Dicranaceae", "Frullaniaceae", "Gigaspermaceae", "Hookeriaceae", "Jungermanniaceae", "Lejeuneaceae", "Lepidoziaceae", "Leucobryaceae", "Leucodontaceae", "Marchantiaceae", "Orthotrichaceae", "Pallaviciniaceae", "Plagiochilaceae", "Polytrichaceae", "Radulaceae", "Ricciaceae", "Schistochilaceae", "Sematophyllaceae", "Aspleniaceae", "Athyriaceae", "Blechnaceae", "Cyatheaceae", "Davalliaceae", "Dennstaedtiaceae", "Dryopteridaceae", "Hymenophyllaceae", "Lomariopsidaceae", "Lygodiaceae", "Marattiaceae", "Nephrolepidaceae", "Polypodiaceae", "Pteridaceae", "Schizaeaceae", "Tectariaceae", "Thelypteridaceae", "Ophioglossaceae", "Psilotaceae", "Marsileaceae", "Lycopodiaceae", "Selaginellaceae", "Equisetaceae", "Podocarpaceae")) |> 
  filter(!Binomial %in% sp_take_out)
write.csv(arid_species_records, "arid_species_records.csv", row.names = F)

#Prepare communities
nord_limestone_protected_records <- arid_species_records %>% 
  filter(Sector == "Nord" & LIMESTONE & !is.na(PA_Name))
nord_limestone_unprotected_records <- arid_species_records %>% 
  filter(Sector == "Nord" & LIMESTONE & is.na(PA_Name))
nord_non_limestone_records <- arid_species_records %>% 
  filter(Sector == "Nord" & !LIMESTONE)

ambongo_limestone_protected_records <- arid_species_records |> 
  filter(Sector == "Ambongo-Boina" & LIMESTONE & !is.na(PA_Name))
ambongo_limestone_unprotected_records <- arid_species_records %>% 
  filter(Sector == "Ambongo-Boina" & LIMESTONE & is.na(PA_Name))
ambongo_non_limestone_records <- arid_species_records %>% 
  filter(Sector == "Ambongo-Boina" & !LIMESTONE)

ouest_limestone_protected_records <- arid_species_records %>% 
  filter(Sector == "Ouest moyen" & LIMESTONE & !is.na(PA_Name))
ouest_limestone_unprotected_records <- arid_species_records %>% 
  filter(Sector == "Ouest moyen" & LIMESTONE & is.na(PA_Name))
ouest_non_limestone_records <- arid_species_records %>% 
  filter(Sector == "Ouest moyen" & !LIMESTONE)

sudouest_limestone_protected_records <- arid_species_records %>% 
  filter(Sector == "Sud-Ouest" & LIMESTONE & !is.na(PA_Name))
sudouest_limestone_unprotected_records <- arid_species_records %>% 
  filter(Sector == "Sud-Ouest" & LIMESTONE & is.na(PA_Name))
sudouest_non_limestone_records <- arid_species_records %>% 
  filter(Sector == "Sud-Ouest" & !LIMESTONE)

mahafaly_limestone_protected_records <- arid_species_records %>% 
  filter(Sector == "Mahafaly" & LIMESTONE & !is.na(PA_Name))
mahafaly_limestone_unprotected_records <- arid_species_records %>% 
  filter(Sector == "Mahafaly" & LIMESTONE & is.na(PA_Name))
mahafaly_non_limestone_records <- arid_species_records %>% 
  filter(Sector == "Mahafaly" & !LIMESTONE) 

androy_non_limestone_records <- arid_species_records %>% 
  filter(Sector == "Androy" & !LIMESTONE)

# Build species frequency tables
nord_limestone_protected_species <- table(nord_limestone_protected_records$Binomial)
nord_limestone_unprotected_species <- table(nord_limestone_unprotected_records$Binomial)
nord_non_limestone_species <- table(nord_non_limestone_records$Binomial)

ambongo_limestone_protected_species <- table(ambongo_limestone_protected_records$Binomial)
ambongo_limestone_unprotected_species <- table(ambongo_limestone_unprotected_records$Binomial)
ambongo_non_limestone_species <- table(ambongo_non_limestone_records$Binomial)

ouest_limestone_protected_species <- table(ouest_limestone_protected_records$Binomial)
ouest_limestone_unprotected_species <- table(ouest_limestone_unprotected_records$Binomial)
ouest_non_limestone_species <- table(ouest_non_limestone_records$Binomial)

sudouest_limestone_protected_species <- table(sudouest_limestone_protected_records$Binomial)
sudouest_limestone_unprotected_species <- table(sudouest_limestone_unprotected_records$Binomial)
sudouest_non_limestone_species <- table(sudouest_non_limestone_records$Binomial)

mahafaly_limestone_protected_species <- table(mahafaly_limestone_protected_records$Binomial)
mahafaly_limestone_unprotected_species <- table(mahafaly_limestone_unprotected_records$Binomial)
mahafaly_non_limestone_species <- table(mahafaly_non_limestone_records$Binomial)

androy_non_limestone_species <- table(androy_non_limestone_records$Binomial)

# Combine into a list
tables <- list(
  nord_limestone_protected_species,
  nord_limestone_unprotected_species,
  nord_non_limestone_species,
  ambongo_limestone_protected_species,
  ambongo_limestone_unprotected_species,
  ambongo_non_limestone_species,
  ouest_limestone_protected_species,
  ouest_limestone_unprotected_species,
  ouest_non_limestone_species,
  sudouest_limestone_protected_species,
  sudouest_limestone_unprotected_species,
  sudouest_non_limestone_species,
  mahafaly_limestone_protected_species,
  mahafaly_limestone_unprotected_species,
  mahafaly_non_limestone_species,
  androy_non_limestone_species
)

# Get all unique species
all_species <- unique(unlist(lapply(tables, names)))


# Create community matrix
community_matrix <- matrix(
  0,
  nrow = length(tables),
  ncol = length(all_species),
  dimnames = list(
    c(
      "Nord Protected Limestone",
      "Nord Unprotected Limestone",
      "Nord Non-Limestone",
      "Ambongo-Boina Protected Limestone",
      "Ambongo-Boina Unprotected Limestone",
      "Ambongo-Boina Non-Limestone",
      "Ouest moyen Protected Limestone",
      "Ouest moyen Unprotected Limestone",
      "Ouest moyen Non-Limestone",
      "Sud-Ouest Protected Limestone",
      "Sud-Ouest Unprotected Limestone",
      "Sud-Ouest Non-Limestone",
      "Mahafaly Protected Limestone",
      "Mahafaly Unprotected Limestone",
      "Mahafaly Non-Limestone",
      "Androy Non-Limestone"
    ),
    all_species
  )
)

for (i in seq_along(tables)) {
  community_matrix[i, names(tables[[i]])] <- as.numeric(tables[[i]])
}
rownames(community_matrix) <- c("NPL", "NUL", "NNL", "ABPL", "ABUL", "ABNL", "OPL", "OUL", "ONL", "SPL", "SUL", "SNL", "MPL", "MUL", "MNL", "ANL")

#### Diversity analyses ####
#Alpha diversity
diversity(community_matrix)

#Beta diversity
dist_matrix <- vegdist(community_matrix, method = "bray") #Bray-Curtis dissimilartiy index, difference in species composition/abundance, 1 = very dissimilar communities, Appendix S3

##### PCoA of Malagasy dry western sectors (Fig. 3A) #####
# PCoA
pcoa_result <- cmdscale(dist_matrix, eig = TRUE)

# Extract coordinates
coordinates <- as.data.frame(pcoa_result$points)
colnames(coordinates) <- c("PCoA1", "PCoA2")
coordinates$sample <- rownames(coordinates)

# Metadata

metadata <- data.frame(
  sample = c(
    "NPL", "NUL", "NNL",
    "ABPL", "ABUL", "ABNL",
    "OPL", "OUL", "ONL",
    "SPL", "SUL", "SNL",
    "MPL", "MUL", "MNL",
    "ANL"
  ),
  category = c(
    "Protected Limestone", "Unprotected Limestone", "Non-Limestone",
    "Protected Limestone", "Unprotected Limestone", "Non-Limestone",
    "Protected Limestone", "Unprotected Limestone", "Non-Limestone",
    "Protected Limestone", "Unprotected Limestone", "Non-Limestone",
    "Protected Limestone", "Unprotected Limestone", "Non-Limestone",
    "Non-Limestone"
  ),
  region = c(
    "Region Nord", "Region Nord", "Region Nord",
    "Region Ambongo-Boina", "Region Ambongo-Boina", "Region Ambongo-Boina",
    "Region Ouest moyen", "Region Ouest moyen", "Region Ouest moyen",
    "Region Sud-Ouest", "Region Sud-Ouest", "Region Sud-Ouest",
    "Region Mahafaly", "Region Mahafaly", "Region Mahafaly",
    "Region Androy"
  ),
  stringsAsFactors = FALSE
)

# Community type used for shapes
metadata$community_type <- dplyr::case_when(
  metadata$category == "Protected Limestone"   ~ "Protected limestone",
  metadata$category == "Unprotected Limestone" ~ "Unprotected limestone",
  metadata$category == "Non-Limestone"      ~ "Non-limestone"
)

# Merge with PCoA coordinates

coordinates <- dplyr::left_join(
  coordinates,
  metadata,
  by = "sample"
)

# Variance explained

variance_explained <- round(
  100 * pcoa_result$eig / sum(pcoa_result$eig),
  2
)

# PCoA plot

ggplot(
  coordinates,
  aes(
    x = PCoA1,
    y = PCoA2,
    color = region,
    shape = community_type
  )
) +
  geom_point(
    size = 5,
    alpha = 0.9
  ) +
  geom_text(
    aes(label = sample),
    vjust = -0.8,
    size = 3,
    color = "black"
  ) +
  scale_shape_manual(
    values = c(
      "Protected Limestone"   = 16,  # circle
      "Unprotected limestone" = 17,  # triangle
      "Non-limestone"      = 15   # square
    ),
    name = "Community type"
  ) +
  scale_color_manual(
    values = c(
      "Region Nord"          = "#E97132",
      "Region Ambongo-Boina" = "#75C8AE",
      "Region Ouest moyen"   = "#E995C9",
      "Region Sud-Ouest"     = "#AFDC65",
      "Region Mahafaly"      = "#A6D5EE",
      "Region Androy"      = "#B09166"
    ),
    name = "Region"
  ) +
  labs(
    title = "PCoA (Bray–Curtis)",
    x = paste0("PCoA1 (", variance_explained[1], "%)"),
    y = paste0("PCoA2 (", variance_explained[2], "%)")
  ) +
  coord_cartesian(expand = TRUE, clip = "off") +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "right",
    panel.grid.minor = element_blank()
  )


# Plot eigenvalues (Appendix S3)
barplot(
  variance_explained[1:8],
  names.arg = paste("PCoA", 1:8),
  las = 3,
  ylab = "Variance explained (%)"
)

##### Species per area of limestone sectors (Fig. 3D) #####
# Data 
species <- c(1190, 947, 1085, 521, 818)
area <- c(1715, 17992, 15790, 5445, 12030)
sample <- c("NL", "ABL", "OL", "SL", "ML")

metadata <- data.frame(
  sample = sample,
  sector = c(
    "Sector Nord",
    "Sector Ambongo-Boina",
    "Sector Ouest moyen",
    "Sector Sud-Ouest",
    "Sector Mahafaly"
  ),
  stringsAsFactors = FALSE
)

# Merge 
data <- data.frame(species, area, sample)
data <- merge(data, metadata, by = "sample")

# Model 
model <- lm(log10(species) ~ log10(area), data = data)
slope <- coef(model)[2]
intercept <- coef(model)[1]
r2 <- summary(model)$r.squared

# Plot 
library(ggplot2)

ggplot(
  data,
  aes(
    x = log10(area),
    y = log10(species),  
    color = sector        
  )
)  +
  geom_point(size = 3) +  # <-- Añadido para mostrar los puntos
  geom_abline(
    intercept = intercept,
    slope = slope,
    color = "black",
    size = 1
  ) +
  geom_text(
    aes(label = sample),
    vjust = -1,
    size = 3,
    color = "black"
  )  +
  scale_color_manual(
    values = c(
      "Sector Nord"          = "#E97132",
      "Sector Ambongo-Boina" = "#75C8AE",
      "Sector Ouest moyen"   = "#E995C9",
      "Sector Sud-Ouest"     = "#AFDC65",
      "Sector Mahafaly"      = "#A6D5EE",
      "Sector Androy"        = "#B09166"
    ),
    name = "Sector"  # Cambié "Sector" a "Region"
  ) +
  labs(
    title = "Species–Area",
    x = expression(log[10](Area)),
    y = expression(log[10](Number~of~Taxa))
  ) +
  annotate(
    "text",
    x = min(log10(data$area)) + 0.05,  # Cambié de 0.2 a 0.05
    y = max(log10(data$species)),
    label = paste0(
      "Slope (β) = ", round(slope, 3),
      "\nR² = ", round(r2, 2)
    ),
    hjust = 0,
    vjust = 1,
    size = 4
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "right",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  scale_x_continuous(expand = expansion(mult = c(0.1, 0.1)))

