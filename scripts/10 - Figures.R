#### README ####
# Script: 10 - Figures
# Author: Erik Uszpelkat
# Date: 2026-11-26
# Description: Compiles summary diversity, endemism, and conservation metrics into summary_table.csv (Appendix S1), exports limestone-associated and limestone-endemic species tables (Appendices S2 and S4), and generates manuscript figures (Figs. 3B, 3C, 4C, and 4D)

rm(list = objects())
setwd("./Data")
library(dplyr)
library(data.table)

appendix_s5 <- fread("Appendix_S5_IUCN_Conservation_Evaluations.csv") %>% 
  rename(Binomial = `Taxon Name`,
         IUCN_category = `Conservation assessment`,
         Method = `Assessment status`) %>%
  select(Binomial, IUCN_category, Method) %>%
  distinct()
arid_species_records <- fread("arid_species_records.csv")
arid_species_records <- left_join(arid_species_records, appendix_s5, by = "Binomial")

#### Summary table (Appendix S1) ####
##### Preparation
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

# Define threatened IUCN categories 
threatened_categories <- c("VU", "VU+", "EN", "CR")

# Extract threatened species in each area
arid_threatened <- arid_species_records %>%
  filter(IUCN_category %in% threatened_categories) %>%
  distinct(Binomial) |> 
  nrow()

limestone_threatened <- arid_species_records %>%
  filter(IUCN_category %in% threatened_categories & LIMESTONE) %>%
  distinct(Binomial, IUCN_category) 

nord_protected_threatened <- nord_limestone_protected_records %>% 
  filter(IUCN_category %in% threatened_categories) %>% 
  distinct(Binomial) 
nord_unprotected_threatened <- nord_limestone_unprotected_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial)
nord_non_limestone_threatened <- nord_non_limestone_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial)

ambongo_protected_threatened <- ambongo_limestone_protected_records %>% 
  filter(IUCN_category %in% threatened_categories) %>% 
  distinct(Binomial) 
ambongo_unprotected_threatened <- ambongo_limestone_unprotected_records %>%
  filter(IUCN_category %in% threatened_categories) %>%
  distinct(Binomial)
ambongo_non_limestone_threatened <- ambongo_non_limestone_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial)

ouest_protected_threatened <- ouest_limestone_protected_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial)
ouest_unprotected_threatened <- ouest_limestone_unprotected_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial)
ouest_non_limestone_threatened <- ouest_non_limestone_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial)

sudouest_protected_threatened <- sudouest_limestone_protected_records %>%
  filter(IUCN_category %in% threatened_categories) %>%
  distinct(Binomial)
sudouest_unprotected_threatened <- sudouest_limestone_unprotected_records %>%
  filter(IUCN_category %in% threatened_categories) %>%
  distinct(Binomial)
sudouest_non_limestone_threatened <- sudouest_non_limestone_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial)

mahafaly_protected_threatened <- mahafaly_limestone_protected_records |>
  filter(IUCN_category %in% threatened_categories) %>%
  distinct(Binomial)
mahafaly_unprotected_threatened <- mahafaly_limestone_unprotected_records |>
  filter(IUCN_category %in% threatened_categories) %>%
  distinct(Binomial)
mahafaly_non_limestone_threatened <- mahafaly_non_limestone_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial)

androy_non_limestone_threatened <- androy_non_limestone_records |>
  filter(IUCN_category %in% threatened_categories) |>
  distinct(Binomial) |> 
  nrow()

# Endemic filter
manually_excluded_species <- c("Acacia schweinfurthii", "Abrus diversifoliolatus", "Acanthopale perrieri", "Aloe suzannae", "Amphorocalyx albus", "Androstachys merana", "Aneilema aparine", "Angraecum potamophilum", "Aspidostemon occultus", "Astiella deblockiae", "Astiella pulla", "Atriplex perrieri", "Abelmoschus ficulneus", "Acalypha lanceolata", "Albizia glaberrima", "Amaranthus emarginatus", "Andropogon fastigiatus", "Antigonon leptopus", "Apomuria angustifolia", "Aristida congesta", "Aristolochia acuminata", "Aristolochia bracteolata", "Aristolochia enricoi", "Asystasia intrusa", "Aulotandra humberti", "Barleria eranthemoides", "Barleria spinulosa", "Bassia indica", "Bidens bipinnata", "Bonnaya antipoda", "Bothriochloa bladhii", "Brachiaria nana", "Brachiaria scalaris", "Bulbostylis barbata", "Bulbostylis filamentosa", "Bulbostylis thouarsii", "Burttia prunoides", "Cajanus scarabaeoides", "Capparis antanossarum", "Capparis spinosa", "Carex capillaris", "Carex krausei", "Casuarina equisetifolia", "Cereus hexagonus", "Chamaecrista absus", "Citrus reticulata", "Combretum brevistylum", "Combretum erianthum", "Combretum formosum", "Commelina latifolia", "Corallocarpus bainesii", "Corchorus hirtus", "Crotalaria hirta", "Cucumis africanus", "Cyathodium cavernarum", "Cyperus luteus", "Cyperus rubicundus", "Cyperus zollingeri", "Cyphostemma greveana", "Cyphostemma roseiglandulosa", "Deeringia amaranthoides", "Deeringia virgata", "Dentella repens", "Dicerocaryum zanguebarium", "Dicrocephala integrifolia", "Distimake aegyptius", "Elaeodendron orientale", "Eleocharis atropurpurea", "Eleocharis nigrescens", "Eragrostis aspera", "Eragrostis biflora", "Eragrostis cilianensis", "Eragrostis cylindriflora", "Erythroxylum chiapense", "Erythroxylum cuneatum", "Erythroxylum havanense", "Erythroxylum hypericifolium", "Euphorbia glaucophylla", "Euphorbia hyssopifolia", "Euphorbia indica", "Flueggea obovata", "Gagnebina pervilleana", "Gagnebina tamariscina", "Gossypium brevilanatum", "Grewia betulifolia", "Grewia tiliifolia", "Gymnosporia grossulariae", "Haematoxylum campechianum", "Helichrysum leptolepis", "Heliotropium baclei", "Hibiscus microsiphon", "Hibiscus mutabilis", "Hibiscus palmatilobus", "Hibiscus panduriformis", "Hibiscus sabdariffa", "Hippocratea urceolus", "Hura crepitans", "Hybanthus heterophyllus", "Hydrolea glabra", "Hyophila nymaniana", "Indigofera arenophila", "Indigofera bakeriana", "Indigofera demissa", "Indigofera hendecaphylla", "Indigofera kirkii", "Indigofera oblongifolia", "Ipomoea carnea", "Ixora brachypoda", "Laportea aestuans", "Leea asiatica", "Leea herbacea", "Lepisanthes senegalensis", "Luisierella barbula", "Mariscus manongarivensis", "Maytenus procumbens", "Mimosa nigra", "Nymphaea stellata", "Oeceoclades ambongensis", "Oeceoclades boinensis", "Oeceoclades hebdingiana", "Oeceoclades peyrotii", "Oeceoclades quadriloba", "Pachystachys spicata", "Pegolettia retrofracta", "Phoenix dactylifera", "Phyllanthus deccipiens", "Pisonia aculeata", "Plumbago dawei", "Poivrea phaneropetala", "Pterygota perrieri", "Pyrostria cordifolia", "Rhynchosia viscosa", "Rivina humilis", "Salacia trigonocarpa", "Setaria sagittifolia", "Sieruela augustinensis", "Solenangis cornuta", "Stenandrium boivinii", "Stereospermum boivinii", "Striga gesnerioides", "Tectona grandis", "Telosma cordata", "Tragus berteronianus", "Trichosanthes cucumerina", "Turraea heterophylla", "Vahlia dichotoma", "Vernonia obconica", "Warneckea sessilicarpa", "Aphania senegalensis") # Obtained by manually validating the list of endemic species and excluding synonyms or species present outside Madagascar

##### Data summaries 
arid_sum <- c(
  length(unique(arid_species_records$FamilyName)),
  length(unique(arid_species_records$Genus)),
  length(unique(arid_species_records$Binomial)),
  7.922,
  arid_threatened,
  arid_species_records %>%
    filter(endemic_arid) %>%
    distinct(Binomial) %>%
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

nord_protected_sum <- c(
  length(unique(nord_limestone_protected_records$FamilyName)),
  length(unique(nord_limestone_protected_records$Genus)),
  length(unique(nord_limestone_protected_records$Binomial)),
  6.466,
  length(exclusive_nord_protected),
  nord_limestone_protected_records |> 
    filter(endemic_protected_limestone & sector_list == "Nord") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>% 
    nrow()
)

nord_unprotected_sum <- c(
  length(unique(nord_limestone_unprotected_records$FamilyName)),
  length(unique(nord_limestone_unprotected_records$Genus)),
  length(unique(nord_limestone_unprotected_records$Binomial)),
  5.755,
  length(exclusive_nord_unprotected),
  nord_limestone_unprotected_records |> 
    filter(endemic_unprotected_limestone & sector_list == "Nord") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

nord_non_limestone_sum <- c(
  length(unique(nord_non_limestone_records$FamilyName)),
  length(unique(nord_non_limestone_records$Genus)),
  length(unique(nord_non_limestone_records$Binomial)),
  7.233,
  length(exclusive_nord_non_limestone),
  nord_non_limestone_records |> 
    filter(endemic_arid & !LIMESTONE & sector_list == "Nord") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

ambongo_protected_sum <- c(
  length(unique(ambongo_limestone_protected_records$FamilyName)),
  length(unique(ambongo_limestone_protected_records$Genus)),
  length(unique(ambongo_limestone_protected_records$Binomial)),
  6.108,
  length(exclusive_ambongo_protected),
  ambongo_limestone_protected_records |> 
    filter(endemic_protected_limestone & sector_list == "Ambongo-Boina") |>
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

ambongo_unprotected_sum <- c(
  length(unique(ambongo_limestone_unprotected_records$FamilyName)),
  length(unique(ambongo_limestone_unprotected_records$Genus)),
  length(unique(ambongo_limestone_unprotected_records$Binomial)),
  6.076,
  length(exclusive_ambongo_unprotected),
  ambongo_limestone_unprotected_records |> 
    filter(endemic_unprotected_limestone & sector_list == "Ambongo-Boina") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

ambongo_non_limestone_sum <- c(
  length(unique(ambongo_non_limestone_records$FamilyName)),
  length(unique(ambongo_non_limestone_records$Genus)),
  length(unique(ambongo_non_limestone_records$Binomial)),
  7.143,
  length(exclusive_ambongo_non_limestone),
  ambongo_non_limestone_records |> 
    filter(endemic_arid & !LIMESTONE & sector_list == "Ambongo-Boina") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

ouest_protected_sum <- c(
  length(unique(ouest_limestone_protected_records$FamilyName)),
  length(unique(ouest_limestone_protected_records$Genus)),
  length(unique(ouest_limestone_protected_records$Binomial)),
  6.396,
  length(exclusive_ouest_protected),
  ouest_limestone_protected_records |> 
    filter(endemic_protected_limestone & sector_list == "Ouest moyen") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%   
    nrow()
)

ouest_unprotected_sum <- c(
  length(unique(ouest_limestone_unprotected_records$FamilyName)),
  length(unique(ouest_limestone_unprotected_records$Genus)),
  length(unique(ouest_limestone_unprotected_records$Binomial)),
  6.192,
  length(exclusive_ouest_unprotected),
  ouest_limestone_unprotected_records |> 
    filter(endemic_unprotected_limestone & sector_list == "Ouest moyen") |>
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

ouest_non_limestone_sum <- c(
  length(unique(ouest_non_limestone_records$FamilyName)),
  length(unique(ouest_non_limestone_records$Genus)),
  length(unique(ouest_non_limestone_records$Binomial)),
  6.721,
  length(exclusive_ouest_non_limestone),
  ouest_non_limestone_records |> 
    filter(endemic_arid & !LIMESTONE & sector_list == "Ouest moyen") |>
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

sudouest_protected_sum <- c(
  length(unique(sudouest_limestone_protected_records$FamilyName)),
  length(unique(sudouest_limestone_protected_records$Genus)),
  length(unique(sudouest_limestone_protected_records$Binomial)),
  2.570,
  length(exclusive_sudouest_protected),
  sudouest_limestone_protected_records |> 
    filter(endemic_protected_limestone & sector_list == "Sud-Ouest") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

sudouest_unprotected_sum <- c(
  length(unique(sudouest_limestone_unprotected_records$FamilyName)),
  length(unique(sudouest_limestone_unprotected_records$Genus)),
  length(unique(sudouest_limestone_unprotected_records$Binomial)),
  6.009,
  length(exclusive_sudouest_unprotected),
  sudouest_limestone_unprotected_records |> 
    filter(endemic_unprotected_limestone & sector_list == "Sud-Ouest") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)
sudouest_non_limestone_sum <- c(
  length(unique(sudouest_non_limestone_records$FamilyName)),
  length(unique(sudouest_non_limestone_records$Genus)),
  length(unique(sudouest_non_limestone_records$Binomial)),
  6.972,
  length(exclusive_sudouest_non_limestone),
  sudouest_non_limestone_records |> 
    filter(endemic_arid & !LIMESTONE & sector_list == "Sud-Ouest") |>
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

mahafaly_protected_sum <- c(
  length(unique(mahafaly_limestone_protected_records$FamilyName)),
  length(unique(mahafaly_limestone_protected_records$Genus)),
  length(unique(mahafaly_limestone_protected_records$Binomial)),
  5.909,
  length(exclusive_mahafaly_protected),
  mahafaly_limestone_protected_records |> 
    filter(endemic_protected_limestone & sector_list == "Mahafaly") |> 
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

mahafaly_unprotected_sum <- c(
  length(unique(mahafaly_limestone_unprotected_records$FamilyName)),
  length(unique(mahafaly_limestone_unprotected_records$Genus)),
  length(unique(mahafaly_limestone_unprotected_records$Binomial)),
  6.053,
  length(exclusive_mahafaly_unprotected),
  mahafaly_limestone_unprotected_records |> 
    filter(endemic_unprotected_limestone & sector_list == "Mahafaly") |>
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

mahafaly_non_limestone_sum <- c(
  length(unique(mahafaly_non_limestone_records$FamilyName)),
  length(unique(mahafaly_non_limestone_records$Genus)),
  length(unique(mahafaly_non_limestone_records$Binomial)),
  6.475,
  length(exclusive_mahafaly_non_limestone),
  mahafaly_non_limestone_records |> 
    filter(endemic_arid & !LIMESTONE & sector_list == "Mahafaly") |>
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

androy_non_limestone_sum <- c(
  length(unique(androy_non_limestone_records$FamilyName)),
  length(unique(androy_non_limestone_records$Genus)),
  length(unique(androy_non_limestone_records$Binomial)),
  6.681,
  androy_non_limestone_threatened,
  androy_non_limestone_records |> 
    filter(endemic_arid & !LIMESTONE & sector_list == "Androy") |>
    distinct(Binomial) |> 
    filter(!Binomial %in% manually_excluded_species) %>%
    nrow()
)

summary_table <- data.frame(rbind(nord_protected_sum, nord_unprotected_sum, nord_non_limestone_sum, ambongo_protected_sum, ambongo_unprotected_sum, ambongo_non_limestone_sum, ouest_protected_sum, ouest_unprotected_sum, ouest_non_limestone_sum, sudouest_protected_sum, sudouest_unprotected_sum, sudouest_non_limestone_sum, mahafaly_protected_sum, mahafaly_unprotected_sum, mahafaly_non_limestone_sum, androy_non_limestone_sum, arid_sum))

colnames(summary_table) <- c("No. of families", "No. of genera", "No. of species", "Shannon Index", "No. of threatened species", "No. of endemic species")
row.names(summary_table) <- c("Nord Protected Limestone", "Nord Unprotected Limestone", "Nord Non Limestone", "Ambongo-Boina Protected Limestone", "Ambongo-Boina Unprotected Limestone", "Ambongo-Boina Non Limestone", "Ouest moyen Protected Limestone", "Ouest moyen Unprotected Limestone", "Ouest moyen Non Limestone", "Sud-Ouest Protected Limestone", "Sud-Ouest Unprotected Limestone", "Sud-Ouest Non Limestone", "Mahafaly Protected Limestone", "Mahafaly Unprotected Limestone", "Mahafaly Non Limestone", "Androy Non Limestone", "Arid bioclimate")
write.csv(summary_table, "summary_table.csv")

#### Limestone-associated taxa list (Appendix S2) ####
appendix_s2 <- arid_species_records |> 
  filter(LIMESTONE) |> 
  select(
    FamilyName, 
    Genus, 
    Binomial, 
    sector_list, 
    IUCN_category, 
    Method
  ) |> 
  distinct() |> 
  arrange(FamilyName, Binomial) |> 
  select(
    Family = FamilyName,
    Genus = Genus,
    `Taxon Name` = Binomial,
    Sectors = sector_list,
    `Conservation assessment` = IUCN_category,
    `Assessment status` = Method
  )
write.csv(appendix_s2, "Appendix_S2_Master_Dataset_Limestone_Flora.csv", row.names = F)

#### Limestone endemic taxa list preparation (Appendix S4) ####
manually_excluded_species <- c("Acacia schweinfurthii", "Abrus diversifoliolatus", "Acanthopale perrieri", "Aloe suzannae", "Amphorocalyx albus", "Androstachys merana", "Aneilema aparine", "Angraecum potamophilum", "Aspidostemon occultus", "Astiella deblockiae", "Astiella pulla", "Atriplex perrieri", "Abelmoschus ficulneus", "Acalypha lanceolata", "Albizia glaberrima", "Amaranthus emarginatus", "Andropogon fastigiatus", "Antigonon leptopus", "Apomuria angustifolia", "Aristida congesta", "Aristolochia acuminata", "Aristolochia bracteolata", "Aristolochia enricoi", "Asystasia intrusa", "Aulotandra humberti", "Barleria eranthemoides", "Barleria spinulosa", "Bassia indica", "Bidens bipinnata", "Bonnaya antipoda", "Bothriochloa bladhii", "Brachiaria nana", "Brachiaria scalaris", "Bulbostylis barbata", "Bulbostylis filamentosa", "Bulbostylis thouarsii", "Burttia prunoides", "Cajanus scarabaeoides", "Capparis antanossarum", "Capparis spinosa", "Carex capillaris", "Carex krausei", "Casuarina equisetifolia", "Cereus hexagonus", "Chamaecrista absus", "Citrus reticulata", "Combretum brevistylum", "Combretum erianthum", "Combretum formosum", "Commelina latifolia", "Corallocarpus bainesii", "Corchorus hirtus", "Crotalaria hirta", "Cucumis africanus", "Cyathodium cavernarum", "Cyperus luteus", "Cyperus rubicundus", "Cyperus zollingeri", "Cyphostemma greveana", "Cyphostemma roseiglandulosa", "Deeringia amaranthoides", "Deeringia virgata", "Dentella repens", "Dicerocaryum zanguebarium", "Dicrocephala integrifolia", "Distimake aegyptius", "Elaeodendron orientale", "Eleocharis atropurpurea", "Eleocharis nigrescens", "Eragrostis aspera", "Eragrostis biflora", "Eragrostis cilianensis", "Eragrostis cylindriflora", "Erythroxylum chiapense", "Erythroxylum cuneatum", "Erythroxylum havanense", "Erythroxylum hypericifolium", "Euphorbia glaucophylla", "Euphorbia hyssopifolia", "Euphorbia indica", "Flueggea obovata", "Gagnebina pervilleana", "Gagnebina tamariscina", "Gossypium brevilanatum", "Grewia betulifolia", "Grewia tiliifolia", "Gymnosporia grossulariae", "Haematoxylum campechianum", "Helichrysum leptolepis", "Heliotropium baclei", "Hibiscus microsiphon", "Hibiscus mutabilis", "Hibiscus palmatilobus", "Hibiscus panduriformis", "Hibiscus sabdariffa", "Hippocratea urceolus", "Hura crepitans", "Hybanthus heterophyllus", "Hydrolea glabra", "Hyophila nymaniana", "Indigofera arenophila", "Indigofera bakeriana", "Indigofera demissa", "Indigofera hendecaphylla", "Indigofera kirkii", "Indigofera oblongifolia", "Ipomoea carnea", "Ixora brachypoda", "Laportea aestuans", "Leea asiatica", "Leea herbacea", "Lepisanthes senegalensis", "Luisierella barbula", "Mariscus manongarivensis", "Maytenus procumbens", "Mimosa nigra", "Nymphaea stellata", "Oeceoclades ambongensis", "Oeceoclades boinensis", "Oeceoclades hebdingiana", "Oeceoclades peyrotii", "Oeceoclades quadriloba", "Pachystachys spicata", "Pegolettia retrofracta", "Phoenix dactylifera", "Phyllanthus deccipiens", "Pisonia aculeata", "Plumbago dawei", "Poivrea phaneropetala", "Pterygota perrieri", "Pyrostria cordifolia", "Rhynchosia viscosa", "Rivina humilis", "Salacia trigonocarpa", "Setaria sagittifolia", "Sieruela augustinensis", "Solenangis cornuta", "Stenandrium boivinii", "Stereospermum boivinii", "Striga gesnerioides", "Tectona grandis", "Telosma cordata", "Tragus berteronianus", "Trichosanthes cucumerina", "Turraea heterophylla", "Vahlia dichotoma", "Vernonia obconica", "Warneckea sessilicarpa", "Aphania senegalensis") # Obtained by manually validating the list of endemic species and excluding synonyms or species present outside Madagascar

# True limestone endemic list
list_species_endemic_LS <- arid_species_records |> 
  filter(endemic_limestone) |> 
  distinct(Binomial, sector_list, IUCN_category, Method) |> 
  filter(!Binomial %in% manually_excluded_species)
write.csv(list_species_endemic_LS, "list_species_endemic_LS.csv", row.names = F)

# Buffered limestone endemic list
list_species_endemic_LS_BZ <- arid_species_records |> 
  filter(endemic_limestone_BZ) |> 
  distinct(Binomial, sector_list, IUCN_category, Method) |> 
  filter(!Binomial %in% manually_excluded_species)
write.csv(list_species_endemic_LS_BZ, "list_species_endemic_LS_BZ.csv", row.names = F)

#### Figures ####
##### Limestone sectors endemism (Fig. 3C) 
endemic_LS_Nord <- arid_species_records |> 
  filter(endemic_limestone & sector_list == "Nord") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)
endemic_LS_BZ_Nord <- arid_species_records |> 
  filter(endemic_limestone_BZ & sector_list == "Nord") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)

endemic_LS_Ambongo <- arid_species_records |> 
  filter(endemic_limestone & sector_list == "Ambongo-Boina") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)
endemic_LS_BZ_Ambongo <- arid_species_records |> 
  filter(endemic_limestone_BZ & sector_list == "Ambongo-Boina") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)

endemic_LS_Ouest <- arid_species_records |> 
  filter(endemic_limestone & sector_list == "Ouest moyen") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)
endemic_LS_BZ_Ouest <- arid_species_records |> 
  filter(endemic_limestone_BZ & sector_list == "Ouest moyen") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)

endemic_LS_SudOuest <- arid_species_records |> 
  filter(endemic_limestone & sector_list == "Sud-Ouest") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)
endemic_LS_BZ_SudOuest <- arid_species_records |> 
  filter(endemic_limestone_BZ & sector_list == "Sud-Ouest") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)
endemic_LS_Mahafaly <- arid_species_records |> 
  filter(endemic_limestone & sector_list == "Mahafaly") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)
endemic_LS_BZ_Mahafaly <- arid_species_records |> 
  filter(endemic_limestone_BZ & sector_list == "Mahafaly") |> 
  distinct(Binomial) |> 
  filter(!Binomial %in% manually_excluded_species)

region_names <- c("Total Limestone", "Nord", "Ambongo", "Ouest", "Sud-Ouest", "Mahafaly")

endemic_species_counts <- matrix(
  c(257, 487,
    87, 160,
    37, 80,
    61, 86,
    7, 12,
    44, 86),
  ncol = 2,
  byrow = TRUE
)
colnames(endemic_species_counts) <- c("No Buffer Zone", "Buffer Zone")
rownames(endemic_species_counts) <- region_names

bar_colors <- c("#ABC8EC", "#6476C3")
barplot_heights <- t(endemic_species_counts)

# Expanded bottom margin for the legend
bar_positions <- barplot(
  barplot_heights,
  beside = TRUE,
  col = bar_colors,
  names.arg = region_names,
  ylim = c(0, max(barplot_heights) + 130),
  ylab = "Number of Endemic Taxa",
  main = "Malagasy Limestone Endemic Species",
  cex.names = 0.85
)

# Counts
text(x = bar_positions, y = barplot_heights + 90,
     labels = barplot_heights, font = 2, cex = 0.6)

# Percentages
percentages <- round((barplot_heights / 6176) * 100, 1)
text(x = bar_positions, y = barplot_heights + 30,
     labels = paste0("(", percentages, "%)"), cex = 0.55, col = "gray30")

# Legend
legend("topright", legend = colnames(endemic_species_counts),
       fill = bar_colors, bty = "n", cex = 0.7)

##### UpSet Graph (Fig. 3B)

library(UpSetR)

region_lists <- list(
  Nord = unique(arid_species_records[Sector == "Nord" & LIMESTONE]$Binomial),
  Ambongo_Boina = unique(arid_species_records[Sector == "Ambongo-Boina" & LIMESTONE]$Binomial),
  Ouest_moyen = unique(arid_species_records[Sector == "Ouest moyen" & LIMESTONE]$Binomial),
  Sud_Ouest = unique(arid_species_records[Sector == "Sud-Ouest" & LIMESTONE]$Binomial),
  Mahafaly = unique(arid_species_records[Sector == "Mahafaly" & LIMESTONE]$Binomial),
  Androy = unique(arid_species_records[Sector == "Androy" & LIMESTONE]$Binomial)
)

upset(
  fromList(region_lists),
  nsets = 6,
  order.by = "freq",
  sets.bar.color = "steelblue"
)

#### Threatened taxa within and outside protected areas in each limestone sector (Fig. 4B)
limestone_threatened <- arid_species_records %>% 
  filter(LIMESTONE & IUCN_category %in% threatened_categories)%>% 
  mutate(Is_Protected = !is.na(PA_Name) & PA_Name != "")

# Direct sector summary without loops or manual setdiff
sector_summary <- limestone_threatened %>% 
  group_by(Sector, Binomial, IUCN_category) %>% 
  summarise(
    # A species is protected in the sector if it has AT LEAST ONE record in a PA
    Protected_in_Sector = any(Is_Protected),
    .groups = "drop"
  ) %>% 
  group_by(Sector, IUCN_category) %>% 
  summarise(
    # Protected (PA) vs. Strictly unprotected (UnPA gap)
    PA = sum(Protected_in_Sector),
    UnPA = sum(!Protected_in_Sector),
    .groups = "drop"
  )

graphics.off()

par(mar = c(5, 4.5, 1, 1), xpd = TRUE, mgp = c(2.5, 0.6, 0))

region_names <- c("Nord", "Ambongo", "Ouest", "Sud-Ouest", "Mahafaly")

data_protected <- matrix(
  c(52, 183, 156,   # Nord
    17,  79,  70,   # Ambongo
    29, 111,  98,   # Ouest
    0,   2,   3,   # Sud-Ouest
    10,  74,  74),  # Mahafaly
  ncol = 3, byrow = TRUE
)

data_unprotected <- matrix(
  c( 4, 34, 15,    # Nord
     16, 52, 49,    # Ambongo
     10, 22, 28,    # Ouest
     3, 29, 49,    # Sud-Ouest
     11, 40, 28),   # Mahafaly
  ncol = 3, byrow = TRUE
)

stacked_matrix <- matrix(0, nrow = 3, ncol = 10)
for (i in 1:5) {
  stacked_matrix[, (i * 2) - 1] <- data_protected[i, ]
  stacked_matrix[, i * 2]       <- data_unprotected[i, ]
}

rownames(stacked_matrix) <- c("CR", "EN", "VU")
cat_colors <- c("#D71F05", "#FC7F3F", "#F9E814")

totals    <- colSums(stacked_matrix)
max_total <- max(totals)   # 391

# Stacked bars 
bar_positions <- barplot(
  stacked_matrix,
  beside = FALSE,
  col = cat_colors,
  ylim = c(0, 450),
  space = c(0.2, 0.1, 0.8, 0.1, 0.8, 0.1, 0.8, 0.1, 0.8, 0.1),
  xaxt = "n",
  ylab = "",
  cex.axis = 0.85,
  las = 1
)

# PA / UnPA below each bar
pa_unpa_vec <- rep(c("PA", "UnPA"), 5)
mtext(pa_unpa_vec, side = 1, line = 0.5, at = bar_positions, cex = 0.7)

# Sector names centered below each pair
sector_centers <- colMeans(matrix(bar_positions, nrow = 2))
mtext(region_names, side = 1, line = 2.3, at = sector_centers,
      cex = 0.8, font = 2)

# Totals with proportional spacing 
text(
  x = bar_positions,
  y = totals + 0.06 * max_total,
  labels = totals,
  font = 2,
  cex = 0.8
)

# Horizontal legend at top right
legend(
  "topright",
  legend = c("CR", "EN", "VU"),
  fill = cat_colors,
  bty = "n",
  cex = 0.8,
  horiz = TRUE
)

##### Cumulative conservation analysis (Fig. 4C)
graphics.off()

x_names <- c("Threatened taxa in protected areas", "Protected Limestone area (km²)")

# Percentages (rows = blocks, columns = Pre/Post)
values <- matrix(
  c(43, 75,
    9, 17), 
  ncol = 2,
  byrow = TRUE
)

# Absolute values
abs_values <- matrix(
  c(491, 854,
    4777, 9148),
  ncol = 2,
  byrow = TRUE
)

colnames(values) <- c("Pre-Durban Vision (1927-2014)", "Post-Durban Vision (2015 onwards)")
rownames(values) <- x_names

barplot_heights <- t(values)
barplot_abs     <- t(abs_values)
bar_colors <- c("#ABC8EC", "#6476C3")

par(mar = c(4, 3.5, 1, 1), xpd = TRUE, mgp = c(2, 0.6, 0))

# Bars
bar_positions <- barplot(
  barplot_heights,
  beside = TRUE,
  col = bar_colors,
  names.arg = x_names,
  ylim = c(0, max(barplot_heights) + 25),
  ylab = "",
  main = "",
  cex.names = 0.8,
  cex.axis = 0.8,
  las = 1
)

# Percentage and absolute value above each bar
text(
  x = bar_positions,
  y = barplot_heights + 0.5,
  labels = paste0(barplot_heights, "%\n(", format(barplot_abs, big.mark = ","), ")"),
  font = 2,
  cex = 0.7,
  pos = 3,
  offset = 0.3
)

# Legend
legend("topright",
       legend = colnames(values),
       fill = bar_colors,
       bty = "n",
       cex = 0.8)

##### IUCN levels and presence in protected areas (Fig. 4D) 
x_names <- c("LC", "NT", "VU", "EN", "CR")

# Data
in_protected  <- c(475, 107, 292, 418, 108)
total_spp     <- c(596, 129, 373, 570, 149)
percentage_conservation <- round(in_protected / total_spp * 100, 1)
names(percentage_conservation) <- x_names

# Official IUCN Red List colors
bar_colors <- c("#5FC659", "#CCE227", "#F9E814", "#FC7F3F", "#D71F05")

# Create barplot
bar_positions <- barplot(
  percentage_conservation,
  col       = bar_colors,
  border    = NA,
  names.arg = x_names,
  ylim      = c(0, max(percentage_conservation) + 25),
  ylab      = "Taxa in protected areas (%)",
  xlab      = "IUCN Red List category",
  main      = "Cumulative Conservation Analysis",
  cex.names = 0.9,
  cex.axis  = 0.9,
  las       = 1
)


# Line 1: percentage (bold, larger)
text(
  x      = bar_positions,
  y      = percentage_conservation + 17,
  labels = paste0(percentage_conservation, "%"),
  font   = 2,
  cex    = 0.85
)

# Line 2: in/total fraction (normal, smaller, below %)
text(
  x      = bar_positions,
  y      = percentage_conservation + 7,
  labels = paste0(in_protected, "/", total_spp),
  font   = 1,
  cex    = 0.75
)
