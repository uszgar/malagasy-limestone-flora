# malagasy-limestone-flora
R analytical pipeline: Malagasy Limestone Flora Insularity and Conservation

Code repository accompanying the study:

> Uszpelkat, E., Linan, A. G., Gautier, L., & Barberá, P. (2026). *Islands of stone? Testing insularity and conservation effectiveness of Malagasy limestone flora using herbarium-derived data*. Biodiversity and Conservation.

## Data Availability

Input tables, filtered occurrence datasets, preliminary ConApp outputs, and zipped spatial vector layers are archived on Zenodo:



Place the downloaded files into your working directory (e.g., `./Data/`) and extract the spatial `.zip` archives into their expected folders before running the pipeline.

## Workflow Overview (Scripts `0` to `10`)

* **Scripts `0` to `2`:** Data retrieval, cleaning, coordinate validation, and taxonomic/occurrence preparation.
* **Scripts `3` to `7`:** Spatial intersections (bioclimatic zones, geological substrate / limestone, buffers, protected areas), sector assignment, and preliminary conservation evaluations (`ConApp`).
* **Scripts `8` to `10`:** Integration with IUCN Red List assessments, conservation coverage/temporal analyses, supplementary tables/appendices, and figures.

## Key R Packages

`dplyr`, `data.table`, `readr`, `sf`, `terra`, `UpSetR` (plus any specific packages called at the top of each script).
