# Bird Species Segmentation – PCA & Clustering (R)

Unsupervised learning project that groups the bird species of Prince Edward Island (Canada) by how easy they are to observe. The goal is to build the categories of a birdwatching guide.

Group project for **Unsupervised Statistical Learning**, MSc in Data Science, ISCTE – University Institute of Lisbon (2026/27).

## Data

`aves_prince_edward_island.csv`: yearly bird counts from the Breeding Bird Survey, 1966–2025.
After preparation, **142 species** remain. They were enriched with:
- **habitat**, from the BIRDBASE dataset (downloaded automatically from figshare)
- **breeding status**, scraped from birdsofpei.info with `rvest`

These enrichments are used as passive variables to describe the clusters.

## Approach

1. **Feature engineering.** The yearly count series were turned into 21 indicators, including abundance, regularity, frequency of sightings, years since the last record, year of peak sightings and trend (slope).
2. **PCA.** Highly correlated variables were removed. The number of components was chosen with the Kaiser criterion and the communalities, followed by a varimax rotation. **3 components** were kept, explaining **79.7% of the variance**:
   - abundance
   - regularity
   - reappearance
3. **Clustering.** Hierarchical clustering (Ward) and **k-means** were compared, with the number of clusters chosen by silhouette. The final solution is **k = 5**.

## Results: 5 species profiles for the guide

| Profile | Species |
|---|---|
| Common and regular | 7 |
| Regular but less numerous | 46 |
| Expanding | 28 |
| Declining | 45 |
| Absent for a long time (not seen in 20+ years) | 16 |

## How to run

Open `bird-species-pca-clustering-r/bird_species_analysis.R` in RStudio, set the working directory to `bird-species-pca-clustering-r`, and run the script from top to bottom. The BIRDBASE file is downloaded automatically.
Main packages: `psych`, `cluster`, `corrplot`, `dplyr`, `rvest`, `readxl`, `auk`.

> Code comments are in Portuguese.
