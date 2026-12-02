# Hawaiʻi *Codium* Diversity — Interactive Map & Dichotomous Key

**Author:** Wei Shen Lim\
**Created:** November 2026

An interactive R Shiny dashboard presenting the specimen metadata, geographic distribution, and morphological identification key for the marine green algal genus *Codium* (Bryopsidales, Chlorophyta) across the Hawaiian Archipelago, including both the Main Hawaiian Islands and Papahānaumokuākea National Marine Sanctuary (PNMS).

***Live App Link:*** [Hawaiʻi *Codium* Diversity - Interactive Map & Dichotomous Key](https://01a23688-bf04-b347-54c4-e1efab250b78.share.connect.posit.cloud/)

------------------------------------------------------------------------

## Project Purpose

Recent molecular and morphological taxonomic revisions have significantly expanded our understanding of *Codium* diversity in Hawaiʻi, including the recognition of six newly described species and numerous mesophotic records. However, static publication figures, tables, and traditional text-only dichotomous keys can make it difficult for researchers, students, and the general public to simultaneously explore specimen records, spatial distribution patterns, and identify specimens in the lab or field.

**Core Question:**\
How can the taxonomic key, specimen metadata, and diagnostic reference photos from Sherwood et al. (2025) be integrated into a single, user-friendly interactive tool to make Hawaiian *Codium* data more accessible and practical for species identification?

To address this, the application brings all published data together into four interactive panels:

1.  **Specimen Map:** Interactive Leaflet satellite map allowing users to filter 118 sequenced specimens by taxon, island/atoll, collection month/year, depth range (0–114 m), type status (Holotype/Topotype), or accession/GenBank ID, and export filtered subsets as CSVs.

2.  **Interactive Key:** Step-by-step clickable dichotomous key with breadcrumb tracking, hoverable phycological glossary tooltips, and zoomable diagnostic reference photos.

3.  **Species Comparison Gallery:** Side-by-side trait and reference photo comparison across all 18 Hawaiian *Codium* taxa.

4.  **Full Bracketed Key:** Complete traditional bracketed key with jump links between couplets.

------------------------------------------------------------------------

## Data Source

All data are compiled from:

> Sherwood, A. R., Allsopp, K. R., Alvarado, E. A., Kosaki, R. K., Paiano, M. O., Rentsch, P., Spalding, H. L., & Wade, R. M. (2025). Systematics and taxonomy of *Codium* (Bryopsidales, Chlorophyta) in the Hawaiian Islands: Description of six new species. *Journal of Phycology*. <https://doi.org/10.1111/jpy.70091>

### Dataset Files ([Data:](https://github.com/OCN-682-UH/Lim_Final_Project/tree/main/Data))

- `Codium_collection_data.csv` — Specimen collection records for the 118 sequenced specimens collected in Sherwood et al. (2025) (`Taxon`, `Authority`, `Type`, `Clade`, `Sherwood`, `BISH`, `Field`, `Location`, `Island`, `Date`, `Depth`, `Collector`, `Lat`, `Long`, `rbcL`, `tufA`).
- `Codium_dichotomous_key_data.csv` — Structured 17-couplet dichotomous key (`Couplet_ID`, `Description`, `Destination`) adapted from Sherwood et al. (2025).
- `Codium_glossary.csv` — Phycological terms and definitions (`Term`, `Definition`) to generate hover tooltips across the key tabs.
- `Codium_captions.csv` — Image filenames and descriptions (`Filename`, `Caption`) paired with reference photos in `Images`.
- `Codium_data_dictionaries.csv` — Data dictionary defining every column header across the four CSV files above.

------------------------------------------------------------------------

## Repository Structure

``` text
├── README.md
|
├── Data/
│   ├── Codium_captions.csv
│   ├── Codium_collection_data.csv
│   ├── Codium_data_dictionaries.csv
│   ├── Codium_dichotomous_key_data.csv
│   └── Codium_glossary.csv
|
├── Images/
|
├── rsconnect/connect.posit.cloud/weishen23
|
└── app.R
```

------------------------------------------------------------------------

## How to Reproduce the Primary Output

1.  Clone this repository with Git / RStudio to your local machine.

- In **RStudio**, go to **File → New Project → Version Control → Git**, paste this repository's URL (<https://github.com/OCN-682-UH/Lim_Final_Project.git>), and click **Create Project**.

- Or in a terminal/command prompt, run:

  ``` bash
  git clone https://github.com/OCN-682-UH/Lim_Final_Project.git
  cd Lim_Final_Project
  ```

2.  Install all required packages in R:

    ``` r
    install.packages(c("tidyverse", "here", "shiny", "bslib", "leaflet", "fontawesome", "knitr"))
    ```

3.  Launch the Shiny application from the R console (or click **Run App** in RStudio):

    ``` r
    shiny::runApp("app.R")
    ```

------------------------------------------------------------------------

## Steps That Cannot Be Automated

- **Dichotomous Key:** The dichotomous key couplets had to be manually created from morphological data in Sherwood et al. (2025) into `Codium_dichotomous_key_data.csv`, because extracting specific diagnostic morphological traits and creating step-by-step routing requires human judgment, as the complete dichotomous key is not included in the original paper.
- **Glossary Definitions:** The terms and definitions in `Codium_glossary.csv` were compiled manually using phycological background knowledge and general reference sources, as these definitions are not included in the original paper.
- **Reference Photo & Captions:** Each reference photo in `Images/` was manually cropped and named to match its exact species or couplet ID, and paired with manually written captions in `Data/Codium_captions.csv` so the app displays the right photo and description on each card.
