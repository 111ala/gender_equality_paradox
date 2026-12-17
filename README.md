# Gender-Equality Paradox Analysis (STEM vs. GII)

An exploratory data analysis and unsupervised machine learning project in **R** investigating the relationship between the **Gender Inequality Index (GII)** and the share of **female tertiary STEM graduates** across 10 countries (Sweden, Norway, Germany, Finland, Netherlands, Algeria, Tunisia, Albania, Oman, and Benin).

## Methodology
1. **Data Ingestion & Cleaning:** Pulls 5 live datasets from **Our World in Data / World Bank** APIs (Female STEM share, HDI, GDP per capita, Labor Force Participation, and Fertility Rate) and merges them with the **UNDP Human Development Report** GII Excel table (`HDR25_Statistical_Annex_GII_Table.xlsx`), dynamically selecting the latest available year per country.
2. **Statistical Testing:** Runs a **Pearson correlation test** (`r` and `p-value`) between GII and female STEM share, plus an **independent samples t-test** comparing countries above and below the median GII.
3. **Dimensionality Reduction & Clustering:** Scales all 6 socioeconomic indicators and applies **Principal Component Analysis (PCA)** and **K-Means clustering** (`k = 2`) to uncover structural groupings across countries.
4. **Visualizations:** Generates scatter plots with regression lines, boxplots, PCA biplots, scree plots, and convex cluster maps using `ggplot2` and `factoextra`.

## Repository Contents
* `GenderEquality.R` — Full analysis, statistical testing, and plotting script.
* `HDR25_Statistical_Annex_GII_Table.xlsx` — Included GII dataset table from the UNDP Human Development Report.
* **Generated Graphs (PDF):**
  * [GII vs. Female STEM Graduates (Scatter Plot)](./Rplot1.pdf)
  * [Female STEM Share by Inequality Group (Boxplot)](./Rplot2.pdf)
  * [K-Means Cluster Map](./Rplot3.pdf)
  * [PCA Biplot](./Rplot4.pdf)
  * [PCA Scree Plot](./Rplot5.pdf)

## How to Run
1. Install the required R packages:
   ```r
   install.packages(c("readr", "dplyr", "ggplot2", "jsonlite", "cluster", "factoextra", "readxl"))
