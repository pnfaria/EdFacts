# EdFacts K–12 State Performance Dashboard Using U.S. Department of Education Data (School Year 2021-22)
Interactive dashboard built with R + Shiny to explore K–12 educational indicators across U.S. states using EdFacts data from the U.S. Department of Education.  The goal of this project is to provide an accessible and transparent tool for educators, researchers, and policymakers who need clear insights into state‑level educational metrics.

---

## 1. Overview

The dashboard was designed to facilitate the examination of key educational indicators across U.S. states.  
It provides an accessible interface for researchers, educators, and policymakers interested in monitoring trends, comparing states, and contextualizing performance using standardized federal datasets.

The tool emphasizes:

- methodological transparency  
- reproducibility  
- accessibility for non‑technical users  
- alignment with open‑data principles

### 1.1 Dashboard Functionality

The dashboard provides:

- State and year selection
- Interactive visualizations (color‑blind friendly)
- U.S. map with thematic layers
- Downloadable filtered datasets
- Interactive tables (DT)
- Responsive layout for desktop and mobile

The interface was designed to support exploratory data analysis (EDA) while maintaining methodological clarity.

### 1.2 Access the dashboard: 

[HERE](https://d7h8rk-priscila-neves.shinyapps.io/dashboard-EdFacts/)

---

## 2. Data Source: EdFacts

All data used in this project originate from **EdFacts**, a federal initiative that centralizes K–12 administrative datasets from states, districts, and schools.
The dashboard relies **exclusively on publicly available EdFacts datasets**, released annually by the U.S. Department of Education.  
The project aims to contribute to the broader field of education data science by offering a transparent, reproducible, and methodologically rigorous interface for state‑level exploration.

The database includes information related to the School Year 2021-22. During this period, the U.S. Department of Education began reporting the EDFacts state assessment results through a new platform called ED Data Express. The EDC has compiled the assessment and participation datasets for public use into easily-downloadable data files.

EdFacts datasets include:

- assessment participation and proficiency  
- demographic indicators  
- enrollment counts  
- school and district characteristics  

These datasets are:

- **publicly accessible**  
- **non‑restricted**  
- **standardized across states**  
- **released annually**  

No confidential or personally identifiable information (PII) is used.

---

## 3. Data Acquisition and Processing

### 3.1 Download Procedure

EdFacts releases annual CSV files through publicly accessible URLs.  
The files used in this dashboard were downloaded directly from the official EdFacts portal.

### Repository structure

```
k12_Dashboard/
├── app.R
└── data/
    └── EDFacts_2022_State_math.csv
```

### 3.3 Packages

- Shiny
- janitor
- tidyverse
- DT
- bs4Dash
- bslib
- plotly

## 4. Data Cleaning

After download, the following steps were performed:

- Standardization of column names
- Conversion of data types (numeric, categorical, date formats)
- Harmonization of state identifiers using FIPS codes
- Removal of unused or redundant fields
- Structuring of datasets for efficient reactive use within Shiny
- All transformations were conducted using reproducible R scripts.

## Running the Application Locally

1. Install R and RStudio
2. Install the necessary packages In the R console, run:

```r
install.packages(c("shiny", "tidyverse", "janitor", "DT", "bs4Dash", "bslib", "plotly"))
```

3. Download the ZIP file of this repository directly from GitHub.
4. Open the project in RStudio. Go to File → Open Project.
5. Select the k12-Dashboard folder.
6. Open the file inside it called app.R.
7. Click Run App. The dashboard will open automatically in your browser

## Contact

Priscila Neves Faria, Ph.D.

Educator, Researcher and Data Scientist

LinkedIn: https://www.linkedin.com/in/priscila-neves-faria

