# Microclimate DataBase (MDB) -- Data Formatting for SQL

Creator: Rémy Beugnon, Bedassa Cheneka, Stijn Van de Vondel \
Contact: [remy.beugnon\@cefe.cnrs.fr](mailto:remy.beugnon@cefe.cnrs.fr)

------------------------------------------------------------------------

The Microclimate DataBase (MDB) stores submitted datasets on BEXIS2 and organizes their content into relational tables for subsequent integration into PostgreSQL.

This script (`3-data-formating for SQL.R`) reads locally downloaded, encrypted BEXIS ZIP archives, decrypts and reconstructs their R data, and formats the information into a list of data frames corresponding to MDB database tables. **It prepares data for SQL insertion but does not connect to PostgreSQL or insert records.**

------------------------------------------------------------------------

### 🔧 **1. Setup Environment**

- **Clears the R environment** with `rm(list = ls())`.
- **Loads R packages**: `tidyverse`, `trustedtimestamping`, `openssl`, and `lubridate` (`lubridate` is loaded twice in the script).
- Uses `readr`, `stringr`, and `dplyr` functionality for data import and transformation.

------------------------------------------------------------------------

### 📁 **2. Set Up the Local Storage Folder**

- Sets `data.path`, the directory containing the downloaded BEXIS archives and their listing. The supplied script leaves this path empty (`data.path = ""`), so it must be configured for the intended files.
- Reads `listing-bexis.csv`, produced by the preceding download script.
- Lists files in the local data directory and selects those whose filenames contain `BEXIS.zip`.

------------------------------------------------------------------------

### 🧩 **3. Format a Dataset for SQL**

The function `formate.dataset.to.sql(i, list.zip.files, listing.bexis, data.path)` processes one archive selected by its index `i`.

#### 🔐 **3.1. Identify and Decrypt the Dataset**

- Derives an AES decryption key by hashing a passphrase with `openssl::sha256()`.
- Extracts the BEXIS dataset ID from the archive name (`dataset-<ID>_BEXIS.zip`).
- Looks up the dataset DOI in `listing.bexis`.
- Unzips the archive, reads its RDS content, decrypts it with `openssl::aes_cbc_decrypt()`, decompresses the result with gzip, and deserializes the original R object.

**Configuration:** The script currently contains the placeholder `"ENCRYPETION KEY"`. Replace it with the appropriate passphrase for the encrypted archives.

#### 👥 **3.2. People and Contributions**

- **`people`**: Formats contributor names, email addresses, ORCID identifiers, BEXIS dataset ID, and SoilTemp update information.
- **`meta_st`**: Builds associations between people and time-series metadata, including contributor status; expands ranges of time-series IDs.
- **`survey_people`**: Prepares vegetation-survey contributor status when vegetation metadata and people records are available.

#### 🌍 **3.3. Locations, Experiments, and Sites**

- **`location`**: Formats longitude, latitude, elevation, and country code; removes duplicate rows.
- **`experiments`**: Formats experiment names, manipulation indicators, design, DOI, comments, and dataset IDs; removes duplicates.
- **`sites`**: Formats site identifiers, coordinates, habitat classifications, GPS accuracy, and comments. Uses `SITE_OWNER_ID` if available, otherwise `SITE_ID`; removes duplicates.

#### 🌡️ **3.4. Loggers and Climate Time Series**

- **`loggers`**: Formats logger codes, serial numbers, brands, types, ages, and comments.
- **`meta_ts`**: Formats sensor and measurement metadata, including shielding, measurement variables, units, accuracy, temporal resolution, sensor height, UTC offset, start/end dates, licence, and DOI. Converts date components to dates and cleans the sensor-length field into numeric values.
- **`clim_ts`**: Converts year, month, day, and time fields into UTC timestamps, and formats measured values and sensor identifiers.

#### 🌿 **3.5. Vegetation Surveys and Species**

- **`meta_vega`**: Prepares optional vegetation-survey metadata, including survey dates, plot size, survey methods, taxonomic references, licence, and DOI.
- **`veg_surveys_traits_data`**: Reshapes survey-level measurements into trait, unit, and value records. Supported traits include biomass, plant cover by layer, rock and bare-soil cover, LAI, species richness, vegetation height, and soil bulk density. Removes rows with missing numeric trait values.
- **`species_data`**: Prepares species names and comments when vegetation observations are present.
- **`species_traits_data`**: Formats species trait values and units, and adds presence, biomass, cover, LAI, and density measurements from vegetation observations. Removes rows with missing numeric trait values.

For optional vegetation inputs, the script assigns `NA` when the corresponding data are absent. It also uses helper functions to handle missing columns and some null or empty values.

#### 🏷️ **3.6. Record Tracking Fields**

- Adds BEXIS dataset identifiers to the prepared records.
- Initializes update-status fields to `"NO"`.
- Uses `9999` as a placeholder for certain flag identifiers, such as site, logger, time-series, and vegetation-survey flags.

------------------------------------------------------------------------

### 📦 **4. Assemble the SQL-Ready Data**

The function returns a named R list, `DATASETS`, containing the prepared data frames:

| List element              | Content                                    |
|---------------------------|--------------------------------------------|
| `people`                  | People and contributor metadata            |
| `location`                | Geographic locations                       |
| `experiments`             | Experimental metadata                      |
| `sites`                   | Site metadata                              |
| `loggers`                 | Logger metadata                            |
| `meta_ts`                 | Climate time-series metadata               |
| `clim_ts`                 | Climate time-series observations           |
| `meta_vega`               | Vegetation-survey metadata                 |
| `veg_surveys_traits_data` | Vegetation-survey trait measurements       |
| `species_data`            | Species records                            |
| `species_traits_data`     | Species trait measurements                 |
| `meta_st`                 | Time-series contributor associations       |
| `survey_people`           | Vegetation-survey contributor associations |

The list is returned in memory. **This script does not write formatted CSV files or upload the list to the SQL database.**

------------------------------------------------------------------------

### ▶️ **5. Load a dataset**

At the end of the script, the first matching archive is processed:

``` r
DATASETS = formate.dataset.to.sql(
  i = 1,
  list.zip.files,
  listing.bexis,
  data.path
)
```

Change `i` to select a different archive from `list.zip.files`. The required input files must be available, and the decryption passphrase must match the archive encryption.

------------------------------------------------------------------------

### ⚠️ **6. Implementation Notes**

- Formatting depends on the structure and field names of the deserialized BEXIS dataset.
- Optional vegetation sections may return `NA` rather than a data frame; downstream SQL-loading code should check these entries before insertion.
- The script does not perform database connection, referential-key resolution, or SQL insertion.
- The function processes one archive per call; the example call selects only the first archive.

------------------------------------------------------------------------

### ✅ **In Summary**

This script is a **data transformation stage between BEXIS2 downloads and the MDB PostgreSQL database**. It decrypts archived R datasets, standardizes people, site, experiment, logger, climate, vegetation, and species information, and returns structured data frames for subsequent database integration.
