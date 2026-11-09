# Microclimate DataBase (MDB) -- Push Datasets to PostgreSQL

Creator: Rémy Beugnon, Bedassa Cheneka, Stijn Van de Vondel \
Contact: [remy.beugnon\@cefe.cnrs.fr](mailto:remy.beugnon@cefe.cnrs.fr)

------------------------------------------------------------------------

The Microclimate DataBase (MDB) stores harmonized environmental observations and metadata in PostgreSQL, while original submissions are retained on BEXIS2.

This script (`4-push to SQL.R`) connects to the MDB PostgreSQL database, checks incoming formatted datasets against existing records, interactively handles potential duplicates, and inserts metadata and microclimate time-series observations. It uses the dataset-formatting function from *3-data-formatting for SQL.R*.

------------------------------------------------------------------------

### 🔧 **1. Setup and Database Connection**

- Loads `DBI`, `RPostgres`, `getPass`, `dplyr`, `geosphere`, `purrr`, `raster`, `stringr`, and `openssl`.
- Also calls `stringdist` within a matching function, so that package must be installed.
- Configures PostgreSQL connection settings (`dsn_database`, `dsn_hostname`, `dsn_port`, `dsn_uid`, `dsn_pwd`) and opens a connection using `DBI::dbConnect()` and `RPostgres::Postgres()`.

------------------------------------------------------------------------

### 🔎 **2. Matching and Duplicate Identification**

- `identify.fuzzy.matchs()` compares a supplied string with existing values using `agrep()`, ranks potential matches by edit-distance-based priority, and filters them by a minimum priority.
- `identify.fuzzy.multi()` compares several columns using Jaro–Winkler similarity from `stringdist`, averages the similarities, and returns matches above a specified threshold.
- Record-specific functions use names, identifiers, coordinates, DOIs, or sensor metadata to find potential duplicates before inserting records.
- Where matches are found, interactive prompts generally allow the operator to **add a new record**, **select an existing record**, or **request an update**. The update choices generally display instructions rather than performing SQL updates.

------------------------------------------------------------------------

### 🏷️ **3. Flag Table Initialization (Optional)**

- Setting `create.flags = TRUE` activates one-time loading of `flag-combination.csv`.
- Populates `site_flags`, `logger_flags`, `meta_ts_flags`, and `clim_ts_flags` using `sqlAppendTable()` and `dbExecute()`.
- Initializes flag descriptions as `NOT DEFINED`.
- By default, `create.flags = FALSE`, so this step is skipped.

------------------------------------------------------------------------

### 🗃️ **4. Populate the Database Tables**

#### 👥 **People**

- `push.person()` checks existing contributors using ORCID, full/coauthor name, surname, and primary or secondary email addresses.
- Creates a new contributor when no match is found; otherwise prompts for an operator decision.
- `push.people()` applies this process to all contributor records in a dataset.

#### 🌍 **Locations**

- `push.loc()` compares latitude and longitude rounded to four decimal places.
- Inserts locations with no matching coordinates; otherwise prompts the operator to reuse or update an existing location.
- `push.locations()` iterates over the location records.

#### 🧪 **Experiments**

- `push.exp()` identifies possible duplicates using experiment names and DOIs.
- Inserts new experiments or asks the operator to select an action for potential matches.
- `push.experiments()` processes all experiments.

#### 📍 **Sites**

- `push.site()` maps the experiment name to the corresponding database experiment ID.
- Compares sites using rounded coordinates and fuzzy matching of the owner's site identifier.
- Inserts new sites or requests operator review of potential matches.
- `push.sites()` processes the dataset's site records.

#### 🌡️ **Loggers**

- `push.logger()` compares logger owner identifiers and serial numbers against existing database records.
- Inserts new logger metadata or prompts the operator to resolve possible duplicates.
- `push.loggers()` applies the procedure to all loggers.

#### ⏱️ **Time-Series Metadata (`meta_ts`)**

- `push.meta.ts()` maps incoming site and logger identifiers to their database IDs and checks for matching time-series owner identifiers.
- A second matching implementation, `push.meta.ts_multi_column`, compares owner identifiers and sensor heights using multi-column similarity.
- `push.meta.ts.s()` iterates through records and, in its later definition, catches row-level errors and returns diagnostic information.
- The script contains two definitions of `push.meta.ts_multi_column`; the later definition replaces the earlier one, which affects its intended use.

#### 📈 **Climate Time Series (`clim_ts`)**

- `push.clim.ts()` is a row-by-row insertion function requiring operator confirmation.
- `push.clim.ts.bulk()` is the bulk-loading alternative used in the main workflow. It:
  - Requests confirmation before insertion.
  - Verifies that every climate sensor identifier is present among `meta_ts` owner identifiers.
  - Joins sensor identifiers to database `mts_id` values.
  - Renames the timestamp field to `cts_timestamp_utc`.
  - Removes rows already present based on `mts_id`, timestamp, and measured value.
  - Inserts the remaining records with `sqlAppendTable()` and `dbExecute()`.

------------------------------------------------------------------------

### 🧭 **5. Prepare and Validate a Dataset**

- Specifies local data paths and sources a separate script containing `formate.dataset.to.sql()`.
- Reads `listing-bexis.csv` and identifies downloaded `_BEXIS.zip` files.
- Loads a selected dataset into the `DATASETS` list using `formate.dataset.to.sql()`.
- Reads a digital elevation model (DEM) raster and defines `get_nearest_alt()` to estimate missing elevation from the nearest raster cell using Haversine distance.
- Checks whether the dataset's BEXIS identifier already appears in selected PostgreSQL tables.
- Performs diagnostic checks for duplicate time-series owner IDs and consistency between sensor identifiers in `clim_ts` and `meta_ts`.
- Replaces missing logger brand, type, and serial-number values with the string `NA`.
- Rounds site coordinates and formats climate timestamps in UTC before insertion.

------------------------------------------------------------------------

### 🚀 **6. Execute Database Insertion**

The main workflow processes tables in this order:

1.  `people` — contributor records.
2.  `locations` — geographic coordinates and elevations.
3.  `experiments` — experiment metadata.
4.  `sites` — experimental sites.
5.  `loggers` — logger information.
6.  `meta_ts` — time-series metadata.
7.  `clim_ts` — microclimate observations.

Climate observations are submitted in batches of `500000` rows. The current loop starts at row `13500001`, reflecting a manually configured continuation point rather than a complete first-run import.

------------------------------------------------------------------------

### ⚙️ **7. Configuration and Execution Notes**

Before executing, verify the PostgreSQL credentials, the local download directory, the sourced formatting-script filename, the DEM raster path, and the selected dataset index `i`.

The source code currently references `source("4-data-formating for SQL.R")`; ensure this points to the actual formatting script in your project. The DEM path is an absolute Windows path and must be adapted to the running environment. The script also uses `i` before setting `i = 1` in the dataset-loading section, so initialize the index before those statements if executing from a clean R session.

**Important implementation limitations:**

- The script performs real SQL insertions and requires interactive input; review the target database and back it up before running.
- The apparent update options in the duplicate-resolution prompts do not implement database updates.
- The row-by-row `push.clim.ts()` assigns a sampled `mts_id`; the bulk function instead uses sensor-ID matching and is the function called by the main workflow.
- `push.meta.ts.s()` has two definitions; the later one replaces the first and catches insertion errors, which should be reviewed before downstream operations rely on complete results.
- The bulk importer matches sensors by owner ID and removes duplicates using three fields. Ambiguous sensor identifiers and duplicate rows should be reviewed before insertion.
- The batch start index must be adjusted to the intended import range; the code does not automatically derive a restart position from a tracking file.
- Although the formatting script prepares vegetation-related data, this push script does not contain a corresponding main-workflow insertion sequence for vegetation tables.

------------------------------------------------------------------------

### ✅ **In Summary**

This script provides an **interactive PostgreSQL ingestion workflow for MDB datasets**, combining record matching, duplicate review, geospatial enrichment, metadata insertion, sensor-ID validation, and batched climate time-series loading. It is designed to connect formatted BEXIS2 submissions to the relational MDB schema, with manual configuration and operator review required before production use.
