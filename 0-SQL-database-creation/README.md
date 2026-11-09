# Microclimate DataBase (MDB) -- Database Structure Creation

Creator: Rémy Beugnon, Bedassa Cheneka, Stijn Van de Vondel Contact: [remy.beugnon\@cefe.cnrs.fr](mailto:remy.beugnon@cefe.cnrs.fr)

------------------------------------------------------------------------

The Microclimate DataBase (MDB) uses a dual storage system:

1.  **BEXIS2 Platform** -- stores submitted datasets in their original format for long-term preservation.\
2.  **PostgreSQL Database** -- compiles and structures the data to allow integration, querying, and accessibility across submissions.

This script (`0-1-database-creation.R`) creates the SQL database structure and tables using R and PostgreSQL. It also includes tools for visualizing the database schema at the end of the script.

------------------------------------------------------------------------

### 🔧 **1. Setup and Connection**

- **Loads required R libraries** for database interaction and visualization.
- **Prompts for database credentials** (placeholders used).

------------------------------------------------------------------------

### 🗃️ **2. Table Cleanup (Optional)**

- **Lists existing tables** and prompts the user:
  - If the user chooses to drop existing tables (`true/yes`), all are deleted using `DROP TABLE ... CASCADE`.

------------------------------------------------------------------------

### 🧱 **3. Database Schema Creation**

- **Creates 20+ related tables** to store structured information across several themes:

#### 🌍 **Location & Experiment Metadata**

- `locations`, `experiments`, `site_flags`, `sites`

#### 🔧 **Logger & Time Series Metadata**

- `logger_flags`, `loggers`, `meta_ts_flags`, `meta_ts`, `meta_ts_people`

#### 🌿 **Vegetation Metadata**

- `meta_veg_surveys`, `species_flags`, `species`, `species_traits_flags`, `species_traits`
- `veg_surveys_flags`, `veg_surveys_traits`, `survey_people`

#### 👥 **People and Contributions**

- `people`, `survey_people`, `meta_ts_people`

#### 🌡️ **Climate Time Series**

- `clim_ts_flags`, `clim_ts`

------------------------------------------------------------------------

### 🔐 **4. Permissions**

- Grants **full access (`GRANT ALL`)** on all tables to a user role named `"editors"`.

------------------------------------------------------------------------

### 📊 **5. Database Visualization**

- Uses `datamodelr`, `DiagrammeR`, and `rsvg` to:
  - **Generate a data model** from the schema.
  - **Categorize tables** into logical segments (e.g., People, Metadata, Microclimate, Vegetation).
  - **Create and export a graph** showing relationships as `PNG` and `SVG` images.

------------------------------------------------------------------------

### ✅ **In Summary**

This script is a full **database setup and visualization pipeline** for a **research-grade environmental data system**, handling everything from schema design to access control and graphical representation.
