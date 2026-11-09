# Microclimate DataBase (MDB) -- Exploration Application

**Creators:** Rémy Beugnon, Bedassa Cheneka & Stijn Van de Vondel\
**Contact:** [remy.beugnon\@cefe.cnrs.fr](mailto:remy.beugnon@cefe.cnrs.fr){.email}

------------------------------------------------------------------------

The R script `6-MDB exploration app.R` implements an interactive **Shiny dashboard** for exploring the Microclimate DataBase (MDB) stored in PostgreSQL. It combines spatial visualization, relational filtering, summary statistics, interactive data tables, and export/report functions.

------------------------------------------------------------------------

### 🔧 **1. Setup and Database Connection**

- Loads `shiny`, `shinydashboard`, `dplyr`, `DBI`, `RPostgres`, `leaflet`, `DT`, `sf`, `rnaturalearth`, `countrycode`, and `shinyWidgets`.
- Establishes a PostgreSQL connection to the `MDB` database using the configured host, port, username, and password.
- Registers an `onStop()` handler to disconnect when the application stops.
- Defines the licence choices used in the interface.

**Configuration:** Replace the `XXX` placeholders in `dsn_hostname`, `dsn_port`, `dsn_uid`, and `dsn_pwd` with valid connection settings. Avoid committing credentials to version control.

------------------------------------------------------------------------

### 🗃️ **2. Read and Prepare Database Tables**

The application loads six PostgreSQL tables:

| Database table     | R object          | Purpose                               |
|--------------------|-------------------|---------------------------------------|
| `locations`        | `location_data`   | Geographic locations and elevations   |
| `sites`            | `site_data`       | Monitoring sites and their attributes |
| `experiments`      | `experiment_data` | Experiment descriptions               |
| `loggers`          | `loggers_data`    | Logger characteristics                |
| `meta_ts`          | `timeseries_data` | Climate time-series metadata          |
| `meta_veg_surveys` | `vegetation_data` | Vegetation survey metadata            |

- Converts coordinates and elevations to numeric values.
- Excludes records with invalid or non-finite geographic coordinates.
- Standardizes location country codes.
- Retrieves country boundaries from `rnaturalearth` and uses `sf` spatial joins to associate sites with countries.
- Assigns continents using `countrycode` and derives filter choices and numeric slider bounds from loaded records.

The app reads **time-series metadata** from `meta_ts`; it does not load the full `clim_ts` observations table in this script.

------------------------------------------------------------------------

### 🧭 **3. Dashboard Interface and Filters**

The `shinydashboard` interface contains two main tabs:

- **Map & Spatial Explorer:** summary counts and an interactive Leaflet map.
- **Data Tables:** filtered relational tables and a combined workbook export.

Sidebar controls include:

- **Locations:** continent, country, latitude, longitude, altitude, and site owner.
- **Temporal coverage:** time-series temporal resolution and start/end date range.
- **Design:** climate variable, experiment name, experimental manipulation, in-situ status, climate manipulation, and citizen-science indicators.
- **Experimental details:** logger type and age, sensor shielding, measurement accuracy, sensor height, and height range.
- **Additional options:** licence, vegetation-survey presence, and reset button.

**Important:** Several controls are displayed in the UI but are not applied in the current `filtered_sites()` reactive logic. The active filtering logic principally uses geography, site owner, experiment, logger type, climate variable, vegetation-survey presence, and spatial bounds. Do not assume all sidebar controls currently restrict the results.

------------------------------------------------------------------------

### 🔄 **4. Reactive Filtering and Linked Tables**

- **Cascading selections:** updates available countries, sites, experiments, logger types, and climate variables as related geographic or site selections change.
- **`filtered_sites()`:** central reactive filter for site records, linking experiments, loggers, time-series metadata, and vegetation-survey availability.
- **`filtered_locations()`:** filters location records geographically and, when relevant, matches them to selected sites using rounded coordinate pairs.
- **`filtered_experiments()`, `filtered_timeseries()`, `filtered_loggers()`, and `filtered_vegetation()`:** derive related records from the active site selection.
- **Summary boxes:** report counts of locations, sites, experiments, loggers, time-series metadata records, and vegetation surveys.

------------------------------------------------------------------------

### 🗺️ **5. Interactive Spatial Map**

- Initializes a Leaflet map with OpenStreetMap tiles.
- Displays country outlines from the Natural Earth spatial dataset.
- Plots filtered location and site markers with contextual popups.
- Site popups include site ID, owner ID, experiment ID, and habitat information.
- Refreshes map layers reactively as selections change.
- Hides location markers when a specific site is selected, emphasizing the chosen site.

------------------------------------------------------------------------

### 📊 **6. Interactive Data Tables and Downloads**

The **Data Tables** tab contains six tables: Locations, Sites, Experiments, Loggers, Time Series Metadata, and Vegetation Surveys.

- Uses `DT` to provide sorting, searching, per-column filters, and pagination.
- Offers copy, CSV, and Excel export buttons within each interactive table.
- The **Download All Filtered Data** button generates an `.xlsx` workbook using `openxlsx`, with one worksheet for each of the six filtered datasets.
- The workbook includes column filters and frozen header rows.

Although one code comment mentions CSV, the combined download handler actually generates an **Excel workbook** named `MDB_filtered_data_YYYYMMDD.xlsx`.

------------------------------------------------------------------------

### 📄 **7. Summary and Data-Request Reports**

The map interface provides two report-related actions:

- **Summary PDF:** prepares filtered data and selected inputs as parameters for `summary_report.Rmd` and attempts to render a PDF using R Markdown and LaTeX.
- **Ask for Data:** opens a form requesting the user's name, email, project name, and project summary, then provides a download action intended to render `submission_report.Rmd`.

Both report handlers expect their respective `.Rmd` templates to be present in the working directory. The script also uses a **Windows-specific MiKTeX executable path** for PDF compilation; this must be adapted to the host machine.

**Implementation caveat:** Some parameters in the report handlers reference input IDs that are not defined in the current interface. The report templates and input mappings need to be checked before PDF generation can be considered reliable.

------------------------------------------------------------------------

### ▶️ **8. Running the Application**

1.  Install the required R packages, including `openxlsx` and `rmarkdown` for the export/report features.
2.  Ensure PostgreSQL is accessible and contains the expected MDB tables and columns.
3.  Configure the database connection credentials.
4.  If PDF reporting is needed, provide `summary_report.Rmd` and `submission_report.Rmd` and configure a working LaTeX installation.
5.  Run `6-MDB exploration app.R` in R or RStudio. The script starts the application using `shinyApp(ui = ui, server = server)`.

The script loads its base tables when it starts. Changes made to the database after startup are not automatically reflected in those in-memory tables.

------------------------------------------------------------------------

### ⚠️ **9. Current Implementation Notes**

- The `renderUI` block for `output$summary` contains references such as `filteres_experiments()` and `count(id)` that may fail if that output is invoked; the displayed dashboard counts use separate `renderValueBox` functions.
- The reset button resets the main geography, site, experiment, logger, climate-variable, vegetation, and spatial-range controls, **not every sidebar input**.
- PDF report generation depends on external `.Rmd` files and machine-specific LaTeX configuration.
- The application is primarily an **exploration and metadata export tool**, not a database editing interface or an exporter of raw climate observations.

------------------------------------------------------------------------

### ✅ **In Summary**

The MDB Exploration App provides an interactive interface to **browse and filter PostgreSQL-hosted microclimate metadata**. It integrates a spatial map, linked site and experiment filters, dashboard counts, searchable tables, Excel exports, and report-generation workflows. Database access, export dependencies, and report-template configuration must be set up before deployment; several UI filters and report inputs also require further integration for full functionality.
