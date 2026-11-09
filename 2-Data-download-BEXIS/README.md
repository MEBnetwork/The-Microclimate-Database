# Microclimate DataBase (MDB) -- Download Data from BEXIS2

Creator: Rémy Beugnon, Bedassa Cheneka, Stijn Van de Vondel\
Contact: [remy.beugnon\@cefe.cnrs.fr](mailto:remy.beugnon@cefe.cnrs.fr)

------------------------------------------------------------------------

This script (`2-download-data-from-bexis.R`) identifies datasets belonging to the Microclimate DataBase (MDB) on the BEXIS2 platform and downloads their associated PDF reports and ZIP attachments.

The script also maintains a local tracking file to record the latest dataset identified and downloaded, allowing subsequent runs to avoid downloading previously retrieved files.

------------------------------------------------------------------------

### 🔧 **1. Setup and Connection**

- **Clears the R environment** before starting the workflow.
- **Loads the required R packages**:
  - `jsonlite` and `XML` / `xml2` for reading and parsing metadata.
  - `curl` for communicating with the BEXIS2 API and downloading attachments.
  - `tidyverse` for data manipulation and iteration.
- **Requests BEXIS2 credentials** interactively using `getPass::getPass()`.
- **Sets the local working directory** where tracking files and downloaded attachments will be stored. The directory must be specified in `setwd("")`.
- **Configures an HTTP handle** with authentication credentials for requests to the BEXIS2 API.

------------------------------------------------------------------------

### 🗂️ **2. Identify the Datasets**

- **Initializes the tracking file** (`processing-records.csv`) when required. Set `need.df.process = TRUE` to create it for the first time.
- The tracking file contains three fields:
  - `bexis.max`: highest MDB dataset identifier identified during the latest listing.
  - `downloaded`: highest dataset identifier whose ZIP attachment has been downloaded.
  - `processed`: processing-tracking field initialized to `0` (not updated elsewhere in this script).
- **Reads the tracking file** to retrieve the previous download state.
- **Retrieves dataset information** from the BEXIS2 API:
  - Dataset metadata from the Metadata endpoint.
  - Attachment information from the Attachment endpoint.
- **Examines each dataset's metadata** to extract its dataset identifier, DOI, project title, and attachment identifiers and names.
- **Filters the listing** to retain datasets belonging to the `MDB` project and having non-missing attachment names and identifiers.
- **Saves the filtered dataset listing** as `listing-bexis.csv`.
- **Updates `bexis.max`** with the maximum dataset identifier in the filtered listing and saves the tracking file.

------------------------------------------------------------------------

### 📥 **3. Download the Datasets**

The script downloads PDF reports and ZIP attachments associated with the filtered MDB dataset listing.

#### 📄 **PDF Reports**

- Selects attachments whose names contain `.pdf`.

- Skips PDF reports associated with dataset identifiers at or below the previously recorded `downloaded` value.

- Downloads the selected reports from the BEXIS2 Attachment API.

- Saves each report using the naming convention:

  `dataset-<dataset ID>_report.pdf`

#### 🗜️ **ZIP Attachments**

- Selects attachments whose names contain `.zip`.
- Skips ZIP attachments associated with dataset identifiers at or below the previously recorded `downloaded` value.
- Downloads the selected ZIP files from the BEXIS2 Attachment API.
- Uses the attachment name to distinguish the output filename:
  - Attachments whose names contain `BEXIS` are saved as `dataset-<dataset ID>_BEXIS.zip`.
  - Other ZIP attachments are saved as `dataset-<dataset ID>_data.zip`.
- Updates the `downloaded` field with the maximum dataset identifier in the ZIP listing and saves `processing-records.csv`.

------------------------------------------------------------------------

### 📁 **4. Files Created**

The script creates or updates the following local files in the working directory:

| File | Description |
|------------------------------------|------------------------------------|
| `processing-records.csv` | Tracks the latest identified and downloaded dataset identifiers. |
| `listing-bexis.csv` | Listing of MDB datasets with available attachment information. |
| `dataset-<dataset ID>_report.pdf` | Downloaded PDF report for a dataset. |
| `dataset-<dataset ID>_BEXIS.zip` | Downloaded ZIP attachment identified as a BEXIS archive. |
| `dataset-<dataset ID>_data.zip` | Other downloaded ZIP attachments. |

------------------------------------------------------------------------

### ⚙️ **5. Configuration and Execution**

Before running the script:

- Specify the local directory in `setwd("")`.
- Ensure that the required R packages are installed, including `getPass`.
- Ensure that valid BEXIS2 credentials are available when prompted.
- If running the script for the first time, set `need.df.process = TRUE` to create `processing-records.csv`. For subsequent runs, leave it as `FALSE` so the existing tracking information is read.

Run the script in an R session. The script connects to the BEXIS2 API, updates the MDB dataset listing, downloads eligible PDF and ZIP attachments, and updates the download-tracking file.

------------------------------------------------------------------------

### ⚠️ **6. Notes on Download Tracking**

- The download selection is based on the `downloaded` value in `processing-records.csv`.
- The script uses dataset identifiers to determine which attachments to download; it does not maintain a separate download record for each attachment.
- The `downloaded` value is updated using the maximum dataset identifier in the ZIP attachment listing.
- The `processed` field is initialized in the tracking file but is not used or updated by this script.
- The script filters for attachment names containing `.pdf` and `.zip`; other attachment types are not downloaded.

------------------------------------------------------------------------

### ✅ **In Summary**

This script automates the **identification and download of MDB datasets from BEXIS2**. It retrieves dataset metadata and attachment information through the BEXIS2 API, filters submissions belonging to the MDB project, downloads associated PDF reports and ZIP archives, and maintains a CSV-based tracking system to support incremental downloads.
