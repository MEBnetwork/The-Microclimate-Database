<a id="readme-top"></a>

<!-- PROJECT SHIELDS -->
[![Contributors](https://img.shields.io/github/contributors/MEBnetwork/The-Microclimate-DataBase.svg?style=for-the-badge)](https://github.com/MEBnetwork/The-Microclimate-DataBase/graphs/contributors)
[![Forks](https://img.shields.io/github/forks/MEBnetwork/The-Microclimate-DataBase.svg?style=for-the-badge)](https://github.com/MEBnetwork/The-Microclimate-DataBase/network/members)
[![Stargazers](https://img.shields.io/github/stars/MEBnetwork/The-Microclimate-DataBase.svg?style=for-the-badge)](https://github.com/MEBnetwork/The-Microclimate-DataBase/stargazers)
[![Issues](https://img.shields.io/github/issues/MEBnetwork/The-Microclimate-DataBase.svg?style=for-the-badge)](https://github.com/MEBnetwork/The-Microclimate-DataBase/issues)
[![MIT License](https://img.shields.io/github/license/MEBnetwork/The-Microclimate-DataBase.svg?style=for-the-badge)](https://github.com/MEBnetwork/The-Microclimate-DataBase/blob/main/LICENSE)

<!-- PROJECT LOGO -->
<br />

<div align="center">
  <a href="https://github.com/MEBnetwork/The-Microclimate-DataBase">
    <img src="image/logo.png" alt="MDB Logo" width="200" height="126"/>
  </a>
  <h2 align="center">The Microclimate DataBase</h2>
  <p align="center">
    The Microclimate DataBase (MDB) is the core data source for the MEB Network.
    It currently consists of over 100,000 time series from more than 100 countries
    across the globe, submitted by more than a thousand data contributors.
    This repository contains all the scripts that handle the data workflow,
    from data owner submission to interactive exploration in the database.
    <br /><br />
    <a href="https://github.com/MEBnetwork/The-Microclimate-DataBase"><strong>Explore the docs »</strong></a>
    <br /><br />
    <a href="https://github.com/MEBnetwork/The-Microclimate-DataBase/issues/new?labels=bug&template=bug-report---.md">Report Bug</a>
    ·
    <a href="https://github.com/MEBnetwork/The-Microclimate-DataBase/issues/new?labels=enhancement&template=feature-request---.md">Request Feature</a>
  </p>
</div>

<!-- TABLE OF CONTENTS -->
<details>
  <summary>Table of Contents</summary>
  <ol>
    <li><a href="#about-the-project">About The Project</a></li>
    <li><a href="#data-pipeline">Data Pipeline</a></li>
    <li><a href="#getting-started">Getting Started</a></li>
    <li><a href="#usage">Usage</a></li>
    <li><a href="#roadmap">Roadmap</a></li>
    <li><a href="#license">License</a></li>
    <li><a href="#contact">Contact</a></li>
    <li><a href="#acknowledgments">Acknowledgments</a></li>
  </ol>
</details>

<!-- ABOUT THE PROJECT -->
## About The Project

<div align="center">
  <a href="https://github.com/MEBnetwork/The-Microclimate-DataBase">
    <img src="image/Data-processing-pipeline.png" alt="Data Processing Pipeline" width="1050"/>
  </a>
</div>

The MDB uses a dual storage system:

1. **BEXIS2 Platform** stores submitted datasets in their original format for long-term preservation.
2. **PostgreSQL Database** compiles and structures the data to allow integration, querying, and accessibility across submissions.

This repository contains a series of folders representing the main steps of the data pipeline:

<p align="right">(<a href="#readme-top">back to top</a>)</p>

<!-- DATA PIPELINE -->
## Data Pipeline

### 0-SQL-database-creation
Creates the PostgreSQL database structure and 20+ related tables (locations, experiments, loggers, time series metadata, flags, etc.) using R and PostgreSQL. Includes tools for visualizing the database schema. See [`0-SQL-database-creation/`](0-SQL-database-creation/).

### 1-Data-control
The **mebr app** (R package + Shiny front-end, v0.9.103) checks and prepares microclimate data submissions for upload to BEXIS. It validates submitted data against MDB quality criteria, reports issues with suggestions for fixes, and builds the submission package (PDF report, review workbook, encrypted archive). Can be run as a Docker container. See [`1-Data-control/`](1-Data-control/).

### 2-Data-download-BEXIS
Identifies MDB datasets on the BEXIS2 platform via its API and downloads their associated PDF reports and ZIP attachments. Maintains a local tracking file to avoid re-downloading previously retrieved files. See [`2-Data-download-BEXIS/`](2-Data-download-BEXIS/).

### 3-Data-formating-to-SQL
Reads locally downloaded, encrypted BEXIS ZIP archives, decrypts and reconstructs their R data, and formats the information into data frames corresponding to MDB database tables. Prepares data for SQL insertion without connecting to PostgreSQL. See [`3-Data-formating-to-SQL/`](3-Data-formating-to-SQL/).

### 4-Data-push-SQL
Connects to the MDB PostgreSQL database, checks incoming formatted datasets against existing records, interactively handles potential duplicates using fuzzy matching, and inserts metadata and microclimate time-series observations. See [`4-Data-push-SQL/`](4-Data-push-SQL/).

### 5-Data-reprocessing
Reserved for data reprocessing workflows (to be added). See [`5-Data-reprocessing/`](5-Data-reprocessing/).

### 6-ShinyApp-exploration
Shiny application for interactive exploration of the MDB, including fixed report workflows with PDF generation (summary and submission reports). Credentials are configured via environment variables. See [`6-ShinyApp-exploration/`](6-ShinyApp-exploration/).

<p align="right">(<a href="#readme-top">back to top</a>)</p>

<!-- GETTING STARTED -->
## Getting Started

### Prerequisites

The entire pipeline was built in **R** and **PostgreSQL**. The data control app (step 1) also requires **Docker**.

### Installation

This pipeline is free to reuse. Clone the repository to run the different scripts on your server:

```bash
git clone https://github.com/MEBnetwork/The-Microclimate-DataBase.git
cd The-Microclimate-DataBase
```

Each pipeline step has its own README with detailed instructions. Start with [`0-SQL-database-creation/`](0-SQL-database-creation/) to set up the database, then follow the numbered folders in order.

<p align="right">(<a href="#readme-top">back to top</a>)</p>

<!-- USAGE -->
## Usage

The typical workflow follows the numbered pipeline steps:

1. **Create the database** with `0-SQL-database-creation/`
2. **Submit and validate data** via the mebr app in `1-Data-control/`
3. **Download submissions** from BEXIS with `2-Data-download-BEXIS/`
4. **Format data for SQL** with `3-Data-formating-to-SQL/`
5. **Push to PostgreSQL** with `4-Data-push-SQL/`
6. **Explore the database** with the Shiny app in `6-ShinyApp-exploration/`

Each folder contains a dedicated `README.md` with detailed usage instructions.

<p align="right">(<a href="#readme-top">back to top</a>)</p>

<!-- ROADMAP -->
## Roadmap

- [ ] Add data reprocessing workflows (step 5)
- [ ] Add vegetation data processing
- [ ] Add connection to other related databases

See the [open issues](https://github.com/MEBnetwork/The-Microclimate-DataBase/issues) for a full list of proposed features and known issues.

### Top contributors
<a href="https://github.com/MEBnetwork/The-Microclimate-DataBase/graphs/contributors">
  <img src="https://contrib.rocks/image?repo=MEBnetwork/The-Microclimate-DataBase" alt="Contributors"/>
</a>

<p align="right">(<a href="#readme-top">back to top</a>)</p>

<!-- LICENSE -->
## License

Distributed under the MIT License. See [`LICENSE`](LICENSE) for more information.

<p align="right">(<a href="#readme-top">back to top</a>)</p>

<!-- CONTACT -->
## Contact

### MEB Network

- Email: [MEB-Network@outlook.com](mailto:MEB-Network@outlook.com)
- BlueSky: [@mebnetwork.bsky.social](https://bsky.app/profile/mebnetwork.bsky.social)
- Website: <https://meb-network.com/>

<p align="right">(<a href="#readme-top">back to top</a>)</p>

<!-- ACKNOWLEDGMENTS -->
## Acknowledgments

The Microclimate DataBase is made possible by the contributions of over a thousand data contributors worldwide and the MEB Network team.

<p align="right">(<a href="#readme-top">back to top</a>)</p>
