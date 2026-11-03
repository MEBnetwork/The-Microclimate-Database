# MEBR Application – Deployment and Installation Guide

## 1. Overview

This repository provides the deployment instructions and configuration information for the **MEBR application** (version `v0.9.103`).

The application is distributed as a pre-built Docker image, allowing it to be deployed on any machine with Docker installed, without requiring a separate installation of R, the application dependencies, or the geospatial libraries.

The application allows users to upload, validate, and process data submissions, and subsequently generate submission packages containing the processed data and associated reports.

### Distribution files

**Docker image:**

- SHA-256 checksum: `82f0f35c181c6d1328fcdeaefd71939d482828af30dda46f032020dbc1aa1692`
- Image size: approximately 1.8 GB.
- Image tag: `mebr-app:d4736e0`.

---

## 2. Docker image contents

The Docker image contains the complete runtime environment and all components required to run the application.

### Base environment

| Component | Version / Description |
|---|---|
| Base image | `rocker/geospatial:4.4.1` |
| Operating system | Ubuntu 22.04.5 LTS |
| R | 4.4.1 |
| GDAL | 3.4.1 |
| GEOS | 3.10.2 |
| PROJ | 8.2.1 |
| Pandoc | 3.5 |
| RStudio Server | Included in the base image (not used by the application) |

The image also includes the general R packages provided by the base image, as well as the additional R packages required by MEBR.

### Application components

The image contains:

- Installed MEBR application (`v0.9.103`).
- R code backend.
- PDF report templates.
- Column schema workbooks defining accepted columns and values.
- Application logo and colour settings.
- Lookup tables, including country elevations, time zones, and habitat types.
- A simulated example input file.
- LaTeX and ZIP utilities required for PDF report generation and downloadable archives.
- Application startup configuration.

The application starts on port `8080`.

---

## 3. System requirements

The following resources are recommended for deployment.

| Resource | Requirement |
|---|---|
| Container runtime | Docker |
| CPU | Minimum 4 cores |
| Memory | Recommended 32 GB RAM |
| Disk space | Approximately 50 GB free |
| Application port | 8080 (HTTP) |
| Log directory | `/logs` inside the container |

### Memory requirements

Memory consumption depends on the size and complexity of the uploaded files.

- Small files typically require less than 1 GB.
- Larger files may require 10–25 GB or more.
- Each validation or processing task runs in its own process. Consequently, concurrent large tasks have additive memory requirements.

Before processing a submission, the application estimates its expected memory requirements and displays a warning when necessary.

A container memory allocation of 32 GB is recommended. Additional memory may be beneficial for larger submissions.

**Note:** The current deployment configuration is designed for a single VM. Horizontal scaling across multiple VMs is not currently supported by the provided setup.

---

## 4. Installation and deployment

### 4.1. Load the Docker image

Download the Docker image and place it in the deployment directory.

Load the image using:

```bash
docker load -i mebr-app_d4736e0.tar.gz
```

### 4.2. Configure the environment

Copy the environment template:

```bash
cp settings.env.template settings.env
```

Edit `settings.env` if any application settings need to be customized.

See [Section 5 – Configuration](#5-configuration) for details.

### 4.3. Define the application startup command

Define the R startup command:

```bash
RCMD="options(mebr.preflight_budget_gib = 32, mebr.temp_sweep_min_age_min = 0); mebr::mdb_run_app(host = '0.0.0.0', port = 8080, launch.browser = FALSE)"
```

This command:

- Sets the memory budget for an individual data check to 32 GiB.
- Removes leftover temporary files from previous runs when the application starts.
- Starts the MEBR application on port `8080`.
- Makes the application accessible from within the Docker network.
- Prevents automatic browser launching.

The temporary-file cleanup setting is appropriate for a deployment running a single application instance.

### 4.4. Start the Docker container

Run the following command:

```bash
docker run -d \
  --name mebr-app \
  --restart unless-stopped \
  -p 127.0.0.1:8080:8080 \
  --memory=32g \
  --memory-swap=32g \
  --env-file settings.env \
  -v mebr-logs:/logs \
  mebr-app:d4736e0 \
  R -q -e "$RCMD"
```

#### Explanation of the Docker parameters

| Parameter | Description |
|---|---|
| `-d` | Runs the container in detached mode. |
| `--name mebr-app` | Assigns the container the name `mebr-app`. |
| `--restart unless-stopped` | Automatically restarts the container unless it has been explicitly stopped. |
| `-p 127.0.0.1:8080:8080` | Publishes port 8080 on the host's loopback interface only. |
| `--memory=32g` | Limits container memory to 32 GB. |
| `--memory-swap=32g` | Prevents additional swap allocation beyond the configured memory limit. |
| `--env-file settings.env` | Loads the application environment variables. |
| `-v mebr-logs:/logs` | Mounts a persistent Docker volume for application logs. |
| `mebr-app:d4736e0` | Specifies the Docker image and version tag. |

**Important:** The application is bound to the host's loopback interface. It should therefore be accessed through a web server configured as a reverse proxy (see [Section 6](#6-web-server-and-reverse-proxy)).

### 4.5. Verify the application startup

Wait a few seconds after starting the container, then inspect its logs:

```bash
docker logs mebr-app
```

A successful startup should end with a message similar to:

```text
Listening on http://0.0.0.0:8080
```

The application should then be accessible locally through:

```text
http://localhost:8080
```

In the production deployment, users should access it through the configured HTTPS web server.

---

## 5. Configuration

Application settings are defined in `settings.env`, based on the supplied `settings.env.template`.

All environment variables are optional and have defaults.

| Variable | Description |
|---|---|
| `MEBR_BEXIS_PASSPHRASE` | Passphrase used for the encrypted submission package. Its purpose is to prevent accidental modification or tampering with data after processing. |
| `MEBR_APP_LOG_FILE` | Optional file receiving application log entries, e.g. `/logs/mebr-app.log`. This allows logs to persist when the container is replaced. |
| `MEBR_TEMP_ROOT` | Root directory for temporary files. Default: `/tmp/mebr`. |
| `MEBR_APP_YOUR_FILE` | Controls the availability of the corresponding application feature. |
| `MEBR_APP_TS_PLOTS_AT_CHECK` | Controls the availability of time-series plots during the checking process. |
| `MEBR_APP_ASYNC_PEEK` | Enables asynchronous file inspection for memory estimation. This runs in a separate short-lived process to keep the application responsive for other users. |

The last three settings allow certain application features to be enabled or disabled without rebuilding the Docker image.

The supplied defaults can generally be retained unless specific deployment requirements dictate otherwise.

---

## 6. Web server and reverse proxy

The MEBR application communicates over plain HTTP and does not provide HTTPS encryption itself.

For a public deployment, it is therefore recommended to place a web server in front of the Docker container.

The web server should:

1. Handle HTTPS connections and manage the SSL/TLS certificate.
2. Forward incoming requests to the application on `127.0.0.1:8080`.
3. Ensure that the Docker application port is not directly accessible from the public internet.

### Reverse proxy requirements

The web server configuration must support the following:

| Requirement | Description |
|---|---|
| HTTPS | TLS termination should be handled by the web server. |
| WebSockets | WebSocket connections must be supported to maintain user sessions. |
| Upload size | Allow uploads of at least 100 MB. The application itself rejects larger files. |
| Request timeouts | Allow sufficiently long read and idle timeouts. Processing large files can take several minutes without sending data. A timeout of approximately 60 minutes is recommended. |
| Session persistence | Use a single application instance or sticky sessions. A user's session is maintained within a single container, so requests belonging to that session must consistently reach the same instance. |

---

## 7. Customizing application limits

Several application parameters can be adjusted to match the available server resources and deployment requirements.

The following values represent the current recommended defaults:

| Parameter | Default | Description |
|---|---:|---|
| `mebr.preflight_budget_gib` | 32 GiB | Memory budget for an individual data check. Should correspond to the container memory limit. |
| `max_upload_mb` | 100 MB | Maximum permitted upload size. |
| `mebr.app_peek_max_concurrent` | 2 | Maximum number of simultaneous file-inspection operations. |
| `max_run_minutes` | 45 minutes | Maximum execution time for a check or submission-package build. |

These parameters are configured in the R startup command (`RCMD`).

### Example: Deployment with 64 GB memory

For a server with additional memory resources, the configuration can be adjusted as follows:

```bash
RCMD="options(mebr.preflight_budget_gib = 64, mebr.temp_sweep_min_age_min = 0, mebr.app_peek_max_concurrent = 2); mebr::mdb_run_app(host = '0.0.0.0', port = 8080, launch.browser = FALSE, max_upload_mb = 100, max_run_minutes = 45)"
```

The corresponding Docker memory limit must also be updated:

```bash
--memory=64g --memory-swap=64g
```

**Important:** The memory budget and Docker memory limit should be configured consistently. The available memory must also account for the application itself and concurrent processing tasks.

The upload-size setting must be consistent with the upload limit configured on the reverse proxy.

---

## 8. Application testing

After deployment, the application can be tested using the supplied simulated example file, `ExamplePass.xlsx`.

### 8.1. Open the application

Navigate to the application through the configured web server.

Check that the application footer displays:

```text
v0.9.103
```

### 8.2. Validate the example submission

1. Upload `ExamplePass.xlsx`.
2. Click **Check my submission**.
3. Wait for the validation process to complete.

### 8.3. Build a submission package

To test the package-generation functionality:

1. When asked about the Major findings, select **Build as it is**.
2. Navigate to the **Review** tab.
3. Select **Centimetres** for the sensor heights.
4. Click **Build submission package**.
5. Wait for the package to be generated.
6. Confirm that the application offers the generated package for download.

A successful test confirms that the application can validate an input file, process the submission, generate the PDF report, and produce a downloadable submission package.

### 8.4. Verify application logs

The application log is stored in the configured location:

```text
/logs/mebr-app.log
```

After a successful test, the log should contain:

- One `[mebr-peek]` entry, corresponding to the asynchronous file inspection and memory estimation.
- Two `[mebr-run]` entries associated with the same `ref=` identifier.

These entries provide a basic indication that the file inspection, validation, and package-generation workflows have executed successfully.

The logs contain one line per event, including:

- A reference identifier.
- The processing verdict.
- Execution time.
- Memory usage.

They do not contain filenames or uploaded data.

---

## 9. Updating the application

New application versions are distributed as updated Docker images.

To update an existing deployment:

1. Obtain the new Docker image.
2. Load the new image:

```bash
docker load -i mebr-app_NEW_VERSION.tar.gz
```

3. Remove the existing container:

```bash
docker rm -f mebr-app
```

4. Start the new container using the same `docker run` command, updating the image tag to match the new version.

For example:

```bash
mebr-app:NEW_VERSION
```

The named Docker volume `mebr-logs` persists independently of the container, so application logs remain available after container replacement.

The existing `settings.env` file can also be reused, unless the new application version introduces additional configuration requirements.

---

## 10. Troubleshooting

### Application does not start

Inspect the container logs:

```bash
docker logs mebr-app
```

Check that the image was loaded correctly, the startup command is valid, and the required resources are available.

### Application is not accessible

Verify that the container is running:

```bash
docker ps
```

Check that port `8080` is correctly published and that the reverse proxy forwards requests to the correct address.

### Processing fails due to memory limitations

Check the available container memory and the configured `mebr.preflight_budget_gib` value.

Large submissions and concurrent processing tasks may require additional memory.

### Uploads fail

Check the upload-size restrictions configured both in the application and in the reverse proxy.

The web server must allow uploads of at least 100 MB.

### User session is interrupted

Verify that WebSockets are enabled and that the reverse proxy has sufficiently long connection and idle timeouts.

Also ensure that requests from the same user session consistently reach the same application instance.

---

## 11. Support and further information

The Docker image and configuration provided with this repository are intended to facilitate deployment in an existing server infrastructure.

Deployment parameters can be adjusted to meet specific infrastructure, security, and resource requirements.

For questions, deployment assistance, or modifications needed to accommodate a particular server environment, please contact the application maintainer.