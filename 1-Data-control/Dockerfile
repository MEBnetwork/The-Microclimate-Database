# =============================================================================
# Dockerfile: the submission check app for the MDB (the Microclimate DataBase
# from the MEB Network), based on the mebr R package, as a self-contained
# (Docker) image.
#
# The image is "version X of the app": it pins the R version (the base tag), the
# stack of geospatial tools (GDAL / GEOS / PROJ) and pandoc (text conversion for
# PDF report generation), with the required R packages installed on top (a dated
# snapshot). It runs the same on any machine with Docker, e.g., a laptop or a
# server.
#
#   Build (from this directory):  docker build --platform linux/amd64 -t mebr-app .
#   Run:                          docker run --rm -p 8080:8080 mebr-app
#   Open:                         http://localhost:8080
#
# The first build pulls a large base image (rocker/geospatial) and
# compiles/installs packages, so it can take 20-30 minutes; later builds reuse
# the cached layers.
# =============================================================================

# The rocker/geospatial base image contains R 4.4.1, the geo system libraries,
# and pandoc already set up.
#
# Pinned by digest, not just the 4.4.1 tag: the tag can be re-pushed, which
# would silently change the base packages and the GDAL/GEOS/PROJ versions that
# drive the geo validators. The digest freezes the exact base we developed and
# tested the app on, so a rebuild should always reproduce the same findings. To
# move to a newer base deliberately, the tag and the digest both need to be
# updated.
FROM rocker/geospatial:4.4.1@sha256:48dad9dc0917ffae05955b6d8c20edc90b32a885ead97bf8ef84153d5620832d

# System tools the app still needs on top of the base: xelatex to render the PDF
# report, and a zip tool to build the download archives.
#
# `texlive-plain-generic` carries ulem.sty (kableExtra loads it for
# struck-through cells); ulem is a "generic" TeX package, so it is not in
# texlive-latex-extra where the rest of the kableExtra dependencies live.
#
# `lmodern`: the R Markdown default template loads lmodern.sty, and on Ubuntu
# (as on Debian) that .sty lives in its own package. The fonts in
# texlive-fonts-recommended do not carry it. Without it, every PDF render fails
# with "File `lmodern.sty' not found". The run catches that error and records it
# as a warning, so it still reports PASS but cannot produce a PDF report.
RUN apt-get update && apt-get install -y --no-install-recommends \
        texlive-xetex texlive-fonts-recommended texlive-latex-recommended \
        texlive-plain-generic \
        lmodern \
        zip \
    && rm -rf /var/lib/apt/lists/*

# Pin every package we add to a dated Posit Package Manager snapshot (binary,
# matched to the base's Ubuntu release) so a rebuild resolves the same versions.
# Change this one date to move the whole added-package set forward together.
RUN . /etc/os-release && \
    echo "options(repos = c(CRAN = 'https://packagemanager.posit.co/cran/__linux__/${VERSION_CODENAME}/2024-08-01'))" \
      >> /usr/local/lib/R/etc/Rprofile.site

WORKDIR /build

# --- Dependency layer -------------------------------------------------------
# Only DESCRIPTION is copied here, on purpose. The dependency install below is
# the expensive part of the build (20-30 minutes), and Docker invalidates a
# layer's cache when any file it copied changes. If we copied the whole package
# first, editing one line in R/ would throw away the entire dependency install
# and rebuild it from scratch. Keyed on DESCRIPTION alone, the cache survives
# every source edit and is only rebuilt when the declared dependencies change.
COPY DESCRIPTION /build/mebr/DESCRIPTION

# Required dependencies (Imports) + the app's own runtime packages come first.
# The two GitHub packages after them are installed if possible: if fetching them
# fails, the build still goes on. plotbiomes draws the Whittaker biome plot in
# the report. rnaturalearthhires gives the detailed (1:10M) country borders that
# the geolocation check uses. Without it, the check falls back to coarser
# (1:50M) borders and can raise false flags near complex borders.
RUN R -q -e "install.packages('remotes')" && \
    R -q -e "remotes::install_deps('/build/mebr', dependencies = c('Depends','Imports','LinkingTo'))" && \
    R -q -e "install.packages(c('shiny','bslib','DT','callr','ps','zip','rmarkdown','knitr'))" && \
    R -q -e "tryCatch(remotes::install_github(c('valentinitnelav/plotbiomes','ropensci/rnaturalearthhires'), upgrade = 'never'), error = function(e) message('optional GitHub packages skipped: ', conditionMessage(e)))"

# --- Branding packages, from a newer snapshot -------------------------------
# Full MEB branding (palette + Montserrat / Libre Baskerville, via
# inst/app/_brand.yml) needs bslib >= 0.9 and the brand.yml package. Neither
# exists in the 2024-08-01 CRAN snapshot set further up, which all the other
# packages come from: brand.yml had not been released, and that snapshot's bslib
# is 0.8.0. A best-effort install from that snapshot would always fail without
# notice, and the app would then fall back to inline colours without its fonts.
# The check below stops the build instead.
#
# Taking these from a newer snapshot does not weaken the reproducibility rule.
# That rule exists to freeze what decides a data submission verdict: the R
# version, the geospatial stack (GDAL / GEOS / PROJ) and the validators'
# dependencies. bslib, brand.yml, sass and htmltools render the front-end and do
# not interact with any software that decides the verdict. They cannot move a
# finding or a flagged row. They are pinned to their own dated snapshot for the
# same reason as everything else: so a rebuild resolves the same versions.
RUN . /etc/os-release && \
    R -q -e "install.packages(c('bslib','brand.yml'), repos = 'https://packagemanager.posit.co/cran/__linux__/${VERSION_CODENAME}/2026-08-01')" && \
    R -q -e "stopifnot(packageVersion('bslib') >= '0.9.0', requireNamespace('brand.yml', quietly = TRUE))"

# --- Source layer -----------------------------------------------------------
# Now the actual package. This is the layer that rebuilds on a code change.
#
# The source folder is lent to the build for this one step (a bind mount)
# instead of copied into the image. A copied file stays inside the image, even
# if a later step deletes it, and anyone who unpacks the image can read it. With
# the mount, the image holds only the installed package (R/, inst/, man/ and
# the package metadata). `rw` lets the install write its scratch files into the
# folder; they disappear with the mount.
#
# The tests/ folder is also left out by .dockerignore, so the build never sees
# it. Nothing in the app reads it.
RUN --mount=type=bind,target=/build/mebr,rw \
    R -q -e "remotes::install_local('/build/mebr', dependencies = FALSE, upgrade = 'never')"

# Remove the leftover directory (the DESCRIPTION the dependency layer copied in),
# so the finished image has no /build/mebr at all.
RUN rm -rf /build/mebr

# The real BEXIS passphrase is given at run time, e.g., docker run -e
# MEBR_BEXIS_PASSPHRASE=... , and is never stored in the image. Without it the
# app still runs and checks submissions, but the encrypted archive uses a
# placeholder passphrase, so the MDB cannot decrypt the archive on import.
EXPOSE 8080
CMD ["R", "-q", "-e", "mebr::mdb_run_app(host = '0.0.0.0', port = 8080, launch.browser = FALSE)"]

# Image labels. The rocker base image sets the source, revision, ref.name and url
# labels to its own values, so they are emptied here and do not describe this
# image. base.name is left as the base image sets it.
LABEL org.opencontainers.image.title="MDB submission check (mebr)" \
      org.opencontainers.image.description="Checks microclimate data submissions for the MDB / SoilTemp database before they go to BEXIS." \
      org.opencontainers.image.version="0.9.103" \
      org.opencontainers.image.licenses="MIT" \
      org.opencontainers.image.vendor="MEB Network" \
      org.opencontainers.image.authors="Rémy Beugnon, Bedassa Chenaka, Stijn Van de Vondel, Jonas Lembrechts" \
      org.opencontainers.image.source="" \
      org.opencontainers.image.revision="" \
      org.opencontainers.image.ref.name="" \
      org.opencontainers.image.url=""
