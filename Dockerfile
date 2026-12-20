# Mandi Pulse: the dashboard and the API in one image.
#
#   docker run -p 3838:3838 ghcr.io/404rush/mandipulse          # dashboard
#   docker run -p 8000:8000 ghcr.io/404rush/mandipulse api      # API, docs at /__docs__/
#
# Both read the weekly analysis tables from MANDIPULSE_DATA: by default the
# GitHub repository, so a running container always shows the latest week.
# To use local files instead, mount a data folder and point at it:
#   docker run -p 3838:3838 -v "$PWD/data:/data:ro" -e MANDIPULSE_DATA=/data ghcr.io/404rush/mandipulse

FROM rocker/r-ver:4.4.2

ENV LANG=en_US.UTF-8 \
    MANDIPULSE_DATA=https://raw.githubusercontent.com/404rush/mandipulse/main/data

# System libraries for HTTPS (httr2), plumber and PNG charts.
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
       libcurl4-openssl-dev libssl-dev libsodium-dev libpng-dev \
       libfontconfig1-dev libfreetype6-dev zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

# R packages first, in their own layer, so code changes rebuild quickly.
# rocker/r-ver installs pre-built binaries from Posit Package Manager.
COPY DESCRIPTION /tmp/mandipulse/DESCRIPTION
RUN R -q -e 'install.packages("remotes")' \
    && R -q -e 'remotes::install_deps("/tmp/mandipulse", dependencies = c("Depends", "Imports"))' \
    && R -q -e 'install.packages(c("shiny", "bslib", "ggplot2", "png", "plumber"))'

COPY . /tmp/mandipulse
RUN R CMD INSTALL --no-docs --no-multiarch /tmp/mandipulse \
    && rm -rf /tmp/mandipulse

COPY docker/entrypoint.sh /usr/local/bin/mandipulse
RUN chmod 755 /usr/local/bin/mandipulse && useradd --create-home --uid 1001 app
USER app

EXPOSE 3838 8000
ENTRYPOINT ["mandipulse"]
CMD ["app"]
