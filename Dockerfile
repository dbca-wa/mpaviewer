# Install R base version
FROM rocker/r-ver:4.6.2

# Install Ubuntu packages
RUN apt-get update -qq && apt-get install -y --no-install-recommends \
    cmake=4.2.3-2ubuntu2 \
    gdal-bin=3.12.2+dfsg-1build2 \
    libgdal-dev=3.12.2+dfsg-1build2 \
    libgeos-dev=3.14.1-2 \
    libicu-dev=78.2-2ubuntu1 \
    libpng-dev=1.6.57-1ubuntu0.1 \
    libproj-dev=9.7.1-1 \
    libsqlite3-dev=3.46.1-9ubuntu0.5 \
    libssl-dev=3.5.5-1ubuntu3.8 \
    libudunits2-dev=2.2.28-8 \
    libuv1-dev=1.51.0-2ubuntu1 \
    pandoc=3.7.0.2+ds-1 \
    && rm -rf /var/lib/apt/lists/*

# Configure Posit Package Manager
# Makes package install much quicker (no compiled from source)
ENV RENV_CONFIG_REPOS_OVERRIDE=https://p3m.dev/cran/__linux__/resolute/latest

# Install R dependencies
WORKDIR /app

# Only install packages from renv lockfile
COPY renv.lock /tmp/renv.lock

# Don't install entire lockfile (slow), install only packages needed to run app
RUN Rscript -e 'install.packages("renv")'
RUN Rscript -e 'renv::restore(lockfile = "/tmp/renv.lock", \
    packages = c("shiny", "golem", "data.table", "leaflet", \
    "dplyr", "leafgl", "forcats", "cachem", "leaflegend", "ggh4x", "scales", \
    "shinycssloaders", "shinyWidgets", "shinydashboard", "shinydashboardPlus", \
    "stringr", "pkgload", "tidyr", "sf"))'

# Install mpaviewer directly from the build context
# without storing a separate copy of the source files
RUN --mount=type=bind,source=.,target=/app,readonly \
    R CMD INSTALL /app

EXPOSE 3838

CMD ["R", "-e", "options(shiny.host='0.0.0.0', shiny.port=3838); mpaviewer::run_app()"]
