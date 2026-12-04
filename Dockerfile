# Install a base R version - update here when we update the version used by renv
FROM rocker/r-ver:4.6.2

# Install ubuntu packages
RUN apt-get update -qq && apt-get install -y --no-install-recommends \
    cmake=4.2.3-2ubuntu2 \
    libuv1-dev=1.51.0-2ubuntu1 \
    pandoc=3.7.0.2+ds-1 \
    libpng-dev=1.6.57-1ubuntu0.1 \
    libssl-dev=3.5.5-1ubuntu3.8 \
    libgdal-dev=3.12.2+dfsg-1build2 \
    libgeos-dev=3.14.1-2 \
    libproj-dev=9.7.1-1 \
    libsqlite3-dev=3.46.1-9ubuntu0.5 \
    libudunits2-dev=2.2.28-8 \
    libicu-dev=78.2-2ubuntu1 \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app

RUN Rscript -e 'install.packages(c("shiny", "golem", "leaflet", "dplyr", "grid","ggplot2", "leafgl", "forcats", "cachem", "leaflegend", "ggh4x", "scales", "shinycssloaders", "shinyWidgets", "shinydashboard", "shinydashboardPlus", "stringr", "pkgload", "data.table", "plotrix", "purrr", "tidyr", "sf"))'

COPY . .

RUN R CMD INSTALL .

EXPOSE 3838

CMD ["R", "-e", "options(shiny.host='0.0.0.0', shiny.port=3838); mpaviewer::run_app()"]
