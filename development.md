# Local development

## Prerequisites

The application is an R package built with golem and Shiny. The repository
contains an `renv` lockfile, so the R package dependencies can be installed in a
project-local library rather than in your system or user R library.

Use **R 4.6.2** when reproducing the checked-in environment. `renv` isolates R
packages, but not the R interpreter itself. The package metadata allows R 4.1 or
newer, although a different R version may result in a lockfile version warning.

### Install R on Linux

In this guide, `R` is the installed R interpreter command. It is different from
the repository's `R/` directory, which contains the package's source files.

#### Debian Trixie

Debian Trixie's standard repository contains R 4.5.0, not the R 4.6.2 version
recorded in `renv.lock`. Install R 4.6.2 from CRAN's Trixie repository:

```sh
sudo apt-get update
sudo apt-get install -y ca-certificates gnupg

gpg --keyserver keyserver.ubuntu.com \
  --recv-key 'BA4EE5DE858FFFA7CFD8563908FC7B745769E9E4'
gpg --armor --export 'BA4EE5DE858FFFA7CFD8563908FC7B745769E9E4' |
  sudo tee /etc/apt/keyrings/cran_debian.asc >/dev/null

sudo rm -f /etc/apt/sources.list.d/cran.sources
sudo tee /etc/apt/sources.list.d/cran.list >/dev/null <<'EOF'
deb [signed-by=/etc/apt/keyrings/cran_debian.asc] https://cloud.r-project.org/bin/linux/debian trixie-cran46/
deb-src [signed-by=/etc/apt/keyrings/cran_debian.asc] https://cloud.r-project.org/bin/linux/debian trixie-cran46/
EOF

sudo apt-get update
apt-cache policy r-base-core
sudo apt-get install -y \
  r-base=4.6.2-1~trixiecran.0 \
  r-base-core=4.6.2-1~trixiecran.0 \
  r-base-dev=4.6.2-1~trixiecran.0 \
  r-recommended=4.6.2-1~trixiecran.0
```

The output of `apt-cache policy` must list `4.6.2-1~trixiecran.0` as a candidate
before running the final `apt-get install` command. Verify the installed
interpreter:

```sh
R --version
```

The first line must contain `R version 4.6.2`.

#### Ubuntu

The standard Ubuntu repository installs Ubuntu's available R version, which may
not be 4.6.2:

```sh
sudo apt-get update
sudo apt-get install -y r-base r-base-dev
```

For a version-specific repository appropriate to the installed Ubuntu release,
follow the corresponding
[CRAN Linux installation instructions](https://cran.r-project.org/bin/linux/)
and check `R --version` before continuing.

Verify that the executable is available:

```sh
which R
R --version
```

### Select the binary package repository

Linux package binaries must match the operating system they will run on. Set the
`RENV_CONFIG_REPOS_OVERRIDE` environment variable **before starting R** so that
`renv::restore()` downloads binaries built for the same Linux distribution and
native libraries as the installed system.

For Debian Trixie:

```sh
export RENV_CONFIG_REPOS_OVERRIDE="https://p3m.dev/cran/__linux__/trixie/latest"
R
```

For Ubuntu Resolute:

```sh
export RENV_CONFIG_REPOS_OVERRIDE="https://p3m.dev/cran/__linux__/resolute/latest"
R
```

For another Ubuntu release, select its codename automatically:

```sh
. /etc/os-release
export RENV_CONFIG_REPOS_OVERRIDE="https://p3m.dev/cran/__linux__/${VERSION_CODENAME}/latest"
R
```

You can confirm the active override from R:

```r
Sys.getenv("RENV_CONFIG_REPOS_OVERRIDE")
```

The result must be set before `renv::restore()` runs. A binary from another
distribution can require unavailable or incompatible system libraries. For
example, an Ubuntu Resolute binary may expect `libgdal.so.38`, whereas Debian
Trixie may provide `libgdal.so.36`. Do not work around that mismatch with a
symlink; use the matching binary repository or build the package from source.

For R-specific configuration, prefer persisting the setting in `~/.Renviron`.
For Debian Trixie, add:

```text
RENV_CONFIG_REPOS_OVERRIDE=https://p3m.dev/cran/__linux__/trixie/latest
```

For Ubuntu, use the matching codename instead:

```text
RENV_CONFIG_REPOS_OVERRIDE=https://p3m.dev/cran/__linux__/resolute/latest
```

Restart R after changing `~/.Renviron`; R reads this file at startup. This keeps
the repository selection scoped to R instead of affecting other applications.
If the setting must also be available to non-R commands in a terminal, add the
appropriate `export RENV_CONFIG_REPOS_OVERRIDE="..."` line to `~/.bashrc` and run
`source ~/.bashrc`.

Do not install the project's R packages into the system library; the later
`renv::restore()` step installs them into this repository's isolated project
library.

You will also need Git and internet access to install the locked dependencies.
Packages such as `sf` need native geospatial libraries; install the appropriate
build tools for your operating system if `renv::restore()` cannot compile them.
On Debian Trixie or Ubuntu, the native dependencies used by the project's Docker build
are:

```sh
sudo apt-get update
sudo apt-get install -y \
  cmake libuv1-dev pandoc libpng-dev libssl-dev libgdal-dev gdal-bin \
  libgeos-dev libproj-dev libsqlite3-dev libudunits2-dev libicu-dev
```

## Application data

The dashboard requires `inst/data/mpa_data.Rdata`. This file is intentionally
not stored in Git. A normal clone therefore has the application code and
geospatial support files, but not the full monitoring dataset needed to start
the dashboard.

Before running the app, obtain the file from a project maintainer or copy it
from an authorised mpaviewer data volume into:

```text
inst/data/mpa_data.Rdata
```

Do not commit this file. The data generation workflow in `data-raw/` requires
access to the original DBCA data sources and is not needed merely to run the
application.

## Run with `renv`

Clone the repository and enter its root, then start R:

```sh
git clone https://github.com/dbca-wa/mpaviewer.git
cd mpaviewer
R
```

The project `.Rprofile` activates `renv` automatically. Restore the exact
package versions recorded in `renv.lock`:

```r
renv::restore()
```

Confirm that the project uses its private library if desired:

```r
renv::status()
.libPaths()
```

Load the package and start the app:

```r
pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
mpaviewer::run_app()
```

Alternatively, run the same steps from a shell:

```sh
Rscript -e 'pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE); mpaviewer::run_app()'
```

Shiny prints the local URL in the console, normally
`http://127.0.0.1:3838`. Stop the server with `Ctrl+C`, then restart R after
replacing or regenerating `mpa_data.Rdata`; the data is cached for the life of
the R process.

## Start the local development server

Use this flow when actively developing code and you want to run the app in
development mode (`golem.app.prod = FALSE`).

From the repository root:

```sh
R
```

In the R console:

```r
renv::restore()
source("dev/run_dev.R")
```

`dev/run_dev.R` detaches attached packages, reloads the package with
`golem::document_and_reload()`, and starts the app with `run_app()`.

After code changes, stop the app (`Ctrl+C`) and run `source("dev/run_dev.R")`
again to rebuild documentation/reload and restart the local development server.

## Run with Docker

Docker is the intended fully isolated option: it supplies R 4.6.2, the locked
application dependencies, and the native system libraries. The R library still
uses the versions in `renv.lock`.

> **Current limitation:** the checked-in `Dockerfile` pins Ubuntu system
> package versions. A build checked on 16 December 2026 failed because those
> pins could no longer be resolved together in the base image. Use the `renv`
> workflow above until the Docker system package pins are updated by the
> maintainers.

After placing `mpa_data.Rdata` in `inst/data`, build the image:

```sh
docker build -t mpaviewer-local .
```

Run it with the data directory mounted read-only:

```sh
docker run --rm \
  --name mpaviewer \
  -p 3838:3838 \
  -v "$PWD/inst/data:/app/inst/data:ro" \
  mpaviewer-local
```

Open <http://localhost:3838>. Use `Ctrl+C` to stop the container. Rebuild the
image after changing package code or dependency metadata:

```sh
docker build -t mpaviewer-local .
```

## Common development commands

Run the test suite:

```r
devtools::test()
```

Run package checks:

```r
devtools::check()
```

After adding or upgrading an R dependency, update both `DESCRIPTION` and the
lockfile:

```r
renv::snapshot()
```

Do not run `renv::snapshot()` solely to set up a fresh clone. Use
`renv::restore()` for that; it installs packages without changing the lockfile.

## Troubleshooting

- **`cannot open the connection` or an error loading `mpa_data.Rdata`:**
  verify that `inst/data/mpa_data.Rdata` exists and is readable.
- **An `sf` dependency fails to compile:** install the native GDAL, GEOS, PROJ,
  and udunits development libraries listed under Prerequisites, or use Docker.
- **`renv::status()` reports package drift:** run `renv::restore()` and restart
  R. Avoid installing directly into the project library without updating the
  lockfile when the dependency is an intentional change.
- **The app still displays old data:** restart the R process or container after
  replacing `mpa_data.Rdata`.
