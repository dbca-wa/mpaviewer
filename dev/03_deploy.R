# Building a Prod-Ready, Robust Shiny Application.
#
# README: each step of the dev files is optional, and you don't have to
# fill every dev scripts before getting started.
# 01_start.R should be filled at start.
# 02_dev.R should be used to keep track of your development during the project.
# 03_deploy.R should be used once you need to deploy your app.
#
#
######################################
#### CURRENT FILE: DEPLOY SCRIPT #####
######################################

# Step 1. Load all functions from package ----
pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)

# Test your app

## Run checks ----
## Check the package before sending to prod
# devtools::build()
# devtools::check()
# rhub::check_for_cran()

# Deploy to marine-ecology shiny server for testing ----
# Test local version
mpaviewer::run_app()

# New version with updates to connect to new UWA server
rsconnect::connectCloudUser()

rsconnect::deployApp()

# If you break the app, check logs here
rsconnect::showLogs(streaming = FALSE)

# Build dockerfile ----
# Build Docker image
system2("docker", c("build", "--progress=plain", "-t", "mpaviewer:dev", "."))

# Run Docker container in the background
system2("docker", c("run", "-d", "--rm", "-p", "3838:3838",
                    "--name", "mpaviewer-test", "mpaviewer:dev"))

# Open Shiny app in browser
browseURL("http://localhost:3838/")

system2("docker", c("stop", "mpaviewer-test"))





# Git commit
# Trigger a new Image build through pushing a new tag
# usethis::use_version(which="major")
# usethis::use_version(which="minor")
# usethis::use_version(which="patch")
# devtools::document()
# v <- packageVersion("mpaviewer")
# system(glue::glue("git tag -a v{v} -m 'v{v}'"))
# system(glue::glue("git push --tags"))
# Update mpaviewer in rancher
