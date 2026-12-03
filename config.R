# Paths used by all scripts in this repository.
# Run scripts from the repository root so source("config.R") resolves correctly.

project_root <- normalizePath(".", winslash = "/", mustWork = FALSE)

data_dir <- file.path(project_root, "data")
traj_shp_dir <- file.path(data_dir, "ehsa", "5km")
scale_base_dir <- file.path(data_dir, "ehsa_scale")
covariate_dir <- file.path(data_dir, "covariates")
cpi_dir <- file.path(data_dir, "cpi")

ipl_path <- file.path(data_dir, "ipl", "IPL.gpkg")
ejatlas_path <- file.path(data_dir, "ejatlas", "cpi.xlsx")

night_path <- file.path(covariate_dir, "nightlights_2015_mollweide_aligned.tif")
temp_path <- file.path(covariate_dir, "BIO1_AnnualMeanTemp_Mollweide_1km_aligned.tif")
precip_path <- file.path(covariate_dir, "BIO12_AnnualPrecip_Mollweide_1km_aligned.tif")
travel_path <- file.path(covariate_dir, "travel_time_to_city_Mollweide_aligned.tif")
elev_path <- file.path(covariate_dir, "elevation_mean_1km_mollweide_aligned.tif")
slope_path <- file.path(covariate_dir, "slope_mean_1km_mollweide_aligned.tif")

results_dir <- file.path(project_root, "results")
figures_dir <- file.path(project_root, "figures")

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(cpi_dir, recursive = TRUE, showWarnings = FALSE)
