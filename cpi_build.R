if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# EJAtlas Conflict Pressure Index CPI
# REDD / Plantation related conflicts only
# 5 km, Mollweide, Gaussian smoothing
# Input:
# Expected input: data/ejatlas/cpi.xlsx
# Output:
# Derived CPI rasters are written to data/cpi/

suppressPackageStartupMessages({
  library(readxl)
  library(readr)
  library(dplyr)
  library(sf)
  library(terra)
  library(scales)
  library(stringr)
})

sf_use_s2(FALSE)

# Paths and parameters

file_path <- ejatlas_path

out_dir <- cpi_dir
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

bandwidth_m <- 50000     # 50 km Gaussian bandwidth
res_m       <- 5000      # 5 km raster resolution

moll_crs <- "+proj=moll +lon_0=0 +x_0=0 +datum=WGS84 +units=m +no_defs"

if (!file.exists(file_path)) {
  stop("找不到 xlsx 文件：\n", file_path)
}

# Read xlsx
#    EJAtlas exported xlsx normally needs skip = 2

ej <- readxl::read_excel(file_path, skip = 2)
names(ej) <- trimws(names(ej))

cat("\nColumns detected from xlsx:\n")
print(names(ej))

# Match columns
#    First try exact names from previous xlsx workflow.
#    If exact names are not found, use normalized matching.

normalize_name <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "", x)
  x
}

find_col <- function(exact_names, patterns, label) {

  exact_hit <- exact_names[exact_names %in% names(ej)]
  if (length(exact_hit) > 0) {
    return(exact_hit[1])
  }

  nm_norm <- normalize_name(names(ej))
  hit <- rep(FALSE, length(nm_norm))

  for (p in patterns) {
    hit <- hit | grepl(p, nm_norm)
  }

  idx <- which(hit)

  if (length(idx) == 0) {
    stop(
      "没有识别到字段：", label, "\n",
      "当前列名为：\n",
      paste(names(ej), collapse = "\n")
    )
  }

  names(ej)[idx[1]]
}

col_redd <- find_col(
  exact_names = c(
    "Type..REDD.CDM",
    "Type: REDD/CDM",
    "Type: REDD CDM",
    "REDD/CDM"
  ),
  patterns = c(
    "typereddcdm",
    "reddcdm",
    "redd.*cdm",
    "cdm.*redd"
  ),
  label = "REDD/CDM type"
)

col_plant <- find_col(
  exact_names = c(
    "Type..Plantation.conflicts..incl..Pulp",
    "Type: Plantation conflicts (incl. Pulp)",
    "Plantation conflicts (incl. Pulp)",
    "Plantation conflicts"
  ),
  patterns = c(
    "typeplantationconflictsinclpulp",
    "plantationconflictsinclpulp",
    "plantation.*conflict",
    "pulp"
  ),
  label = "Plantation conflicts incl. Pulp type"
)

col_lon <- find_col(
  exact_names = c("Lon", "Longitude", "long", "lon"),
  patterns = c("^lon$", "^long$", "longitude"),
  label = "longitude"
)

col_lat <- find_col(
  exact_names = c("Lat", "Latitude", "lat"),
  patterns = c("^lat$", "latitude"),
  label = "latitude"
)

col_intensity <- find_col(
  exact_names = c(
    "Intensity.of.Conflict",
    "Intensity of Conflict",
    "Conflict Intensity"
  ),
  patterns = c(
    "intensityofconflict",
    "conflictintensity",
    "intensity"
  ),
  label = "Intensity of Conflict"
)

col_country <- find_col(
  exact_names = c("Country", "country"),
  patterns = c("^country$", "country"),
  label = "Country"
)

cat("\nMatched columns:\n")
cat("REDD column:       ", col_redd, "\n")
cat("Plantation column: ", col_plant, "\n")
cat("Lon column:        ", col_lon, "\n")
cat("Lat column:        ", col_lat, "\n")
cat("Intensity column:  ", col_intensity, "\n")
cat("Country column:    ", col_country, "\n")

# Parse flags and intensity

parse_intensity <- function(x) {
  x <- tolower(trimws(as.character(x)))

  case_when(
    grepl("^latent", x) ~ 1,
    grepl("^low",    x) ~ 2,
    grepl("^medium", x) ~ 3,
    grepl("^high",   x) ~ 4,
    TRUE ~ NA_real_
  )
}

parse_flag <- function(x) {
  x_chr <- tolower(trimws(as.character(x)))
  x_num <- suppressWarnings(readr::parse_number(x_chr))

  case_when(
    !is.na(x_num) & x_num > 0 ~ 1,
    x_chr %in% c("yes", "y", "true", "t") ~ 1,
    TRUE ~ 0
  )
}

ej_clean <- ej %>%
  mutate(
    Lon = readr::parse_number(as.character(.data[[col_lon]])),
    Lat = readr::parse_number(as.character(.data[[col_lat]])),

    Country_clean = as.character(.data[[col_country]]),

    REDD_flag  = parse_flag(.data[[col_redd]]),
    PLANT_flag = parse_flag(.data[[col_plant]]),

    Intensity.num = parse_intensity(.data[[col_intensity]]),

    Intensity_scaled = case_when(
      Intensity.num == 1 ~ 0.05,
      Intensity.num == 2 ~ 0.15,
      Intensity.num == 3 ~ 0.35,
      Intensity.num == 4 ~ 1.00,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(
    !is.na(Lon),
    !is.na(Lat),
    between(Lon, -180, 180),
    between(Lat, -90, 90)
  )

cat("\nRecords after coordinate cleaning:", nrow(ej_clean), "\n")
cat("REDD/CDM related records:", sum(ej_clean$REDD_flag == 1, na.rm = TRUE), "\n")
cat("Plantation related records:", sum(ej_clean$PLANT_flag == 1, na.rm = TRUE), "\n")
cat(
  "REDD or Plantation related records:",
  sum(ej_clean$REDD_flag == 1 | ej_clean$PLANT_flag == 1, na.rm = TRUE),
  "\n"
)

if (sum(ej_clean$REDD_flag == 1 | ej_clean$PLANT_flag == 1, na.rm = TRUE) == 0) {
  stop("没有筛选到 REDD/CDM 或 Plantation conflicts 相关记录，请检查类型字段。")
}

# Convert to sf and project to Mollweide

ej_sf <- st_as_sf(
  ej_clean,
  coords = c("Lon", "Lat"),
  crs = 4326,
  remove = FALSE
)

ej_sf_moll <- st_transform(ej_sf, crs = moll_crs)

# Build 5 km global Mollweide raster template

ext_global <- terra::ext(
  -17367530, 17367530,
  -7333500,   7333500
)

r_template <- terra::rast(
  ext_global,
  res = res_m,
  crs = moll_crs
)

r_zero <- r_template
terra::values(r_zero) <- 0

# 6. Keep REDD / Plantation related points only

ej_redd <- ej_sf_moll %>%
  filter(REDD_flag == 1)

ej_plant <- ej_sf_moll %>%
  filter(PLANT_flag == 1)

ej_related <- ej_sf_moll %>%
  filter(REDD_flag == 1 | PLANT_flag == 1)

cat("\nProjected related records:\n")
cat("REDD:", nrow(ej_redd), "\n")
cat("Plantation:", nrow(ej_plant), "\n")
cat("Related total:", nrow(ej_related), "\n")

# Rasterize count layers
#    Keep background = NA first.

r_redd_count_raw <- if (nrow(ej_redd) > 0) {
  terra::rasterize(
    terra::vect(ej_redd),
    r_template,
    fun = "count",
    background = NA
  )
} else {
  r_zero
}

r_plant_count_raw <- if (nrow(ej_plant) > 0) {
  terra::rasterize(
    terra::vect(ej_plant),
    r_template,
    fun = "count",
    background = NA
  )
} else {
  r_zero
}

r_related_count_raw <- if (nrow(ej_related) > 0) {
  terra::rasterize(
    terra::vect(ej_related),
    r_template,
    fun = "count",
    background = NA
  )
} else {
  r_zero
}

# Rasterize intensity layers
#    Use sum so multiple conflicts in one cell accumulate.
#    Keep background = NA first.

r_redd_int_raw <- if (nrow(ej_redd) > 0) {
  terra::rasterize(
    terra::vect(ej_redd),
    r_template,
    field = "Intensity_scaled",
    fun = "sum",
    background = NA,
    na.rm = TRUE
  )
} else {
  r_zero
}

r_plant_int_raw <- if (nrow(ej_plant) > 0) {
  terra::rasterize(
    terra::vect(ej_plant),
    r_template,
    field = "Intensity_scaled",
    fun = "sum",
    background = NA,
    na.rm = TRUE
  )
} else {
  r_zero
}

r_related_int_raw <- if (nrow(ej_related) > 0) {
  terra::rasterize(
    terra::vect(ej_related),
    r_template,
    field = "Intensity_scaled",
    fun = "sum",
    background = NA,
    na.rm = TRUE
  )
} else {
  r_zero
}

# 9. Convert NA to 0 only before Gaussian focal smoothing

na_to_zero <- function(r) {
  terra::ifel(is.na(r), 0, r)
}

r_redd_count    <- na_to_zero(r_redd_count_raw)
r_plant_count   <- na_to_zero(r_plant_count_raw)
r_related_count <- na_to_zero(r_related_count_raw)

r_redd_int      <- na_to_zero(r_redd_int_raw)
r_plant_int     <- na_to_zero(r_plant_int_raw)
r_related_int   <- na_to_zero(r_related_int_raw)

# Gaussian smoothing

w <- terra::focalMat(r_template, bandwidth_m, "Gauss")
w <- w / sum(w, na.rm = TRUE)

smooth_gauss <- function(r) {
  terra::focal(
    r,
    w = w,
    fun = "sum",
    na.rm = FALSE,
    na.policy = "all",
    fillvalue = 0
  )
}

r_redd_density_smooth    <- smooth_gauss(r_redd_count)
r_plant_density_smooth   <- smooth_gauss(r_plant_count)
r_related_density_smooth <- smooth_gauss(r_related_count)

r_redd_intensity_smooth    <- smooth_gauss(r_redd_int)
r_plant_intensity_smooth   <- smooth_gauss(r_plant_int)
r_related_intensity_smooth <- smooth_gauss(r_related_int)

# Normalize to [0, 1]

norm01 <- function(r) {
  mm <- terra::global(r, c("min", "max"), na.rm = TRUE)
  mn <- as.numeric(mm[1, "min"])
  mx <- as.numeric(mm[1, "max"])

  if (is.finite(mn) && is.finite(mx) && mx > mn) {
    (r - mn) / (mx - mn)
  } else {
    r * 0
  }
}

r_redd_density_scaled      <- norm01(r_redd_density_smooth)
r_plant_density_scaled     <- norm01(r_plant_density_smooth)
r_related_density_scaled   <- norm01(r_related_density_smooth)

r_redd_intensity_scaled    <- norm01(r_redd_intensity_smooth)
r_plant_intensity_scaled   <- norm01(r_plant_intensity_smooth)
r_related_intensity_scaled <- norm01(r_related_intensity_smooth)

# Build CPI
#     CPI = 0.5 * density pressure + 0.5 * intensity pressure

r_cpi_redd <- 0.5 * (
  r_redd_density_scaled +
    r_redd_intensity_scaled
)

r_cpi_plant <- 0.5 * (
  r_plant_density_scaled +
    r_plant_intensity_scaled
)

r_cpi_total <- 0.5 * (
  r_related_density_scaled +
    r_related_intensity_scaled
)

r_cpi_redd  <- terra::clamp(r_cpi_redd,  lower = 0, upper = 1, values = TRUE)
r_cpi_plant <- terra::clamp(r_cpi_plant, lower = 0, upper = 1, values = TRUE)
r_cpi_total <- terra::clamp(r_cpi_total, lower = 0, upper = 1, values = TRUE)

# Write GeoTIFF outputs

out_redd <- file.path(out_dir, "CPI_REDD_5km_moll.tif")
out_plant <- file.path(out_dir, "CPI_Plantation_5km_moll.tif")
out_total <- file.path(out_dir, "CPI_total_5km_moll.tif")

terra::writeRaster(
  r_cpi_redd,
  out_redd,
  overwrite = TRUE,
  datatype = "FLT4S"
)

terra::writeRaster(
  r_cpi_plant,
  out_plant,
  overwrite = TRUE,
  datatype = "FLT4S"
)

terra::writeRaster(
  r_cpi_total,
  out_total,
  overwrite = TRUE,
  datatype = "FLT4S"
)

# Optional diagnostic layers
terra::writeRaster(
  r_related_density_scaled,
  file.path(out_dir, "CPI_related_density_scaled_5km_moll.tif"),
  overwrite = TRUE,
  datatype = "FLT4S"
)

terra::writeRaster(
  r_related_intensity_scaled,
  file.path(out_dir, "CPI_related_intensity_scaled_5km_moll.tif"),
  overwrite = TRUE,
  datatype = "FLT4S"
)

# Quick checks

cat("\nSaved CPI rasters:\n")
cat(out_redd, "\n")
cat(out_plant, "\n")
cat(out_total, "\n")

cat("\nCPI REDD summary:\n")
print(terra::global(r_cpi_redd, c("min", "max", "mean"), na.rm = TRUE))

cat("\nCPI Plantation summary:\n")
print(terra::global(r_cpi_plant, c("min", "max", "mean"), na.rm = TRUE))

cat("\nCPI Total summary:\n")
print(terra::global(r_cpi_total, c("min", "max", "mean"), na.rm = TRUE))

cat("\nNon-zero CPI total cells:\n")
print(terra::global(r_cpi_total > 0, "sum", na.rm = TRUE))

# Quick plot

plot(
  r_cpi_total,
  main = "CPI total: REDD / Plantation conflict pressure"
)

# Plot non-zero CPI only
# CPI = 0 is set to NA / transparent

suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(ggplot2)
  library(dplyr)
  library(rnaturalearth)
  library(rnaturalearthdata)
  library(scales)
})

# Read CPI raster

cpi_path <- file.path(cpi_dir, "CPI_total_5km_moll.tif")

r_cpi <- rast(cpi_path)

# 2. Keep non-zero CPI only

r_cpi_nonzero <- r_cpi
r_cpi_nonzero[r_cpi_nonzero <= 0] <- NA

# Quick check of the non-zero value range
print(global(r_cpi_nonzero, c("min", "max", "mean"), na.rm = TRUE))

# Quick terra plot

plot(
  r_cpi_nonzero,
  main = "Non-zero CPI only"
)
