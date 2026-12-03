if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# Global map, Scheme A
# CPI continuous gradient background (clipped to land)
# + recurrent hot overlay
# Background:
#   CPI > 0 shown as a continuous gradient, clipped by world land
# Overlay:
#   Recurrent hot only      = CATEGORY 6 or 7, but CPI <= threshold
#   Recurrent hot + CPI     = CATEGORY 6 or 7, and CPI > threshold
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(dplyr)
  library(purrr)
  library(ggplot2)
  library(rnaturalearth)
  library(rnaturalearthdata)
  library(ggnewscale)
})

sf_use_s2(FALSE)

# Paths

cpi_path <- file.path(cpi_dir, "CPI_total_5km_moll.tif")
hot_dir <- traj_shp_dir

stopifnot(file.exists(cpi_path))
stopifnot(dir.exists(hot_dir))

# Read CPI

r_cpi <- rast(cpi_path)
cpi_crs <- terra::crs(r_cpi, proj = TRUE)

# CPI threshold:
# Use CPI > 0 as the indicator of a recorded conflict-pressure signal
# A higher display threshold can be used if needed
cpi_thr <- 0

# World land mask (clip CPI to land, not ocean)

world <- ne_countries(scale = "medium", returnclass = "sf") %>%
  st_make_valid() %>%
  st_transform(crs = cpi_crs)

# Merge country polygons into a land mask for CPI
world_land_union <- st_union(world)

# Mask ocean cells from CPI
r_cpi_land <- terra::mask(
  r_cpi,
  terra::vect(world_land_union)
)

# Keep non-zero CPI values for plotting
r_cpi_plot <- r_cpi_land
r_cpi_plot[r_cpi_plot <= cpi_thr] <- NA

# Optional display stretch for dense low CPI values
# r_cpi_plot <- sqrt(r_cpi_plot)
# Alternatively:
# r_cpi_plot <- log1p(r_cpi_plot * 1000)

# 4. Read all shapefiles and keep recurrent hot only
#    recurrent hot = CATEGORY 6 or 7

shp_files <- list.files(
  hot_dir,
  pattern = "\\.shp$",
  full.names = TRUE
)

if (length(shp_files) == 0) {
  stop("hot_dir 下面没有找到 shp 文件：\n", hot_dir)
}

cat("\nNumber of shapefiles found:", length(shp_files), "\n")

read_hot_one <- function(fp) {

  iso3 <- tools::file_path_sans_ext(basename(fp))

  x <- st_read(fp, quiet = TRUE) %>%
    st_make_valid()

  if (is.na(st_crs(x))) {
    stop("这个 shapefile 没有 CRS，请先检查：\n", fp)
  }

  if (!"CATEGORY" %in% names(x)) {
    stop("这个 shapefile 没有 CATEGORY 字段：\n", fp)
  }

  # Keep Recurrent hot only
  x <- x %>%
    filter(CATEGORY %in% c(6, 7))

  # Return an empty sf object if the country has no Recurrent hot cells
  if (nrow(x) == 0) {
    return(
      st_sf(
        ISO3 = character(0),
        CATEGORY = integer(0),
        geometry = st_sfc(crs = st_crs(x))
      ) %>%
        st_transform(crs = cpi_crs)
    )
  }

  x <- x %>%
    st_transform(crs = cpi_crs) %>%
    mutate(ISO3 = iso3) %>%
    select(ISO3, CATEGORY, geometry)

  x
}

hot_cells <- map_dfr(shp_files, read_hot_one)

cat("\nTotal recurrent hot features:", nrow(hot_cells), "\n")
cat("Countries included:", length(unique(hot_cells$ISO3)), "\n")
cat("\nCATEGORY counts in hot_cells:\n")
print(table(hot_cells$CATEGORY))

# Extract CPI to each recurrent hot cell

# Extract values from the land-masked CPI raster
cpi_extract <- terra::extract(
  r_cpi_land,
  terra::vect(hot_cells),
  fun = mean,
  na.rm = TRUE
)

cpi_value_col <- names(cpi_extract)[2]

hot_cells$CPI <- cpi_extract[[cpi_value_col]]
hot_cells$CPI[is.na(hot_cells$CPI)] <- 0

# Split into two classes:
# 1) recurrent hot only
# 2) recurrent hot + CPI
hot_cells <- hot_cells %>%
  mutate(
    hot_status = if_else(
      CPI > cpi_thr,
      "Recurrent hot + CPI",
      "Recurrent hot only"
    )
  )

hot_only <- hot_cells %>%
  filter(hot_status == "Recurrent hot only")

hot_overlap <- hot_cells %>%
  filter(hot_status == "Recurrent hot + CPI")

cat("\nHot overlay summary:\n")
cat("Recurrent hot only:", nrow(hot_only), "\n")
cat("Recurrent hot + CPI:", nrow(hot_overlap), "\n")

# 6. CPI raster to data frame for ggplot

cpi_df <- as.data.frame(
  r_cpi_plot,
  xy = TRUE,
  na.rm = TRUE
)

names(cpi_df)[3] <- "CPI"

# Colors

# CPI background gradient: low -> high
cpi_cols <- c(
  "#FBECCB",
  "#F4C27A",
  "#E67E3F",
  "#B73A2A"
)

# Recurrent hot overlay
hot_cols <- c(
  "Recurrent hot only"  = "#8B72F6",
  "Recurrent hot + CPI" = "#D7301F"
)

# Plot

p_global_cpi_hot <- ggplot() +

  # ---- CPI background (continuous gradient) ----
geom_tile(
  data = cpi_df,
  aes(x = x, y = y, fill = CPI),
  width  = terra::res(r_cpi)[1],
  height = terra::res(r_cpi)[2],
  alpha = 0.85
) +

  scale_fill_gradientn(
    colours = cpi_cols,
    name = "CPI",
    na.value = "transparent"
  ) +

  # Start a second fill scale
  ggnewscale::new_scale_fill() +

  # ---- recurrent hot only ----
geom_sf(
  data = hot_only,
  aes(fill = hot_status),
  color = NA,
  alpha = 0.90
) +

  # ---- recurrent hot + CPI ----
geom_sf(
  data = hot_overlap,
  aes(fill = hot_status),
  color = NA,
  alpha = 0.95
) +

  scale_fill_manual(
    values = hot_cols,
    name = NULL
  ) +

  # world outline
  geom_sf(
    data = world,
    fill = NA,
    color = "grey45",
    linewidth = 0.18
  ) +

  coord_sf(
    crs = cpi_crs,
    expand = FALSE
  ) +

  labs(
    x = NULL,
    y = NULL
  ) +

  theme_void(base_family = "serif") +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8.5),
    legend.key.size = unit(5, "mm"),
    plot.margin = margin(2, 2, 2, 2, "mm")
  )

print(p_global_cpi_hot)

# Save
out_dir <- figures_dir
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

ggsave(
  filename = file.path(out_dir, "Global_CPI_gradient_recurrentHot_overlay.pdf"),
  plot = p_global_cpi_hot,
  width = 180,
  height = 100,
  units = "mm",
  device = cairo_pdf
)
