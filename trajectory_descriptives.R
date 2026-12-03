if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# Country-level IPL / non-IPL summaries and continent double-donut figure
# Inner ring = IPL; outer ring = non-IPL

library(sf)
library(dplyr)
library(purrr)
library(tidyr)
library(ggplot2)
library(scales)
library(tibble)

sf_use_s2(FALSE)

# Paths
out_dir <- traj_shp_dir

ipl_file <- ipl_path

fig_dir <- figures_dir
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

# Country-to-continent lookup
#    RUS is grouped with Europe for this figure
africa <- c(
  "AGO","BDI","BEN","BFA","CAF","CIV","CMR","COD","COG",
  "DZA","EGY","ERI","ETH","GAB","GHA","GMB","KEN","LBY",
  "MAR","MLI","MRT","NGA","RWA","SEN","TGO","TZA","UGA",
  "ZAF","ZWE"
)

asia <- c(
  "BGD","CHN","IDN","IND","IRN","ISR","JOR","KHM","LAO",
  "LKA","MMR","MYS","NPL","PAK","PHL","THA","VNM"
)

europe <- c("RUS")

north_america <- c(
  "BLZ","CAN","CRI","GTM","HND","MEX","NIC","PAN","SLV","USA"
)

south_america <- c(
  "ARG","BOL","BRA","CHL","COL","ECU","GUF","PER","PRY","SUR","VEN"
)

oceania <- c("AUS","NCL","NZL")

continent_lookup <- bind_rows(
  tibble(country = africa, continent = "Africa"),
  tibble(country = asia, continent = "Asia"),
  tibble(country = europe, continent = "Europe"),
  tibble(country = north_america, continent = "North America"),
  tibble(country = south_america, continent = "South America"),
  tibble(country = oceania, continent = "Oceania")
)

# Nine-class mapping
class_map <- tibble(
  class9_id = 1:9,
  class9_label = c(
    "Recent hot",
    "Long-term hot",
    "Recurrent hot",
    "Historical hot",
    "No clear pattern",
    "Recent cold",
    "Long-term cold",
    "Recurrent cold",
    "Historical cold"
  )
)

reclass_category <- function(category) {
  case_when(
    category %in% c(1, 2)       ~ 1L,
    category %in% c(3, 4, 5)    ~ 2L,
    category %in% c(6, 7)       ~ 3L,
    category == 8               ~ 4L,
    category == 0               ~ 5L,
    category %in% c(-1, -2)     ~ 6L,
    category %in% c(-3, -4, -5) ~ 7L,
    category %in% c(-6, -7)     ~ 8L,
    category == -8              ~ 9L,
    TRUE                        ~ NA_integer_
  )
}

# Read IPL polygons and keep geometry
ipl_sf <- st_read(ipl_file, quiet = TRUE)
ipl_sf <- st_make_valid(ipl_sf)
ipl_sf <- ipl_sf[, 0]

# Country-level summaries
files <- list.files(
  out_dir,
  pattern = "\\.shp$",
  full.names = TRUE
)

# Check that every country has a continent assignment
file_countries <- tools::file_path_sans_ext(basename(files))
missing_continent <- setdiff(file_countries, continent_lookup$country)

if (length(missing_continent) > 0) {
  stop(
    paste(
      "这些国家没有分配大洲：",
      paste(missing_continent, collapse = ", ")
    )
  )
}

process_one_country <- function(f) {

  iso <- tools::file_path_sans_ext(basename(f))
  message("Processing: ", iso)

  x <- st_read(f, quiet = TRUE)

  # Keep CATEGORY only to reduce memory use
  x <- x %>%
    select(CATEGORY)

  # Handle CRS explicitly
  if (st_crs(ipl_sf) != st_crs(x)) {
    ipl_use <- st_transform(ipl_sf, st_crs(x))
  } else {
    ipl_use <- ipl_sf
  }

  # Crop IPL polygons to the country EHSA bbox before intersection tests
  bb <- st_as_sfc(st_bbox(x), crs = st_crs(x))
  ipl_sub <- suppressWarnings(
    st_filter(ipl_use, bb, .predicate = st_intersects)
  )

  if (nrow(ipl_sub) == 0) {
    IPL_bin <- rep(0L, nrow(x))
  } else {
    # Use a point on surface to assign descriptive IPL / non-IPL status
    pts <- st_point_on_surface(x)
    hit <- st_intersects(pts, ipl_sub, sparse = TRUE)
    IPL_bin <- ifelse(lengths(hit) > 0, 1L, 0L)
  }

  out <- x %>%
    st_drop_geometry() %>%
    mutate(
      country = iso,
      IPL_bin = IPL_bin,
      IPL_group = if_else(IPL_bin == 1L, "IPL", "non-IPL"),
      class9_id = reclass_category(CATEGORY)
    ) %>%
    filter(!is.na(class9_id)) %>%
    count(country, IPL_group, class9_id, name = "n_grid")

  rm(x, ipl_sub, pts)
  gc()

  out
}

stat_raw <- map_dfr(files, process_one_country)

# Continent-level summaries
continent_order <- c(
  "Africa", "Asia", "Europe",
  "North America", "South America", "Oceania"
)

donut_df <- stat_raw %>%
  left_join(continent_lookup, by = "country") %>%
  filter(!is.na(continent)) %>%
  group_by(continent, IPL_group, class9_id) %>%
  summarise(n_grid = sum(n_grid), .groups = "drop") %>%
  complete(
    continent = continent_order,
    IPL_group = c("IPL", "non-IPL"),
    class9_id = 1:9,
    fill = list(n_grid = 0)
  ) %>%
  left_join(class_map, by = "class9_id") %>%
  group_by(continent, IPL_group) %>%
  mutate(
    total_grid = sum(n_grid),
    prop = if_else(total_grid > 0, n_grid / total_grid, 0)
  ) %>%
  ungroup() %>%
  mutate(
    continent = factor(continent, levels = continent_order),
    IPL_group = factor(IPL_group, levels = c("IPL", "non-IPL")),
    class9_label = factor(class9_label, levels = class_map$class9_label),

    # Radius: inner IPL ring, outer non-IPL ring
    ring_x = if_else(IPL_group == "IPL", 2.35, 3.05)
  ) %>%
  arrange(continent, IPL_group, class9_id) %>%
  group_by(continent, IPL_group) %>%
  mutate(
    ymax = cumsum(prop),
    ymin = lag(ymax, default = 0),
    ymid = (ymin + ymax) / 2,
    pct_label = if_else(prop >= 0.05, percent(prop, accuracy = 1), NA_character_)
  ) %>%
  ungroup()

write.csv(
  donut_df,
  file.path(fig_dir, "continent_IPL_nonIPL_donut_9classes_stat.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Double-donut figure using geom_rect
# Inner ring = IPL; outer ring = non-IPL
# One facet per continent

donut_df2 <- donut_df %>%
  mutate(
    continent = as.character(continent),
    continent = if_else(continent == "Europe", "Russia", continent),
    continent = factor(
      continent,
      levels = c("Africa", "Asia", "Russia", "North America", "South America", "Oceania")
    )
  )

donut_plot <- donut_df2 %>%
  mutate(
    IPL_group = factor(IPL_group, levels = c("IPL", "non-IPL")),
    class9_label = factor(class9_label, levels = c(
      "Recent hot",
      "Long-term hot",
      "Recurrent hot",
      "Historical hot",
      "No clear pattern",
      "Recent cold",
      "Long-term cold",
      "Recurrent cold",
      "Historical cold"
    )),
    prop_pct = prop * 100,
    xmin = if_else(IPL_group == "IPL", 1.00, 1.62),
    xmax = if_else(IPL_group == "IPL", 1.55, 2.17)
  ) %>%
  group_by(continent, IPL_group) %>%
  arrange(class9_id, .by_group = TRUE) %>%
  mutate(
    ymax = cumsum(prop_pct),
    ymin = lag(ymax, default = 0),
    ymid = (ymin + ymax) / 2,
    label = if_else(prop_pct >= 5, paste0(round(prop_pct, 1), "%"), NA_character_)
  ) %>%
  ungroup()

pal9 <- c(
  "Recent hot"       = "#F46D43",
  "Long-term hot"    = "#B2182B",
  "Recurrent hot"    = "#FDAE61",
  "Historical hot"   = "#D8A6B8",
  "No clear pattern" = "#CFC2E8",
  "Recent cold"      = "#92C5DE",
  "Long-term cold"   = "#2166AC",
  "Recurrent cold"   = "#4393C3",
  "Historical cold"  = "#9E9AC8"
)

center_df <- tibble(
  continent = factor(
    c("Africa", "Asia", "Russia", "North America", "South America", "Oceania"),
    levels = c("Africa", "Asia", "Russia", "North America", "South America", "Oceania")
  ),
  label = c("AFR", "ASI", "RUS", "NAM", "SAM", "OCE"),
  x = 0,
  y = 0
)

p_donut_rect <- ggplot(donut_plot) +
  geom_rect(
    aes(
      ymin = ymin,
      ymax = ymax,
      xmin = xmin,
      xmax = xmax,
      fill = class9_label
    ),
    color = "white",
    linewidth = 0.18
  ) +
  geom_text(
    aes(
      x = (xmin + xmax) / 2,
      y = ymid,
      label = label
    ),
    size = 2.2,
    fontface = "bold",
    na.rm = TRUE
  ) +
  geom_text(
    data = center_df,
    aes(x = x, y = y, label = label),
    inherit.aes = FALSE,
    size = 3.3,
    fontface = "bold"
  ) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = pal9, drop = TRUE) +
  xlim(-0.45, 2.35) +
  facet_wrap(~ continent, ncol = 3) +
  labs(
    fill = "Trajectory type",
    caption = "Inner ring = IPL; outer ring = non-IPL"
  ) +
  theme_void(base_family = "Times New Roman") +
  theme(
    aspect.ratio = 1,
    legend.position = "bottom",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    legend.key.size = unit(3.4, "mm"),
    strip.text = element_text(size = 10, face = "bold"),
    plot.caption = element_text(size = 8, hjust = 0.5),
    plot.margin = margin(4, 4, 4, 4, unit = "mm")
  ) +
  guides(
    fill = guide_legend(nrow = 3, byrow = TRUE)
  )

print(p_donut_rect)

ggsave(
  filename = file.path(fig_dir, "Fig_continent_IPL_nonIPL_double_donut_9classes_rect.pdf"),
  plot = p_donut_rect,
  width = 180,
  height = 120,
  units = "mm",
  device = cairo_pdf
)

ggsave(
  filename = file.path(fig_dir, "Fig_continent_IPL_nonIPL_double_donut_9classes_rect.svg"),
  plot = p_donut_rect,
  width = 7.1,
  height = 4.7,
  units = "in",
  device = "svg"
)

stat_raw %>%
  group_by(class9_id) %>%
  summarise(n_grid = sum(n_grid), .groups = "drop") %>%
  mutate(prop_global = n_grid / sum(n_grid) * 100) %>%
  arrange(desc(prop_global))


# Global three-ring summary (uses stat_raw created above)

# Triple-ring donut:
# Inner ring  = Global
# Middle ring = IPL
# Outer ring  = non-IPL
# Five classes:
# Recurrent cold / No clear pattern / Long-term cold / Recurrent hot / Other

library(dplyr)
library(ggplot2)
library(scales)

# Output path
fig_dir <- figures_dir
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

# 1. Collapse nine EHSA groups to five display groups
# stat_raw contains:
# country, IPL_group, class9_id, n_grid
stat_5 <- stat_raw %>%
  mutate(
    group5 = case_when(
      class9_id == 8 ~ "Recurrent cold",
      class9_id == 5 ~ "No clear pattern",
      class9_id == 7 ~ "Long-term cold",
      class9_id == 3 ~ "Recurrent hot",
      class9_id %in% c(1, 2, 4, 6, 9) ~ "Other minor classes",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(group5))

# Global summary
df_global <- stat_5 %>%
  group_by(group5) %>%
  summarise(
    n_grid = sum(n_grid, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(ring = "Global")

# 3. IPL / non-IPL summary
df_il_nonil <- stat_5 %>%
  group_by(IPL_group, group5) %>%
  summarise(
    n_grid = sum(n_grid, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(ring = as.character(IPL_group)) %>%
  select(ring, group5, n_grid)

# Combine into three rings
df_triple <- bind_rows(
  df_global %>% select(ring, group5, n_grid),
  df_il_nonil
) %>%
  mutate(
    ring = factor(
      ring,
      levels = c("Global", "IPL", "non-IPL")
    ),
    group5 = factor(
      group5,
      levels = c(
        "Recurrent cold",
        "No clear pattern",
        "Long-term cold",
        "Recurrent hot",
        "Other minor classes"
      )
    )
  ) %>%
  group_by(ring) %>%
  mutate(
    prop = n_grid / sum(n_grid) * 100
  ) %>%
  arrange(ring, group5) %>%
  mutate(
    ymax = cumsum(prop),
    ymin = lag(ymax, default = 0),
    ymid = (ymax + ymin) / 2,
    label = if_else(
      prop >= 5,
      paste0(round(prop, 1), "%"),
      NA_character_
    )
  ) %>%
  ungroup() %>%
  mutate(
    xmin = case_when(
      ring == "Global"  ~ 0.55,
      ring == "IPL"     ~ 1.20,
      ring == "non-IPL" ~ 1.85
    ),
    xmax = case_when(
      ring == "Global"  ~ 1.05,
      ring == "IPL"     ~ 1.70,
      ring == "non-IPL" ~ 2.35
    ),
    xmid = (xmin + xmax) / 2
  )

# Check that each ring sums to 100%
df_triple %>%
  group_by(ring) %>%
  summarise(
    total_grid = sum(n_grid),
    sum_prop = sum(prop),
    .groups = "drop"
  ) %>%
  print()

# Colors
donut_colors <- c(
  "Recurrent cold"       = "#4393C3",
  "No clear pattern"     = "#CFC2E8",
  "Long-term cold"       = "#2166AC",
  "Recurrent hot"        = "#FDAE61",
  "Other minor classes"  = "#D9D9D9"
)

# Triple-ring donut
p_triple_donut <- ggplot(df_triple) +
  geom_rect(
    aes(
      ymin = ymin,
      ymax = ymax,
      xmin = xmin,
      xmax = xmax,
      fill = group5
    ),
    color = "white",
    linewidth = 0.22
  ) +
  geom_text(
    aes(
      x = xmid,
      y = ymid,
      label = label
    ),
    size = 2.7,
    fontface = "bold",
    na.rm = TRUE
  ) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = donut_colors, drop = FALSE) +
  xlim(0, 2.55) +
  theme_void(base_family = "Times New Roman") +
  theme(
    legend.position = "right",
    legend.title = element_blank(),
    legend.text = element_text(size = 8),
    legend.key.size = unit(3.5, "mm"),
    plot.margin = margin(2, 2, 2, 2, unit = "mm")
  )

print(p_triple_donut)

# Save figure
ggsave(
  filename = file.path(fig_dir, "Global_IPL_nonIPL_triple_ring_donut.pdf"),
  plot = p_triple_donut,
  width = 95,
  height = 75,
  units = "mm",
  device = cairo_pdf
)

ggsave(
  filename = file.path(fig_dir, "Global_IPL_nonIPL_triple_ring_donut.svg"),
  plot = p_triple_donut,
  width = 3.8,
  height = 3.0,
  units = "in",
  device = "svg"
)

# Export summary table
write.csv(
  df_triple,
  file.path(fig_dir, "Global_IPL_nonIPL_triple_ring_donut_stat.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
