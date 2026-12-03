if (!file.exists("config.R")) {
  stop("Run this script from the repository root.")
}
source("config.R")

# Final combined figure
# Top: Mollweide world map + ternary glyphs at visual centers
# Bottom-left: area bar chart (million km²)
# Bottom-right: quantitative patch-count matrix
# Countries: USA, BRA, AUS, IND, IDN, CAN, ETH, BGD

# Load packages
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(rnaturalearth)
library(rnaturalearthdata)
library(purrr)
library(tibble)
library(stringr)
library(foreign)
library(forcats)
library(patchwork)

# Settings
country_order <- c(
  "USA", "BRA", "AUS", "IND",
  "IDN", "CAN", "ETH", "BGD"
)

map_crs <- "+proj=moll +lon_0=0 +datum=WGS84 +units=m +no_defs"

base_dir <- scale_base_dir
out_dir <- figures_dir

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

folder_1km  <- file.path(base_dir, "1km")
folder_5km  <- file.path(base_dir, "5km")
folder_10km <- file.path(base_dir, "10km")

# Colors
map_line_col      <- "#D9D9D9"
selected_fill_col <- "#D7DCBE"
selected_line_col <- "#D7DCBE"
tri_col           <- "#63BA45"

out_pdf <- file.path(
  out_dir,
  "05_combined_map_triangle_area_matrix.pdf"
)

out_png <- file.path(
  out_dir,
  "05_combined_map_triangle_area_matrix.png"
)

out_csv <- file.path(
  out_dir,
  "05_patch_count_table.csv"
)

# Read world map
world <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

selected <- world %>%
  filter(iso_a3 %in% country_order)

if (nrow(selected) != length(country_order)) {
  warning("Not all selected countries were found in Natural Earth.")
}

world_moll <- st_transform(
  world,
  crs = map_crs
)

selected_moll <- st_transform(
  selected,
  crs = map_crs
)

# continent outline only
land_outline <- world_moll %>%
  summarise(
    geometry = st_union(geometry)
  ) %>%
  st_boundary()

# Read patch counts from DBF
#    patch_count = nrow(dbf)
read_one_dbf_count <- function(
  code,
  scale_km,
  folder
) {

  file_name <- paste0(
    tolower(code),
    scale_km,
    "km.dbf"
  )

  file_path <- file.path(
    folder,
    file_name
  )

  if (!file.exists(file_path)) {

    warning(
      paste(
        "Missing file:",
        file_path
      )
    )

    return(
      tibble(
        code = code,
        scale_km = scale_km,
        patch_count = NA_integer_,
        file = file_name,
        status = "missing"
      )
    )
  }

  dat <- foreign::read.dbf(
    file_path,
    as.is = TRUE
  )

  tibble(
    code = code,
    scale_km = scale_km,
    patch_count = nrow(dat),
    file = file_name,
    status = "ok"
  )
}

scale_info <- tibble::tribble(
  ~scale_km, ~folder,
  1,  folder_1km,
  5,  folder_5km,
  10, folder_10km
)

patch_all <- tidyr::crossing(
  code = country_order,
  scale_km = c(1, 5, 10)
) %>%
  left_join(
    scale_info,
    by = "scale_km"
  ) %>%
  pmap_dfr(
    function(
      code,
      scale_km,
      folder
    ) {
      read_one_dbf_count(
        code,
        scale_km,
        folder
      )
    }
  ) %>%
  mutate(
    code = factor(
      code,
      levels = country_order
    ),
    scale_km = factor(
      scale_km,
      levels = c(1, 5, 10)
    )
  ) %>%
  arrange(
    code,
    scale_km
  )

print(patch_all)

write.csv(
  patch_all,
  out_csv,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

missing_files <- patch_all %>%
  filter(status == "missing")

if (nrow(missing_files) > 0) {

  print(missing_files)

  stop(
    "Some DBF files are missing. Please check file names."
  )
}

# Compute country area
area_df <- selected_moll %>%
  mutate(
    area_km2 =
      as.numeric(st_area(geometry)) / 1e6
  ) %>%
  st_drop_geometry() %>%
  transmute(
    code = iso_a3,
    area_km2
  ) %>%
  arrange(
    desc(area_km2)
  ) %>%
  mutate(
    code = factor(
      code,
      levels = code
    ),
    area_million_km2 =
      area_km2 / 1e6
  )

print(area_df)

# Compute ternary point positions
#    Use log10(count + 1), then normalize
patch_wide <- patch_all %>%
  mutate(
    patch_log =
      log10(patch_count + 1)
  ) %>%
  select(
    code,
    scale_km,
    patch_count,
    patch_log
  ) %>%
  pivot_wider(
    names_from = scale_km,
    values_from = c(
      patch_count,
      patch_log
    ),
    names_glue = "{.value}_{scale_km}"
  ) %>%
  mutate(
    sum_log =
      patch_log_1 +
      patch_log_5 +
      patch_log_10,

    p1 =
      patch_log_1 / sum_log,

    p5 =
      patch_log_5 / sum_log,

    p10 =
      patch_log_10 / sum_log
  )

print(patch_wide)

# standard unit triangle:
# top = 1 km
# left = 5 km
# right = 10 km

tri_size_unit <- 1

tri_h_unit <-
  sqrt(3) / 2 * tri_size_unit

v1 <- c(
  0,
  tri_h_unit
)

v5 <- c(
  -0.5,
  0
)

v10 <- c(
  0.5,
  0
)

patch_wide <- patch_wide %>%
  rowwise() %>%
  mutate(

    tri_x_unit =
      p1  * v1[1] +
      p5  * v5[1] +
      p10 * v10[1],

    tri_y_unit =
      p1  * v1[2] +
      p5  * v5[2] +
      p10 * v10[2]

  ) %>%
  ungroup()

# Visual centers on world map
#    You can manually fine-tune these later if needed
centers_df <- tibble::tribble(

  ~code, ~lon, ~lat,

  "USA", -98,  39,
  "BRA", -52, -10,
  "AUS", 134, -25,
  "IND",  78,  22,
  "IDN", 117,  -2,
  "CAN", -98,  61,
  "ETH",  40,   9,
  "BGD",  90,  24
)

centers_sf <- centers_df %>%
  st_as_sf(
    coords = c(
      "lon",
      "lat"
    ),
    crs = 4326
  ) %>%
  st_transform(
    map_crs
  )

centers_xy <- centers_sf %>%
  mutate(
    x0 =
      st_coordinates(.)[, 1],

    y0 =
      st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry()

glyph_df <- patch_wide %>%
  left_join(
    centers_xy,
    by = "code"
  )

# Build triangle geometry
#    at each visual center
triangle_size_map <- 1300000

make_map_triangle <- function(
  code,
  x0,
  y0,
  tri_x_unit,
  tri_y_unit,
  size = triangle_size_map
) {

  h <- size * sqrt(3) / 2

  # local vertices
  V1 <- c(
    0,
    2 * h / 3
  )

  V5 <- c(
    -size / 2,
    -h / 3
  )

  V10 <- c(
    size / 2,
    -h / 3
  )

  # border path
  tri_path <- tibble(
    code = code,

    x = x0 + c(
      V1[1],
      V10[1],
      V5[1],
      V1[1]
    ),

    y = y0 + c(
      V1[2],
      V10[2],
      V5[2],
      V1[2]
    ),

    order = 1:4
  )

  # inner point
  point_df <- tibble(
    code = code,

    x =
      x0 +
      tri_x_unit * size,

    y =
      y0 +
      tri_y_unit * size
  )

  # corner labels
  label_df <- tibble(

    code = code,

    label = c(
      "1",
      "5",
      "10"
    ),

    x = x0 + c(
      V1[1],
      V5[1] - 0.08 * size,
      V10[1] + 0.08 * size
    ),

    y = y0 + c(
      V1[2] + 0.08 * h,
      V5[2] - 0.08 * h,
      V10[2] - 0.08 * h
    ),

    hjust = c(
      0.5,
      1.1,
      -0.1
    ),

    vjust = c(
      0,
      1,
      1
    )
  )

  # country labels
  country_label_df <- tibble(
    code = code,
    x = x0,
    y = y0 - 0.62 * h,
    label = code
  )

  list(
    path = tri_path,
    point = point_df,
    corner = label_df,
    country = country_label_df
  )
}

triangle_list <- pmap(

  glyph_df[
    ,
    c(
      "code",
      "x0",
      "y0",
      "tri_x_unit",
      "tri_y_unit"
    )
  ],

  make_map_triangle
)

triangle_paths <-
  bind_rows(
    map(
      triangle_list,
      "path"
    )
  )

triangle_points <-
  bind_rows(
    map(
      triangle_list,
      "point"
    )
  )

triangle_corner_labels <-
  bind_rows(
    map(
      triangle_list,
      "corner"
    )
  )

triangle_country_labels <-
  bind_rows(
    map(
      triangle_list,
      "country"
    )
  )

# Top panel:
#    world map + glyphs
p_map <- ggplot() +

  geom_sf(
    data = land_outline,
    fill = NA,
    color = map_line_col,
    linewidth = 0.25
  ) +

  geom_sf(
    data = selected_moll,
    fill = selected_fill_col,
    color = selected_line_col,
    linewidth = 0.25,
    alpha = 1
  ) +

  geom_path(
    data = triangle_paths,
    aes(
      x = x,
      y = y,
      group = code
    ),
    color = tri_col,
    linewidth = 0.35,
    lineend = "round",
    linejoin = "round"
  ) +

  geom_point(
    data = triangle_points,
    aes(
      x = x,
      y = y
    ),
    color = tri_col,
    size = 1.0
  ) +

  geom_text(
    data = triangle_corner_labels,
    aes(
      x = x,
      y = y,
      label = label,
      hjust = hjust,
      vjust = vjust
    ),
    color = tri_col,
    size = 2.5
  ) +

  geom_text(
    data = triangle_country_labels,
    aes(
      x = x,
      y = y,
      label = label
    ),
    color = "black",
    size = 2.8,
    fontface = "bold"
  ) +

  coord_sf(
    crs = st_crs(map_crs),
    datum = NA
  ) +

  theme_void() +

  theme(
    plot.background =
      element_rect(
        fill = "white",
        color = NA
      ),

    panel.background =
      element_rect(
        fill = "white",
        color = NA
      ),

    plot.margin =
      margin(
        5,
        5,
        5,
        5
      )
  )

# Bottom-left:
#     area bar chart
#     in million km²
p_area <- ggplot(
  area_df,
  aes(
    x = code,
    y = area_million_km2
  )
) +

  geom_col(
    width = 0.72,
    fill = selected_fill_col,
    color = selected_fill_col
  ) +

  scale_y_continuous(
    breaks = c(
      0,
      5,
      10
    ),
    limits = c(
      0,
      10
    ),
    expand =
      expansion(
        mult = c(
          0,
          0.04
        )
      )
  ) +

  labs(
    x = NULL,
    y =
      expression(
        "Area (million km"^2*")"
      ),
    title = "Country area"
  ) +

  theme_minimal(
    base_size = 11
  ) +

  theme(
    panel.grid.minor =
      element_blank(),

    panel.grid.major.x =
      element_blank(),

    axis.text.x =
      element_text(
        angle = 45,
        hjust = 1
      ),

    plot.title =
      element_text(
        face = "bold",
        size = 11
      )
  )

# Bottom-right:
#     quantitative matrix
#     show numbers + log-scaled color
patch_plot <- patch_all %>%
  mutate(

    scale_km =
      factor(
        scale_km,
        levels = c(
          1,
          5,
          10
        ),
        labels = c(
          "1 km",
          "5 km",
          "10 km"
        )
      ),

    code =
      factor(
        code,
        levels =
          rev(country_order)
      ),

    patch_log =
      log10(
        patch_count + 1
      )
  )

p_matrix <- ggplot(
  patch_plot,
  aes(
    x = scale_km,
    y = code,
    fill = patch_log
  )
) +

  geom_tile(
    color = "white",
    linewidth = 0.8
  ) +

  geom_text(
    aes(
      label =
        format(
          patch_count,
          big.mark = ","
        )
    ),
    size = 3
  ) +

  scale_fill_gradient(
    low = "#F3F8EE",
    high = tri_col,
    name =
      expression(
        log[10]~"(patch count + 1)"
      )
  ) +

  labs(
    x = NULL,
    y = NULL,
    title = "Patch count"
  ) +

  theme_minimal(
    base_size = 11
  ) +

  theme(
    panel.grid =
      element_blank(),

    plot.title =
      element_text(
        face = "bold",
        size = 11
      ),

    axis.text.x =
      element_text(
        size = 10
      ),

    axis.text.y =
      element_text(
        size = 10
      ),

    legend.position =
      "right"
  )

# Combine
bottom_row <-
  p_area |
  p_matrix

final_plot <-
  p_map /
  bottom_row +

  plot_layout(
    heights = c(
      1.65,
      1
    )
  ) +

  plot_annotation(
    theme =
      theme(
        plot.background =
          element_rect(
            fill = "white",
            color = NA
          )
      )
  )

# show
final_plot

# Save
ggsave(
  filename = out_pdf,
  plot = final_plot,
  width = 13,
  height = 9,
  bg = "white"
)

ggsave(
  filename = out_png,
  plot = final_plot,
  width = 13,
  height = 9,
  dpi = 300,
  bg = "white"
)
