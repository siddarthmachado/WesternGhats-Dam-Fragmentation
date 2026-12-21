#### Jumani et al STOTEN ####
# Script 2 - Dam basin fragmentation
#
# Calculates basin-level CARFI and generates:
# Figure 4 - Existing versus future CARFI
# Figure 5 - Spatial distribution of CARFI
# Figure 7 - Small hydropower contribution to CARFI


# Libraries ####

library(tidyverse)
library(sf)
library(ggrepel)
library(ggspatial)
library(shadowtext)
library(cowplot)


# Load data ####

# Published GeoPackage containing dam locations and attributes

gpkg_path <- "data/WG_river_origin_dams.gpkg"

dams <- st_read(gpkg_path, layer = "dams") %>%
  st_drop_geometry()


# Prepare dam attributes ####

# Exclude saddle dams and basins E9 and E10.
# The published dataset has already been restricted to
# Western Ghats-originating dams.

damdf <- dams %>%
  filter(
    saddle_dam != 1) %>%
  mutate(
    basin = as.character(basin),
    
    # Dam status
    existing = as.integer(status == "Existing"),
    
    proposed = as.integer(status == "Proposed"),
    
    # Small hydropower classification
    shp = if_else(
      dam_type == "SHP" |
        source %in% c(
          "Kerala_RTI",
          "KREDL_RTI",
          "KREDL_RTI2022"
        ),
      1L, 0L, missing = 0L
    ),
    
    # Elevation classes
    elev_class = cut(
      stream_elevation_m,
      breaks = c(-Inf, 600, 1200, 2400),
      labels = c("low", "medium", "high"),
      right = FALSE
    ),
    
    # Precipitation-weighted catchment contribution
    weighted_catchment =  catchment_area_km2 * catchment_map_mm
  )

# Inspect dam classifications
damdf %>%
  count(status, shp)

# Number of basins
n_distinct(damdf$basin)

# Basin-level CARFI calculations ####
basindf <- damdf %>%
  group_by(basin) %>%
  summarise(
    # Dam counts
    ndams = n(),
    n_existing = sum(existing == 1),
    n_proposed = sum(proposed == 1),
    n_shp = sum(shp == 1),
    n_nonshp = sum(shp == 0),
    
    n_existing_shp = sum(existing == 1 & shp == 1),
    n_existing_nonshp = sum(existing == 1 & shp == 0),
    
    # Basin attributes
    direction = first(direction),
    basin_area_km2 = first(basin_area_km2),
    basin_map_mm = first(basin_map_mm),
    
    # SHP proportion
    prop_shp = round(n_shp / ndams, 2),
    
    # Weighted catchment totals
    w_existing = sum(
      weighted_catchment[existing == 1], na.rm = TRUE
    ),
    
    w_all = sum(weighted_catchment, na.rm = TRUE),
    
    w_shp_existing = sum(
      weighted_catchment[existing == 1 & shp == 1],
      na.rm = TRUE
    ),
    
    w_nonshp_existing = sum(
      weighted_catchment[existing == 1 & shp == 0],
      na.rm = TRUE
    ),
    
    w_shp_all = sum(
      weighted_catchment[shp == 1], na.rm = TRUE
    ),
    
    w_nonshp_all = sum(
      weighted_catchment[shp == 0], na.rm = TRUE
    ),
    
    # Catchment area summaries
    catchment_area_mean = mean(
      catchment_area_km2, na.rm = TRUE
    ),
    
    catchment_area_median = median(
      catchment_area_km2, na.rm = TRUE
    ),
    
    catchment_area_sd = sd(
      catchment_area_km2, na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    # Basin precipitation-weighted area
    basin_weighted_area = basin_area_km2 * basin_map_mm,
    
    # Existing dams
    carfi_ex = if_else(
      basin_weighted_area > 0,
      100 * w_existing / basin_weighted_area,
      NA_real_
    ),
    
    # Existing + proposed dams
    carfi_all = if_else(
      basin_weighted_area > 0,
      100 * w_all / basin_weighted_area,
      NA_real_
    ),
    
    # SHP contribution: existing
    carfi_shp_ex = if_else(
      basin_weighted_area > 0,
      100 * w_shp_existing / basin_weighted_area,
      NA_real_
    ),
    
    # Non-SHP contribution: existing
    carfi_nonshp_ex = if_else(
      basin_weighted_area > 0,
      100 * w_nonshp_existing / basin_weighted_area,
      NA_real_
    ),
    
    # SHP contribution: all dams
    carfi_shp_all = if_else(
      basin_weighted_area > 0,
      100 * w_shp_all / basin_weighted_area,
      NA_real_
    ),
    
    # Non-SHP contribution: all dams
    carfi_nonshp_all = if_else(
      basin_weighted_area > 0,
      100 * w_nonshp_all / basin_weighted_area,
      NA_real_
    ),
    
    # Change in fragmentation
    carfi_diff = carfi_all - carfi_ex,
    
    # Basin label
    basinlabel = paste0(
      basin, " (", n_existing, ",", ndams, ")"
    )
  )

# Inspect results
basindf %>%
  select(
    basin, n_existing, n_proposed,
    carfi_ex, carfi_all, carfi_diff
  )


# Figure 4: Basin-level CARFI ####

# Figure 4: Prepare basin-level CARFI data ####

fig4_df <- basindf %>%
  filter(
    !is.na(carfi_ex),
    !is.na(carfi_all),
    carfi_diff > 0,
    direction %in% c("West", "East")
  ) %>%
  mutate(
    free_flowing = n_existing == 0,
    
    basin_label = paste0(
      basin, " (", n_existing, ",", ndams, ")"
    ),
    
    basin_label = if_else(
      free_flowing,
      paste0("**", basin_label),
      basin_label
    )
  ) %>%
  arrange(
    factor(direction, levels = c("West", "East")),
    carfi_all
  ) %>%
  mutate(
    y_pos = rev(seq_len(n()))
  )

# Convert to long format
fig4_long <- fig4_df %>%
  select(
    basin,
    basin_label,
    direction,
    free_flowing,
    carfi_ex,
    carfi_all
  ) %>%
  pivot_longer(
    cols = c(carfi_ex, carfi_all),
    names_to = "scenario",
    values_to = "carfi"
  ) %>%
  mutate(
    scenario = factor(
      scenario,
      levels = c("carfi_ex", "carfi_all"),
      labels = c("Existing", "Existing + Proposed")
    )
  )

# Figure 4: Basin fragmentation plot ####
# Figure 4: Basin fragmentation plot ####

p4 <- ggplot(fig4_df, aes(y = y_pos)) +
  
  # Connecting lines
  geom_segment(
    aes(
      x = carfi_ex,
      xend = carfi_all,
      yend = y_pos
    ),
    color = "grey55",
    linewidth = 0.35
  ) +
  
  # Existing CARFI
  geom_point(
    aes(x = carfi_ex),
    color = "#5B9BD5",
    size = 1.8
  ) +
  
  # Free-flowing basins
  geom_point(
    data = filter(fig4_df, free_flowing),
    aes(x = carfi_ex),
    shape = 21,
    fill = "white",
    color = "grey40",
    stroke = 0.4,
    size = 1.8
  ) +
  
  # Existing + Proposed CARFI
  geom_point(
    aes(x = carfi_all),
    color = "#D97932",
    size = 1.8
  ) +
  
  scale_y_continuous(
    breaks = fig4_df$y_pos,
    labels = fig4_df$basin_label,
    expand = expansion(add = 1)
  ) +
  
  scale_x_continuous(
    breaks = seq(0, 3000, 500),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  
  labs(
    x = "CARFI",
    y = NULL
  ) +
  
  theme_minimal(base_size = 10) +
  
  theme(
    legend.position = "none",
    
    axis.text.y = element_text(size = 5.5),
    axis.text.x = element_text(size = 9),
    
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_line(
      color = "grey88",
      linewidth = 0.3
    ),
    
    plot.margin = margin(5, 10, 5, 5)
  )

p4

# Save figure
dir.create("outputs", showWarnings = FALSE)

ggsave(
  "outputs/Figure4_Basin_CARFI.png",
  plot = p4,
  width = 22,
  height = 25,
  dpi = 300,
  units = "cm"
)

# Figure 5: Spatial CARFI maps ####

# Load locally prepared spatial layers
# These files are not distributed with the publication.

basins <- st_read(
  "data/processed/basins_filtered.gpkg"
)

rivers_clipped <- st_read(
  "data/processed/rivers_clipped.gpkg"
)

# Join CARFI results to basin polygons
basins <- basins %>%
  filter(basin %in% basindf$basin) %>%
  left_join(
    basindf %>%
      select(basin,
        carfi_ex, carfi_all, carfi_diff,
        n_existing, ndams
      ),
    by = "basin"
  )

# Check unmatched or missing CARFI values
basins %>%
  st_drop_geometry() %>%
  filter(is.na(carfi_all))


# CARFI classification ####

# Original eight-class classification
breaks <- c(
  0, 1, 50, 150, 300,
  500, 1000, 2000, 3000
)

labels <- c(
  "0", "1-50", "50-150", "150-300",
  "300-500", "500-1000",
  "1000-2000", "2000-3000"
)

basins <- basins %>%
  mutate(
    carfi_ex_cat = cut(
      carfi_ex,
      breaks = breaks,
      labels = labels,
      include.lowest = TRUE,
      right = FALSE
    ),
    
    carfi_all_cat = cut(
      carfi_all,
      breaks = breaks,
      labels = labels,
      include.lowest = TRUE,
      right = FALSE
    )
  )

# Original color palette
carficols <- c(
  "#313695",
  "#4575b4",
  "#74add1",
  "#abd9e9",
  "#ffffbf",
  "#fdae61",
  "#f46d43",
  "#d73027"
)

names(carficols) <- labels


# Convert to long format ####

scenario_levels <- c(
  "Existing Dams",
  "Existing and Proposed Dams"
)

basinlong <- basins %>%
  pivot_longer(
    cols = c(carfi_ex_cat, carfi_all_cat),
    names_to = "scenario",
    values_to = "carfi"
  ) %>%
  mutate(
    scenario = factor(
      scenario,
      levels = c("carfi_ex_cat", "carfi_all_cat"),
      labels = scenario_levels
    ),
    
    carfi = factor(carfi, levels = labels)
  )


# Basin numbering and label coordinates ####

# Basins with increased CARFI
basins_pts <- basins %>%
  filter(
    carfi_diff > 0,
    !is.na(carfi_all)
  )

# Interior points and centroids
pts <- st_point_on_surface(basins_pts)
cent <- st_centroid(basins_pts)

coords_pts <- st_coordinates(pts)
coords_cent <- st_coordinates(cent)
coords_lonlat <- st_coordinates(st_transform(cent, 4326))

# Assemble label coordinates
label_data <- basins_pts %>%
  st_drop_geometry() %>%
  mutate(
    X_pt = coords_pts[, 1],
    Y_pt = coords_pts[, 2],
    X_cent = coords_cent[, 1],
    Y_cent = coords_cent[, 2],
    lon = coords_lonlat[, 1]
  )

# Use centroids for large basins
if ("SUM_AREA_S" %in% names(label_data)) {
  label_data <- label_data %>%
    mutate(
      use_centroid = !is.na(SUM_AREA_S) & SUM_AREA_S > 8000
    )
} else {
  label_data <- label_data %>%
    mutate(use_centroid = FALSE)
}

# Assign label locations and serial numbers
label_data <- label_data %>%
  mutate(
    X = if_else(use_centroid, X_cent, X_pt),
    Y = if_else(use_centroid, Y_cent, Y_pt)
  ) %>%
  arrange(desc(Y), X) %>%
  mutate(
    carfi_serial = row_number()
  )

# Label placement
bb <- st_bbox(basins)
nudge_mag <- as.numeric(bb["xmax"] - bb["xmin"]) * 0.02

label_data <- label_data %>%
  mutate(
    side = if_else(lon < 77.5, "left", "right"),
    nudge_x = if_else(
      side == "left",
      -nudge_mag,
      nudge_mag
    ),
    scenario = factor(
      "Existing and Proposed Dams",
      levels = scenario_levels
    )
  )

# Separate large and small basin labels
label_centroids <- label_data %>%
  filter(use_centroid)

label_repel <- label_data %>%
  filter(!use_centroid)


# Figure 5: CARFI maps ####

# Annotation data for first panel only
annotation_df <- tibble(
  scenario = factor(
    "Existing Dams",
    levels = scenario_levels
  )
)

plot_bsncarfi <- ggplot() +
  
  geom_sf(
    data = basinlong,
    aes(fill = carfi),
    color = "black",
    linewidth = 0.2
  ) +
  
  scale_fill_manual(
    values = carficols,
    na.value = "white",
    drop = FALSE,
    limits = labels
  ) +
  
  geom_sf(
    data = rivers_clipped,
    color = "#36454F",
    linewidth = 0.1
  ) +
  
  geom_shadowtext(
    data = label_centroids,
    aes(
      x = X,
      y = Y,
      label = carfi_serial
    ),
    size = 3,
    color = "black",
    fontface = "bold",
    bg.color = "white",
    bg.r = 0.1
  ) +
  
  geom_text_repel(
    data = label_repel,
    aes(
      x = X,
      y = Y,
      label = carfi_serial
    ),
    size = 3,
    min.segment.length = 0,
    segment.size = 0.15,
    box.padding = 0.2,
    nudge_x = label_repel$nudge_x,
    max.overlaps = Inf
  ) +
  
  facet_grid(~ scenario) +
  
  annotation_north_arrow(
    data = annotation_df,
    location = "bl",
    which_north = "true",
    pad_x = unit(1, "cm"),
    pad_y = unit(1.5, "cm"),
    style = north_arrow_orienteering(text_size = 10)
  ) +
  
  annotation_scale(
    data = annotation_df,
    location = "bl",
    width_hint = 0.3,
    style = "bar",
    text_cex = 0.9
  ) +
  
  coord_sf(clip = "off") +
  
  labs(fill = "CARFI") +
  
  theme_minimal() +
  
  theme(
    legend.position = "bottom",
    axis.title = element_blank(),
    strip.text = element_text(
      size = 14,
      face = "bold"
    )
  )

plot_bsncarfi

# Basin-number key ####

basin_text <- label_data %>%
  left_join(
    basindf %>% select(basin, direction),
    by = "basin"
  ) %>%
  arrange(carfi_serial) %>%
  mutate(
    basin_label = if_else(
      direction == "East",
      paste0(basin, "*"),
      basin
    )
  ) %>%
  summarise(
    txt = paste0(
      carfi_serial, ": ", basin_label,
      collapse = "; "
    )
  ) %>%
  pull(txt) %>%
  str_wrap(width = 187)

text_plot <- ggdraw() +
  draw_label(
    basin_text,
    x = 0.5,
    y = 0.5,
    size = 8,
    lineheight = 1.1
  ) +
  theme(
    plot.background = element_rect(
      fill = "white",
      colour = NA
    )
  )

# Combine map and basin key
plot_final <- plot_grid(
  plot_bsncarfi,
  text_plot,
  ncol = 1,
  rel_heights = c(1, 0.09)
)

plot_final

# Export
ggsave(
  "outputs/Figure5_Basin_CARFI.png",
  plot = plot_final,
  width = 12,
  height = 10,
  dpi = 300
)


# Figure 7: SHP contribution to CARFI ####

shp_df <- basindf %>%
  filter(n_shp > 0) %>%
  mutate(
    pct_shp_ex = if_else(
      carfi_ex > 0,
      100 * carfi_shp_ex / carfi_ex,
      NA_real_
    ),
    
    pct_shp_all = if_else(
      carfi_all > 0,
      100 * carfi_shp_all / carfi_all,
      NA_real_
    )
  )

# Convert to long format
shp_long <- shp_df %>%
  select(
    basin,
    pct_shp_ex,
    pct_shp_all
  ) %>%
  pivot_longer(
    cols = c(pct_shp_ex, pct_shp_all),
    names_to = "scenario",
    values_to = "pct_shp"
  ) %>%
  mutate(
    scenario = recode(
      scenario,
      pct_shp_ex = "Existing",
      pct_shp_all = "Existing + Proposed"
    )
  )

# Order basins by future SHP contribution
basin_order <- shp_df %>%
  arrange(pct_shp_all) %>%
  pull(basin)

shp_long <- shp_long %>%
  mutate(
    basin = factor(
      basin,
      levels = basin_order
    )
  )

# SHP contribution plot ####

p7 <- ggplot(
  shp_long,
  aes(
    x = pct_shp,
    y = basin,
    color = scenario
  )
) +
  
  geom_point(size = 2.5) +
  
  scale_color_manual(
    values = c(
      "Existing" = "#2C7BB6",
      "Existing + Proposed" = "#D7191C"
    )
  ) +
  
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20)
  ) +
  
  labs(
    x = "Contribution of small hydropower to CARFI (%)",
    y = NULL,
    color = NULL
  ) +
  
  theme_minimal(base_size = 11) +
  
  theme(
    legend.position = "top",
    axis.text.y = element_text(size = 7),
    panel.grid.major.y = element_blank()
  )

p7

# Export
ggsave(
  "outputs/Figure7_SHP_CARFI.png",
  plot = p7,
  width = 20,
  height = 24,
  dpi = 300,
  units = "cm"
)