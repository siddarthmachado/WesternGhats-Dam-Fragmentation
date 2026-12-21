#### Jumani et al STOTEN #####
#       Script 1 - Descriptive Stats and trends

#Libraries
library(tidyverse)
library(sf)

#### Data: Load and Prep ####
# File paths
gpkg_path <- "data/WG_river_origin_dams.gpkg"

dam_attr <- st_read(gpkg_path, layer = "dams") %>%
  st_drop_geometry() %>%
  filter(
    saddle_dam != 1,                         # Drop saddle dams
  ) %>%
  mutate(
    # Consolidate conservation area types
    pa_rf = pmax(pa, rf, na.rm = TRUE),
    kba_tgrcor = pmax(tgr_cor, kba, na.rm = TRUE),
    pca_buffer = pmax(tgr_5km_buffer, pa_5km_buffer, na.rm = TRUE)
  )

# Load basin-level fish richness and river length data
FishBasin_wide <- st_read(gpkg_path, layer = "fish_rich_by_basin") %>%
  rename(
    basin = Basin,
    direction = Direction,
    river_length_km = BasinRivLth_km
  )

#### Inspect data ####
# Number of unique basins by direction
dam_attr %>%
  #filter(!is.na(basin)) %>%
  group_by(direction) %>%
  summarise(n_basins = n_distinct(basin), .groups = "drop")   #includes NA Basins

# Dams by status
dam_attr %>%
  count(status)

# Dams by source
dam_attr %>%
  count(source)

# Dams in protected areas and reserve forests
dam_attr %>%
  count(pa_rf, status)

# Dams in KBAs and tiger corridors
dam_attr %>%
  count(kba_tgrcor, status)

# Dams in protected and conserved area buffers
dam_attr %>%
  count(pca_buffer, status)

# Dams by direction
dam_attr %>%
  count(direction, status)

#### Get east- and west-flowing river lengths ####

# Identify basins with existing or proposed dams
basins_prop <- dam_attr %>%
  filter(status %in% c("Existing", "Proposed")) %>%
  distinct(basin) %>%
  pull(basin)

# River length by direction (same denominator for both scenarios)
river_lengths <- FishBasin_wide %>%
  filter(basin %in% basins_prop) %>%
  group_by(direction) %>%
  summarise(
    river_length_km = sum(river_length_km),
    .groups = "drop"
  )

# Dam counts and conservation metrics ####
dam_summary <- dam_attr %>%
  filter(
    direction %in% c("East", "West"),
    status %in% c("Existing", "Proposed")
  ) %>%
  mutate(
    # Other conservation areas exclude dams already in PA/RF
    other_cons = if_else(pa_rf == 1, 0,
      pmax(kba_tgrcor, pca_buffer, na.rm = TRUE)
    )
  ) %>%
  group_by(direction, status) %>%
  summarise(
    total_dams = n(),
    pa_rf_dams = sum(pa_rf == 1, na.rm = TRUE),
    other_cons_dams = sum(other_cons == 1, na.rm = TRUE),
    .groups = "drop"
  )

dam_summary <- dam_summary %>%
  group_by(direction) %>%
  mutate(
    across(
      c(total_dams, pa_rf_dams, other_cons_dams),
      ~ if_else(status == "Proposed", sum(.x), .x ))
  ) %>%
  ungroup()

#### Calculate density and percentages ####
dam_metrics <- dam_summary %>%
  left_join(river_lengths, by = "direction") %>%
  mutate(
    dam_density = if_else(river_length_km > 0,
      (total_dams / river_length_km) * 100,
      NA_real_
    ),
    
    pct_pa_rf = if_else(total_dams > 0,
      (pa_rf_dams / total_dams) * 100,
      NA_real_
    ),
    
    pct_other_cons = if_else(total_dams > 0,
      (other_cons_dams / total_dams) * 100,
      NA_real_
    )
  )

#### Prepare plotting data ####

plotdf <- dam_metrics %>%
  select(direction, status, total_dams,
    dam_density, pct_pa_rf, pct_other_cons) %>%
  pivot_longer(
    cols = c(total_dams, dam_density,
      pct_pa_rf, pct_other_cons),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    metric = recode(
      metric,
      total_dams = "Total number of dams",
      dam_density = "Dam density per 100 km river length",
      pct_pa_rf = "Percentage dams in Protected Forests",
      pct_other_cons = "Percentage dams in other conservation areas"
    ),
    
    direction = factor(direction, levels = c("West", "East")),
    
    status = factor(status, levels = c("Existing", "Proposed")),
    
    metric = factor(
      metric,
      levels = c(
        "Total number of dams",
        "Dam density per 100 km river length",
        "Percentage dams in Protected Forests",
        "Percentage dams in other conservation areas"
      )
    )
  )

#### Lollipop plots ####
p <- ggplot(plotdf) +
  
  geom_linerange(aes(x = direction,
      ymin = 0, ymax = value, group = status),
    color = "black", position = position_dodge(width = 0.5)) +
  
  geom_point(aes(x = direction, y = value, color = status),
    position = position_dodge(width = 0.5), size = 3.5) +
  
  scale_color_manual(
    values = c(
      "Existing" = rgb(0.0, 0.4, 0.7, 0.8),
      "Proposed" = rgb(0.9, 0.5, 0.0, 0.85))) +
  
  scale_x_discrete(expand = expansion(add = c(0.3, 0.3))) +
  
  facet_wrap(~ metric, scales = "free_y") +
  
  theme_bw() +
  
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.ticks.y = element_blank(),
    strip.background = element_rect(fill = "darkgrey"),
    strip.text = element_text(colour = "black"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.margin = margin(t = -5, b = -5),
    legend.box.margin = margin(t = -10),
    legend.spacing.y = unit(0, "pt")
  ) +
  
  scale_y_continuous(
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  labs(x = NULL, y = NULL, color = NULL)

p

#### Save output ####
dir.create("outputs", showWarnings = FALSE)

ggsave(
  plot = p,
  filename = "outputs/DamTrends_WGhats_Lollipop.png",
  width = 16,
  height = 15,
  dpi = 600,
  units = "cm"
)


