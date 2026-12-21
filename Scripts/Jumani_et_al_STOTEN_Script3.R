#### Jumani et al STOTEN ####
# Script 3 - Dam density and fish richness

# Libraries ####

library(tidyverse)
library(sf)
library(ggrepel)

# Load data ####

gpkg_path <- "data/WG_river_origin_dams.gpkg"

dams <- st_read(gpkg_path, layer = "dams") %>%
  st_drop_geometry()

basin_df <- st_read(gpkg_path, layer = "fish_rich_by_basin") %>%
  rename(
    basin = Basin,
    direction = Direction,
    river_length_km = BasinRivLth_km,
    fish_richness_100km = FishRichness100kmRiv,
    pct_threatened = PctThreatened
  )

# Prepare dam attributes ####

damdf <- dams %>%
  filter(
    saddle_dam != 1) %>%
  mutate(
    existing = as.integer(status == "Existing"),
    proposed = as.integer(status == "Proposed")
  )

# Basin-level dam counts ####

dam_counts <- damdf %>%
  group_by(basin) %>%
  summarise(
    n_existing = sum(existing),
    n_proposed = sum(proposed),
    n_all = n_existing + n_proposed,
    .groups = "drop"
  )

# Calculate dam density ####

# Both scenarios use the same basin river-length denominator.

basin_plot <- basin_df %>%
  inner_join(dam_counts, by = "basin") %>%
  mutate(
    existing_dam_density = if_else(
      river_length_km > 0,
      n_existing / river_length_km * 100,
      NA_real_
    ),
    
    future_dam_density = if_else(
      river_length_km > 0,
      n_all / river_length_km * 100,
      NA_real_
    ),
    
    dam_density_change = future_dam_density - existing_dam_density
  )

# Prepare plotting data ####

# Retain basins with an increase in dam density.
# Red outlines identify basins with no existing dams
# but at least one proposed dam.

plot_df <- basin_plot %>%
  filter(
    dam_density_change > 0,
    direction %in% c("East", "West"),
    !is.na(fish_richness_100km),
    !is.na(pct_threatened)
  ) %>%
  mutate(
    free_flowing = n_existing == 0 & n_proposed > 0
  )

# Select basins for labeling ####

# Label free-flowing basins and basins with substantial
# density increases and high fish richness.

richness_threshold <- quantile(
  plot_df$fish_richness_100km,
  0.75,
  na.rm = TRUE
)

label_df <- plot_df %>%
  filter(
    free_flowing |
      (dam_density_change > 1 &
         fish_richness_100km >= richness_threshold)
  )

# Figure 6: Dam density and fish richness ####

bp1 <- ggplot(
  plot_df,
  aes(
    x = dam_density_change,
    y = fish_richness_100km,
    size = pct_threatened
  )
) +
  
  # Main bubbles
  geom_point(
    aes(fill = direction),
    colour = "black",
    shape = 21,
    stroke = 0.4,
    alpha = 0.4
  ) +
  
  # Red outlines for currently free-flowing basins
  geom_point(
    data = filter(plot_df, free_flowing),
    fill = NA,
    colour = "red",
    shape = 21,
    stroke = 1.5,
    show.legend = FALSE
  ) +
  
  # Basin labels
  geom_text_repel(
    data = label_df,
    aes(label = basin),
    size = 3,
    show.legend = FALSE,
    max.overlaps = Inf,
    seed = 123
  )

# Figure formatting ####

bp1 <- bp1 +
  
  # Flow direction colors
  scale_fill_manual(
    values = c(
      "West" = "skyblue",
      "East" = "orange"
    ),
    name = "Direction"
  ) +
  
  # Bubble sizes
  scale_size_continuous(
    name = "% Threatened species",
    range = c(2, 10)
  ) +
  
  # Legend formatting
  guides(
    size = guide_legend(
      override.aes = list(
        fill = "grey70",
        colour = "black",
        stroke = 0.4,
        alpha = 0.5
      )
    ),
    fill = guide_legend(
      override.aes = list(
        size = 5,
        colour = "black",
        stroke = 0.4,
        alpha = 0.4
      )
    )
  ) +
  
  labs(
    x = "Change in dam density (dams per 100 km)",
    y = "Fish richness per 100 km river length"
  ) +
  
  theme_classic()

# Display figure
bp1

# Save figure ####

dir.create("outputs", showWarnings = FALSE)

ggsave(
  plot = bp1,
  filename = "outputs/DamFishDensity_ThreatenedSpecies.png",
  width = 22,
  height = 17,
  dpi = 500,
  units = "cm"
)
