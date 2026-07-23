library(tidyverse)
library(sf)

# 1. Base Layer (Same as before: All sampled sites)
df_all_sampled <- df %>%
  mutate(Species = "Negative") %>%
  distinct(Location, .keep_all = TRUE)
points_base_sf <- st_as_sf(df_all_sampled, coords = c("Lon", "Lat"), crs = 4326)

# 2. Main Positive Layer (All positive species EXCEPT B_bovis)
df_positives_other <- df %>%
  pivot_longer(
    cols = c("Babesia_major", "Babesia_bigemina", "Babesia_occultans", "Babesia_spp"), # Excluded B_bovis here
    names_to = "Species",
    values_to = "Presence"
  ) %>%
  filter(Presence > 0)
points_positives_other_sf <- st_as_sf(df_positives_other, coords = c("Lon", "Lat"), crs = 4326)
points_other_jittered <- st_jitter(points_positives_other_sf, amount = 0.02)

dup <- duplicated(st_coordinates(points_positives_other_sf)) |
  duplicated(st_coordinates(points_positives_other_sf), fromLast = TRUE)

points_other_jittered <- points_positives_other_sf
points_other_jittered[dup, ] <- st_jitter(points_positives_other_sf[dup, ], amount = 0.02)

# 3. NEW Top Layer: ONLY B_bovis detections
df_bovis <- df %>%
  pivot_longer(
    cols = "Babesia_bovis",
    names_to = "Species",
    values_to = "Presence"
  ) %>%
  filter(Presence > 0)
points_bovis_sf <- st_as_sf(df_bovis, coords = c("Lon", "Lat"), crs = 4326)

# We can jitter B_bovis slightly too, or leave it true to its center
points_bovis_jittered <- st_jitter(points_bovis_sf, amount = 0.02)

ggplot() +
  # 1. Base Map Polygons
  geom_sf(data = shp, fill = "gray95", color = "black", linewidth = 0.3) +
  
  # 2. Baseline Layer: All sampled locations (Gray background)
  geom_sf(data = points_base_sf,
          aes(color = Species),
          size = 2.5, 
          alpha = 1) +
  
  # 3. Positive Layer: All species EXCEPT B_bovis
  geom_sf(data = points_other_jittered,
          aes(color = Species),
          size = 2.5, 
          alpha = 1) +
  
  # 4. NEW EXCLUSIVE LAYER: B_bovis drawn explicitly on top of everything else
  # Setting size = 3.2 makes it just slightly larger so it's impossible to miss!
  geom_sf(data = points_bovis_jittered,
          aes(color = Species),
          size = 2.5, 
          alpha = 1) +
  
  # 5. Regional Text Labels
  geom_sf_text(data = regions_centroids,
               aes(label = name),
               size = 3,
               fontface = "bold") +
  
  # 6. Legend Palette (Stays perfectly intact with your preferred order)
  scale_color_manual(
    name = "Babesia Detection",
    breaks = c("Negative", "Babesia_spp", "Babesia_bovis", "Babesia_bigemina", "Babesia_major", "Babesia_occultans"),
    values = c(
      "Negative"    = "gray80",   
      "Babesia_spp" = "#FF7F00",  # Orange
      "Babesia_bovis"     = "#377EB8",  # Blue
      "Babesia_bigemina"  = "#4DAF4A",  # Green
      "Babesia_major"     = "#E41A1C",  # Red
      "Babesia_occultans" = "#984EA3"   # Purple
    )
  ) +
  
  # Map features
  annotation_north_arrow(location = "tr", which_north = "true", style = north_arrow_fancy_orienteering) +
  annotation_scale(location = "bl", width_hint = 0.3) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank()
  )

#old map 
######Figure 1 CI95% positivity
ggplot(regions,
       aes(x = reorder(Region, prevalence),
           y = prevalence)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower,
                    ymax = upper),
                width = 0.2) +
  coord_flip() + 
  labs(
    x = NULL,
    y = "Percentage of positive for Babesia spp. (CI95%)"
  ) +
  theme(
    axis.text.y = element_text(size = 12, face = "bold"),
    axis.text.x = element_text(size = 12),
    axis.title.x = element_text(size = 13, face = "bold"),
    panel.grid.major.x = element_line(),
    panel.grid.major.y = element_line(),
  ) + geom_text(aes(label = paste0("n=", n_samples)),
                vjust = 1.5, hjust = -0.2,
                size = 3)

####plot extra for positives in %
ggplot(regions,
       aes(x = reorder(Region, Positive_Percent),
           y = Positive_Percent)) +
  geom_col(fill = "#2C7FB8", width = 0.8) +
  geom_text(aes(label = sprintf("%.1f%%", Positive_Percent)),
            hjust = -0.1,
            size = 3.5) +
  coord_flip() +
  labs(
    x = NULL,
    y = "Positive samples (%)",
    title = "Prevalence of positive samples by region"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 14, face = "bold")
  ) 
regions$Region_lab <- paste0(regions$Region,
                             " (n=", regions$n_samples, ")")
####Figure2 map 
points_sf <- st_as_sf(df,
                      coords = c("Lon", "Lat"),
                      crs = 4326)
points_regions <- st_as_sf(regions,
                           coords = c("Lon", "Lat"),
                           crs = 4326)
#region labels (from shp to use as centroids)
regions_centroids <- st_centroid(shp)

#adding positives 
points_sf$has_positive <- ifelse(points_sf$n_positive > 0, "Positive", "Negative")

ggplot() +
  geom_sf(data = shp, fill = "gray95", color = "black", linewidth = 0.3) +
  
  geom_sf(data = points_sf,
          aes(size = n_samples, color = has_positive),
          alpha = 0.9) +
  
  geom_sf_text(data = regions_centroids,
               aes(label = name),
               size = 3,
               fontface = "bold") +
  
  scale_size_continuous(name = "Samples collected",
                        range = c(2, 6)) +
  
  scale_color_manual(
    name = "Babesia spp. detection",
    values = c("Negative" = "steelblue",
               "Positive" = "red")
  ) +
  annotation_north_arrow(
    location = "tr",
    which_north = "true",
    style = north_arrow_fancy_orienteering
  ) +
  annotation_scale(
    location = "bl",
    width_hint = 0.3
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank()
  )

