#importing shape files (Kazakhstan)
setwd("~/Desktop/Assel/Бабезия/Papers2026")
library(sf)
library(ggplot2)
library(ggspatial)
library(dplyr)
library(binom)
#import shape file
shp <- st_read("~/Desktop/Assel/Бабезия/Papers2026/kz_shp/kz.shp")

#upload my data
df <- read.csv("updated_regions.csv", sep = ";")
regions <- read.csv("Regions3.csv" , sep = ";")
species <- read.csv("regions_by_species.csv" , sep = ";")

colnames(df) <- c("Location", "Lat", "Lon", "n_samples", "n_positives")
colnames(regions) <- c("Region", "n_samples", "n_positives", "Lat", "Lon")
####Figure1 Barplot positive by regions in proportions

#mutate data
regions <- regions %>%
  mutate(Positive_Percent = 100 * n_positives / n_samples)
regions$Region_lab <- paste(regions$Region,
                             " (n=", regions$n_samples, ")")
regions <- regions %>%
  rowwise() %>%
  mutate(
    prevalence = 100 * n_positives / n_samples,
    lower = 100 * binom.confint(n_positives, n_samples,
                                method = "wilson")$lower,
    upper = 100 * binom.confint(n_positives, n_samples,
                                method = "wilson")$upper
  )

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

