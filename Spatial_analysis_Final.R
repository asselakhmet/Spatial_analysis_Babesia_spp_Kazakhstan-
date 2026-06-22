#importing shape files (Kazakhstan)
setwd("~/Desktop/Assel/Бабезия/Papers2026")
install.packages("sf")   # run once
library(sf)
library(ggplot2)

#upload my data
df <- read.csv("villages3.csv", sep = ";")
regions <- read.csv("Regions3.csv" , sep = ";")

#change column names
colnames(df) <- c("Location", "Lat", "Lon", "n_samples", "n_positives")
colnames(regions) <- c("Region", "n_samples", "n_positives", "Lat", "Lon")
sum(regions$n_positives)
sum(regions$n_samples)

#SPATIAL analysis to transform data
library(sf)
coords <- data.frame(Lon = df$Lon, Lat = df$Lat)
sf_points <- st_as_sf(coords, coords = c("Lon", "Lat"), crs = 4326)
sf_points <- st_transform(sf_points, 3857)  # or UTM zone for your region
coords_proj <- st_coordinates(sf_points)

#k nearest neighbours analysis
library(spdep)
nb <- knn2nb(knearneigh(coords_proj, k = 5))
lw <- nb2listw(nb, style = "W")

#GAM model 
library(mgcv)
model_new <- gam(cbind(n_positives, n_samples - n_positives) ~ s(Lon, Lat, k = 20),
                 data=df,
                 family = binomial,
                 method = "REML")
summary(model_new)

#Moran's I test
moran.test(residuals(model_new, type = "pearson"), lw)
