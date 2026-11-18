#EHD and DVC r project

#Necessary packages to import and work with excel and shapefiles
install.packages("readxl")
install.packages("sf")
install.packages("tigris")
install.packages("maps")
install.packages("egg")
install.packages("rmarkdown")
install.packages("ggpubr")

library(sf)
library(ggplot2)
library(readxl)
library(tidyverse)
library(tigris)
library(egg)
library(rmarkdown)
library(ggpubr)

#Reading each year of EHD/DVC reporting and making each sheet a data table 
"Dat2021" <- read_excel("~/Desktop/EHD-DVC-Statewide.xlsx", sheet = 1)
"Dat2022" <- read_excel("~/Desktop/EHD-DVC-Statewide.xlsx", sheet = 2)
"Dat2023" <- read_excel("~/Desktop/EHD-DVC-Statewide.xlsx", sheet = 3)
"Dat2024" <- read_excel("~/Desktop/EHD-DVC-Statewide.xlsx", sheet = 4)
"Dat2025" <- read_excel("~/Desktop/EHD-DVC-Statewide.xlsx", sheet = 5)

# Reading and plotting the deer grid shapefile, 
  dg <- read_sf("~/Desktop/State_grid_4mile")
  dg$Id <- (1:3150)
  st_crs(dg) # view coordinate system

  ggplot(dg) +
    geom_sf(aes(fill=dvc21))

# Reading Indiana border shapefile
  Border <- st_read("~/Desktop/Indiana_State_Boundary_2020") %>%
    st_union()

# Example code to remove 0 values from plotting and calculations
dg$dvc21[dg$dvc21==0 & dg$ehd21==0] = NA
dg$ehd21[dg$dvc21==0 & dg$ehd21==0] = NA

# Example code to draw a fitted trend line, doesn't work for almost any dataset
scatter.smooth(Dat2021$dvc_total,Dat2021$ehd_total
               ,xlab = "2021 Total Reported DVC Instances (# of Collisions)"
               ,ylab = "2021 Total Reported EHD Cases (# of Deer)"
               ,pch=19, cex= 0.5)

# Example code to create ggplot of grid with Indiana border overlay
ggplot() +
  geom_sf(data = dg, aes(fill=dvc21)) +
  geom_sf(data = Border, fill = "transparent", 
          color = "lightyellow", size = 1)

# Creating intersections index
intersections_index <- st_intersects(dg, Border, sparse = F) 

# Example code to exclude grid values outside Indiana
dg$dvc21 <- replace(dg$dvc21,!intersections_index,NA)

# creating matrix of ggplots
EHD_Plots <- ggarrange(EP21,EP22,EP23,EP24,EP25, nrow = 2, ncol = 3)
annotate_figure(EHD_Plots,
                top = text_grob("Indiana 2021-2025 Spatial Distribution of Reported EHD", 
                                color = "black", 
                                face = "bold", 
                                size = 16))
DVC_Plots <- ggarrange(DP21,DP22,DP23,DP24,DP25, nrow = 2, ncol = 3)
annotate_figure(DVC_Plots,
                top = text_grob("Indiana 2021-2025 Spatial Distribution of Reported DVC", 
                                color = "black", 
                                face = "bold", 
                                size = 16))

