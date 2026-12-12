#Habitat diversity of each slope from the Phase 1 habitat polygons 
#calculated from the proportion of mapped area in each habitat code

library(sf)
library(dplyr)
library(vegan)

#reading the polygon layers 
north <- st_drop_geometry(st_read("northphase1fixedgeo.gpkg", quiet = TRUE))
south <- st_drop_geometry(st_read("southphase1fixedgeo.gpkg", quiet = TRUE))

#total area (ha) of each habitat code, adding together habitats split into more than one polygon
north.area <- north %>% group_by(phase1) %>% summarise(area = sum(area))
south.area <- south %>% group_by(phase1) %>% summarise(area = sum(area))

#number of habitat types, Shannon diversity (H'), evenness (J') and Simpson diversity (1 - D)
habitat.diversity <- data.frame(
  plot = c("North", "South"),
  habitats = c(nrow(north.area), nrow(south.area)),
  shannon = c(diversity(north.area$area, index = "shannon"),
              diversity(south.area$area, index = "shannon")),
  simpson = c(diversity(north.area$area, index = "simpson"),
              diversity(south.area$area, index = "simpson"))
)
habitat.diversity$evenness <- habitat.diversity$shannon / log(habitat.diversity$habitats)

habitat.diversity
write.csv(habitat.diversity, "habitatdiversity.csv", row.names = FALSE)