# Static objects for use in the UI and server functions

library(sf)
data_shp <- st_read("./InputFiles/CaseStudyAttributes.shp")

krycklan_bounds <- st_read("./InputFiles/KrycklanCatchment.shp")

krycklan_channels <- st_read("./InputFiles/KrycklanForestDitches.shp")
