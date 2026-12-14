# 111. -------------------------------------------------------------------------
# DATA MINING : data surface et prop°. CLC -------------------------------------
# -> Compute surface and proportion of each CLC classes 
# -> for each river (Lez, Mosson) and each Transect 

## Data ------------------------------------------------------------------------
if (!exists("CLC100_Lez")) {
  CLC100_Lez <- st_read(file.path(p.carto, "CLC_Buffer100_Lez_tot.shp"))
  CLC100_Lez <- st_transform(CLC100_Lez, 2154)
}

if (!exists("CLC100_Mosson")) {
  CLC100_Mosson <- st_read(file.path(p.carto, "CLC_Buffer100_Mosson_tot.shp"))
  CLC100_Mosson <- st_transform(CLC100_Mosson, 2154)
}

if (!exists("CLC100_Transect")) {
  CLC100_Transect <- st_read(file.path(p.carto, "CLC_Buffer100_tr.shp"))
  CLC100_Transect <- st_transform(CLC100_Transect, 2154)
  CLC100_Transect <- CLC100_Transect |>
    select(-c(transect, Spot))|> 
    rename("delete" = "Nom.Transe")
  CLC100_Transect$Nom.Transe <- CLC100_Transect$delete
  CLC100_Transect <- CLC100_Transect |>
    select(-c(delete)) |>
    filter(fid != 12) # transect M03 en trop sur la couche QGIS
}

if (!exists("CLC100_L020")) {
  CLC100_L020 <- st_read(file.path(p.carto, "CLC_Buffer100_L020.shp"))
  CLC100_L020 <- st_transform(CLC100_L020, 2154)
  CLC100_L020$Nom.Transe <- "L020"
}

# Not needed 
# if (!exists("CLC")) {
#   CLC <- st_read(file.path(p.carto, "CLC.shp"))
#   CLC <- st_transform(CLC, 2154)
# }


geom <- c("Lez", "Mosson")

for (g in geom) {
  sf <- get(paste0("CLC100_",g))
  sf$surface <- st_area(sf$geometry) # unité m²
  surf_area <- sum(sf$surface)
  df_surf <- sf |> 
    st_drop_geometry()|>
    group_by(Code_18) |>
    summarise(Surface_CLC = sum(surface, na.rm = TRUE))
  df_surf$River <- g
  df_surf$Surface_totale <- surf_area
  
  assign(paste0("Surface_",g),df_surf)
}
rm(sf,df_surf,surf_area)

CLC100_Transect_cplt <- rbind(CLC100_Transect, CLC100_L020)

transect <- unique(CLC100_Transect_cplt$Nom.Transe)
for (t in transect) {
  sf <- CLC100_Transect_cplt
  sf <- sf |>
    filter(Nom.Transe == t)
  sf$surface <- st_area(sf$geometry)
  surf_area <- sum(sf$surface)
  
  df_surf <- sf |> 
    st_drop_geometry()|>
    group_by(Code_18) |>
    summarise(Surface_CLC = sum(surface, na.rm = TRUE))
  df_surf$River <- t
  df_surf$Surface_totale <- surf_area
  
  assign(paste0("Surface_",t),df_surf)
}
rm(sf,df_surf,surf_area)

Surfaces <- rbind(Surface_L01,
                  Surface_L02,
                  Surface_L020,
                  Surface_L03,
                  Surface_L04,
                  Surface_M01,
                  Surface_M02,
                  Surface_M03,
                  Surface_Mosson,
                  Surface_Lez)

Surfaces$Proportion_CLC <- Surfaces$Surface_CLC/Surfaces$Surface_totale

Surfaces$Proportion_CLC <- gsub(" [1]","", Surfaces$Proportion_CLC)
Surfaces$Proportion_CLC <- as.numeric(Surfaces$Proportion_CLC)
