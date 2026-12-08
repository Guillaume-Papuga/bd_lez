# 111. -------------------------------------------------------------------------
# DATA MINING : data surface et prop°. CLC -------------------------------------
# -> Compute surface and proportion of each CLC classes 
# -> for each river (Lez, Mosson) and each Transect 

## Data ------------------------------------------------------------------------
CLC100_Lez <- st_read(file.path(p.carto, "CLC_Buffer100_Lez_tot.shp"))
CLC100_Lez <- st_transform(CLC100_Lez, 2154)

CLC100_Mosson <- st_read(file.path(p.carto, "CLC_Buffer100_Mosson_tot.shp"))
CLC100_Mosson <- st_transform(CLC100_Mosson, 2154)

CLC100_Transect <- st_read(file.path(p.carto, "CLC_Buffer100_tr.shp"))
CLC100_Transect <- st_transform(CLC100_Transect, 2154)

CLC <- st_read(file.path(p.carto, "CLC.shp"))
CLC <- st_transform(CLC, 2154)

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

transect <- unique(Buffer100_Transect$Nom.Transe)
for (t in transect) {
  sf <- CLC100_Transect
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
                  Surface_L03,
                  Surface_L04,
                  Surface_M01,
                  Surface_M02,
                  Surface_M03,
                  Surface_Mosson,
                  Surface_Lez)

Surfaces$Proportion_CLC <- Surfaces$Surface_CLC/Surfaces$Surface_totale