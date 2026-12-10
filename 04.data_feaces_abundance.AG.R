# 04
# FEACES ABUNDANCE -------------------------------------------------------------
# -> Links feaces points to transect name for 2025 session
## Data ------------------------------------------------------------------------
CLC100_Transect <- st_read(file.path(p.carto, "CLC_Buffer100_tr.shp"))
# CLC100_Transect <- st_transform(CLC100_Transect, 2154)
CLC100_Transect <- CLC100_Transect |>
  select(-c(transect, Spot))|> 
  rename("delete" = "Nom.Transe")
CLC100_Transect$Nom.Transe <- CLC100_Transect$delete
CLC100_Transect <- CLC100_Transect |>
  select(-c(delete))|>
  filter(fid != 12) # transect M03 en trop sur la couche QGIS
CLC100_Transect <- st_transform(CLC100_Transect, 2154)

abundance <- read.csv2(file.path(p.raw.data, "/abondance_lutra_coypus_2025.csv"))
abundance$Y <- substr(abundance$Point.GPS, start = 1, stop = 9)
abundance$X <- substr(abundance$Point.GPS, start = 12, stop = 19)

abundance <- abundance |> 
  select(Date_observation, Especes, X, Y)
abundance_sf <- st_as_sf(abundance, coords = c("X","Y"))
abundance_sf <- st_set_crs(abundance_sf, 4326) 
abundance_sf <- st_transform(abundance_sf, 2154)

# CLC100_Transect <- CLC100_Transect |>
#   filter(Nom.Transe == "M03")

res.strict <- st_join(abundance_sf, CLC100_Transect["Nom.Transe"], join = st_intersects) # M02 fonctionne pas du coup
res.strict[91:94, 3] <- "M02" # fais à la main mais à auto  
res.strict[60:62, 3] <- "M02" # fais à la main mais à auto  

# DUPPLIQUE ARTIFICIELLEMENT LES DONNEES ATTENTION 
# res.freed <- st_join(abundance_sf, CLC100_Transect["Nom.Transe"],
#                join = st_is_within_distance, dist = 500)  # 500 m de tolérance

write.csv2(res.strict, file.path(p.proc.data, paste0("/abondance_lutra_coypus_2025_",date,".csv")),
           row.names = F)
  
