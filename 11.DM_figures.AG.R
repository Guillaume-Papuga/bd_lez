# 11. --------------------------------------------------------------------------
# DATA MINING ------------------------------------------------------------------
# -> Figures to describe data structure 
## Presence-absence matrix ----------------------------------------------------- 

sp <- c(
  "coypus_2025", "lutra_2025",
  "coypus_2026", "lutra_2026"
)

for (s in sp) {
  y <- get(paste0("data_",s))
  rownames(y) <- y$transect
  year <- str_sub(s,-2,-1)
  if (year == 25) {
    y <- y[,2:6]
  }else{
    y <- y[,2:10] 
  }

  png(file.path(p.figures.dm,paste0("pz.abs.matrix.",s,".png")),
      width = 1000,
      height = 800)
  pheatmap(y,
           color = c("grey94", "#1F968BFF"),
           cluster_rows = FALSE,
           cluster_cols = FALSE,
           legend = TRUE,
           na_col = "lightgrey",
           angle_col = c("45"),
           legend_breaks = c(0,1),
           main = (paste0("Présence absence ",s)),
           fontsize = 20
           
  )
  dev.off()
}

## Palettes CLCL ---------------------------------------------------------------
code_CLC <- read.csv(file.path(p.carto,"/CLC_1-0__GPKG_WGS84G_FXX_2018-01-01/CLC_1-0__GPKG_WGS84G_FXX_2018-01-01/Info/Legend/Vector/CLC_legend.csv"),
                     sep = ";")
lab <- code_CLC |>
  st_drop_geometry() |>
  distinct(CLC_CODE, LABEL3)
labels_clc <- setNames(
  paste(lab$CLC_CODE, " : ", lab$LABEL3),
  lab$CLC_CODE
)

## Cartographie Lez-Mosson CLC -------------------------------------------------
### Couches communes -----------------------------------------------------------
comm_M <- st_read(file.path(p.carto, "/Communes_Mosson.shp"))
comm_M <- st_transform(comm_M, 2154)
comm_L <- st_read(file.path(p.carto, "/Communes_Lez.shp"))
comm_L <- st_transform(comm_L, 2154)
comm_ML <- rbind(comm_L,comm_M)
comm <- st_read(file.path(p.carto, "/composition-communale-region-occitanie/composition-communale-region-occitanie.shp"))
comm <- st_transform(comm, 2154)
communes <- comm[st_intersects(comm, st_union(comm_ML), sparse = FALSE), ]

### Couches CLC Lez-Mosson -----------------------------------------------------
CLC100_Lez <- st_read(file.path(p.carto, "CLC_Buffer100_Lez_tot.shp"))
CLC100_Lez <- st_transform(CLC100_Lez, 2154)

CLC100_Mosson <- st_read(file.path(p.carto, "CLC_Buffer100_Mosson_tot.shp"))
CLC100_Mosson <- st_transform(CLC100_Mosson, 2154)

### Carte ----------------------------------------------------------------------
png(file.path(p.figures.dm,paste0("habitat.png")),
    width = 1200,
    height = 800)
ggplot() +
  geom_sf(data = CLC100_Mosson, aes(fill = Code_18), color = NA) +
  geom_sf(data = CLC100_Lez, aes(fill = Code_18), color = NA) +
  geom_sf(data = communes  , fill = NA, color = "black", linewidth = 0.4) +
  
  scale_fill_viridis_d(option = "turbo",
                       labels = labels_clc,
                       name = "Classes CLC")+
  annotation_scale(location = "bl") +
  annotation_north_arrow(location = "tr", style = north_arrow_minimal()) +
  coord_sf(crs = 2154) +
  labs(title = "Occupation du sol le long de la Mosson et du Lez",
       caption = "Source : Corine Land Cover, Copernicus") +
  
  theme(
    legend.title = element_text(size = 14, face = "bold"),
    legend.text  = element_text(size = 14),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold")
  )
dev.off()


## Cartographie Transect CLC ---------------------------------------------------
CLC100_Transect <- st_read(file.path(p.carto, "CLC_Buffer100_tr.shp"))
CLC100_Transect <- st_transform(CLC100_Transect, 2154)
CLC100_Transect <- CLC100_Transect |>
  filter(fid != 12) # transect M03 en trop sur la couche QGIS

CLC100_L020 <- st_read(file.path(p.carto, "CLC_Buffer100_L020.shp"))
CLC100_L020 <- st_transform(CLC100_L020, 2154)
CLC100_L020$Nom.Transe <- "L020"

### Etiquettes transect légende ------------------------------------------------
etiquettes <- bind_rows(
  CLC100_L020    |> select(Nom.Transe),
  CLC100_Transect |> select(Nom.Transe)
) |>
  group_by(Nom.Transe) |>
  summarise(geometry = st_union(geometry), .groups = "drop") |>
  st_point_on_surface()

### River lines ----------------------------------------------------------------
Mosson_line <- st_read(file.path(p.carto, "Mosson 13km.shp"))
Mosson_line <- st_transform(Mosson_line, 2154)

Lez_line <- st_read(file.path(p.carto, "Lez 13km.shp"))
Lez_line <- st_transform(Lez_line, 2154)

### Carte ---------------------------------------------------------------------- 
png(file.path(p.figures.dm,paste0("habitat_transect.png")),
    width = 1200,
    height = 800)

ggplot() +
  geom_sf(data = Mosson_line,  color = "black")+
  geom_sf(data = Lez_line,  color = "black")+
  
  geom_sf(data = CLC100_L020, aes(fill = Code_18), color = NA) +
  geom_sf(data = CLC100_Transect, aes(fill = Code_18), color = NA) +
  
  geom_text_repel(
    data = etiquettes,
    aes(label = Nom.Transe, geometry = geometry),
    stat = "sf_coordinates",
    size = 4.5,
    fontface = "bold",
    bg.color = "white",   # contour blanc pour la lisibilité
    bg.r = 0.15,
    min.segment.length = 0,
    max.overlaps = Inf
  ) +
  scale_fill_viridis_d(option = "turbo",
                       labels = labels_clc,
                       name = "Classes CLC") +
  annotation_scale(location = "bl") +
  annotation_north_arrow(location = "tr", style = north_arrow_minimal()) +
  coord_sf(crs = 2154) +
  labs(title = "Occupation du sol le long de la Mosson et du Lez \n au niveau des transects échantillonnés",
       caption = "Source : Corine Land Cover, Copernicus") +
  theme(
    legend.title = element_text(size = 14, face = "bold"),
    legend.text  = element_text(size = 14),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold")
  )

dev.off()

## Pourcentage de recouvrement -------------------------------------------------
### Data -----------------------------------------------------------------------
source(file = file.path(paste0(dir, "/111.DM_dataCLC_proportion.AG.R")))

### Graphique Lez-Mosson ------------------------------------------------------- 

png(file.path(p.figures.dm,paste0("prop_habitat_river.png")),
    width = 1200,
    height = 800)
ggplot(Surfaces[22:53,], aes(x = River, y = Code_18)) +
  geom_point(aes(size = Proportion_CLC, fill = Code_18), shape = 21, color = "black") +
  scale_radius(range = c(0, 20), name = "Proportion") +
  scale_fill_viridis_d(option = "turbo",
                       labels = labels_clc,
                       name = "Classes CLC") +
  labs(x = "Rivière", y = "Code CLC",
       title = "Proportion des classes d'occupation du sol par Rivière",
       caption = "Source : Corine Land Cover, Copernicus") +
  theme_minimal()+
  theme(
    legend.title = element_text(size = 14, face = "bold"),
    legend.text  = element_text(size = 14),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold")
  )
dev.off()

### Graphique Transect ------------------------------------------------------- 
png(file.path(p.figures.dm,paste0("prop_habitat_transect.png")),
    width = 1200,
    height = 800)
ggplot(Surfaces[1:22,], aes(x = River, y = Code_18)) +
  geom_point(aes(size = Proportion_CLC, fill = Code_18), shape = 21, color = "black") +
  scale_radius(range = c(0, 20), name = "Proportion") +
  scale_fill_viridis_d(option = "turbo",
                       labels = labels_clc,
                       name = "Classes CLC") +
  labs(x = "Transect", y = "Code CLC",
       title = "Proportion des classes d'occupation du sol par transects",
       caption = "Source : Corine Land Cover, Copernicus") +
  theme_minimal()+
  theme(
    legend.title = element_text(size = 14, face = "bold"),
    legend.text  = element_text(size = 14),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold")
  )
dev.off()


## Abondance indices de présence ----------------------------------
### Data -----------------------------------------------------------------------

ab_lutra_coypus_2026 <- read.csv(file = file.path(p.proc.data, "abondance_lutra_coypus_2026_2026-12-11.csv"),
                            sep = ";")|>
  select(taxon_name,date_collecte,transect_id)|>
  mutate(N = 1)|>
  # group_by(transect_id,)|>
  summarise(N_indices = sum(N), .by = c(transect_id,taxon_name))|>
  rename("Transect" = "transect_id",
         "Espece" = "taxon_name")|>
  mutate(Annee = 2026)|>
  mutate(N_indices = -N_indices)

ab_lutra_coypus_2025 <- read.csv(file = file.path(p.proc.data, "abondance_lutra_coypus_2025_2026-12-10.csv"),
                                 sep = ";")|>
  select(Date_observation, Especes,Nom.Transe)|>
  mutate(N = 1)|>
  summarise(N_indices = sum(N), .by = c(Nom.Transe,Especes))|>
  rename("Transect" = "Nom.Transe",
         "Espece" = "Especes")|>
  mutate(Annee = 2025)

ab_lutra_coypus <- rbind(ab_lutra_coypus_2025, ab_lutra_coypus_2026)

### Histogramme par transect ----------------------------------------------------------------
png(file.path(p.figures.dm,paste0("cumul.indice.png")),
    width = 800,
    height = 300)
ggplot(ab_lutra_coypus, aes(x = Transect, y = N_indices,
                     fill = interaction(Annee, Espece))) +
  geom_col(aes(group = Espece)
           ,position = position_dodge(width = 1)
           )+
  scale_fill_manual(values = c(
    "2025.Lutra lutra"      = "thistle3",
    "2026.Lutra lutra"      = "rosybrown",
    "2025.Myocastor coypus" = "lightblue",
    "2026.Myocastor coypus" = "steelblue2"),
    labels = c("L.lutra (2025)",
               "L.lutra (2026)",
               "M.coypus (2025)",
               "M.coypus (2026)")) +
  theme_light() +
  labs(title = "Nombre cumulé d'indices pour chaque espèce",
       y = "Nombre cumulé d'indices de présence", x = "Transects",
       fill= "Espèce par année")
dev.off()


### Histogramme indices cumulés par année --------------------------------------
ab_lutra_coypus_2026 <-ab_lutra_coypus_2026|>
  mutate(N_indices = abs(N_indices))
ab_lutra_coypus <- rbind(ab_lutra_coypus_2025, ab_lutra_coypus_2026)


png(file.path(p.figures.dm,paste0("cumul.annee.png")),
    width = 800,
    height = 300)
ggplot(ab_lutra_coypus, aes(x = Annee, y = N_indices,
                            fill = interaction(Annee, Espece))) +
  geom_col(aes(group = Espece)
           ,position = position_dodge(width = 1)
  )+
  scale_fill_manual(values = c(
    "2025.Lutra lutra"      = "thistle3",
    "2026.Lutra lutra"      = "rosybrown",
    "2025.Myocastor coypus" = "lightblue",
    "2026.Myocastor coypus" = "steelblue2"),
    labels = c("L.lutra (2025)",
               "L.lutra (2026)",
               "M.coypus (2025)",
               "M.coypus (2026)")) +
  theme_light() +
  labs(title = "Nombre cumulé d'indices pour chaque espèce",
       y = "Nombre cumulé d'indices de présence", x = "Transects",
       fill= "Espèce par année")
dev.off()








