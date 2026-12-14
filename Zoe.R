###################################
#           SCRIPT 01             #
#     Created the 10/11/2026      #
#    Modified the 14/12/2026      #
###################################

#00.SETTINGS ---------------------------------------------------------------------
##01.Set the path ----------------------------------------------------------------
dir <- getwd()
p.raw.data <- file.path(paste0(dir, "/data/raw"))
p.proc.data <- file.path(paste0(dir, "/data/processed"))
p.carto <- file.path(paste0(dir, "/data/couches-carto"))

##02.Packages ---------------------------------------------------------------------
  # Packages to manipulate data
library("dplyr") #data
library("tidyr") #data
library("lubridate") #date manipulations
  
  # Packages to do beautiful figures
  ##Graphics
library("ggplot2") 
library("sf")   #maps
library("maps") #maps
library("ggspatial") #maps

  #Package to extract GBif data
# library("rgbif")

##03.Time stamps for files' name -----------------------------------------------
today <- today()


##04.Load data lutra/coypus ----------------------------------------------------
###041.Data M1 GEB 2025---------------------------------------------------------
lutra25 <- read.csv(file.path(paste0(dir, "/data/processed/lutra_presence_2025_2026-12-11.csv")), 
                    header = T, sep = ";", dec = "."
                    )
coypus25 <- read.csv(file.path(paste0(dir, "/data/processed/coypus_presence_2025_2026-12-11.csv")), header = T, sep = ";", dec = ".") #raw data coypus

###042.Data M2 GEB 2025---------------------------------------------------------
lutra26 <- read.csv(file.path(paste0(dir, "/data/processed/lutra_presence_2026_2026-12-11.csv")), header = T, sep = ";", dec = ".") #raw data lutra
coypus26 <- read.csv(file.path(paste0(dir, "/data/processed/coypus_presence_2026_2026-12-11.csv")), header = T, sep = ";", dec = ".") #raw data coypus

#1.0.DATA PRETREATMENT ------------------------------------------------------------
lutra25$species <- "Lutra lutra"
lutra25 <- lutra25 %>%
  rename("10-01-2025" = "X01.10.2025",
         "09-11-2025" = "X09.11.2025",
         "12-11-2025" = "X12.11.2025",
         "16-11-2025" = "X16.11.2025",
         "18-11-2025" = "X18.11.2025")

lutra26$species <- "Lutra lutra"
lutra26 <- lutra26 %>%
  rename("13-11-2026" = "X13.11.2026",
         "17-11-2026" = "X17.11.2026",
         "18-11-2026" =  "X18.11.2026",
         "21-11-2016" =  "X21.11.2016",
         "25-11-2026" = "X25.11.2026",
         "27-11-2026" = "X27.11.2026",
         "29-11-2026" = "X29.11.2026",
         "02-12-2026" = "X02.12.2026",
         "11-12-2026" = "X11.12.2026" 
  )

coypus25$species <- "Myocastor coypus"
coypus25 <- coypus25 %>%
  rename("10-01-2025" = "X01.10.2025",
         "09-11-2025" = "X09.11.2025",
         "12-11-2025" = "X12.11.2025",
         "16-11-2025" = "X16.11.2025",
         "18-11-2025" = "X18.11.2025")

coypus26$species <- "Myocastor coypus"
coypus26 <- coypus26 %>%
  rename("13-11-2026" = "X13.11.2026",
         "17-11-2026" = "X17.11.2026",
         "18-11-2026" =  "X18.11.2026",
         "21-11-2016" =  "X21.11.2016",
         "25-11-2026" = "X25.11.2026",
         "27-11-2026" = "X27.11.2026",
         "29-11-2026" = "X29.11.2026",
         "02-12-2026" = "X02.12.2026",
         "11-12-2026" = "X11.12.2026" 
  )

#2.0.EXPLORATION DES DONNEES ---------------------------------------------------
##2.1.Occasions positive (détection de présence lutra/coypus) par transect------
###Sum per transects
lutra25 <- lutra25 %>%
  mutate(
    tot_t25 = rowSums(across(2:6), na.rm = TRUE)
    )

lutra26 <- lutra26 %>%
  mutate(
    tot_t26 = rowSums(across(2:10), na.rm = TRUE)
  )

coypus25 <- coypus25 %>%
  mutate(
    tot_t25 = rowSums(across(2:6), na.rm = TRUE)
  )

coypus26 <- coypus26 %>%
  mutate(
    tot_t26 = rowSums(across(2:10), na.rm = TRUE)
  )

### Bind tables
lutra_all <- full_join(lutra25, lutra26, by = "transect")
lutra_all <- lutra_all[,-7] #delete duplicate
lutra_all <- lutra_all %>%
  mutate(
    tot_t_all = tot_t25+ tot_t26
  )

coypus_all <- full_join(coypus25, coypus26, by = "transect")
coypus_all <- coypus_all[,-7] #delete duplicate
coypus_all <- coypus_all %>%
  mutate(
    tot_t_all = rowSums(cbind(tot_t25, tot_t26), na.rm = TRUE)
  )

##2.2.Plot number of positive occasion/transects -------------------------------
###2.21.LUTRA -------------------------------------------------------------------
####2.211.2025--------------------------------------------------------------------
ggplot(lutra25, aes(x = transect , y = tot_t25)) +
  geom_col(fill = "thistle3") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Nombre d'occasions positives",
       title = "Nombre cumulé d'occasions positives à la détection
       de L. lutra par transect en 2025")

####2.212.2026--------------------------------------------------------------------
ggplot(lutra26, aes(x = transect , y = tot_t26)) +
  geom_col(fill = "rosybrown") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Nombre d'occasions positives",
       title = "Nombre cumulé d'occasions positives à la détection
       de L. lutra par transect en 2026")

####2.213.All years---------------------------------------------------------------
plot_lutra <- lutra_all %>%
  select(transect, tot_t25, tot_t26) %>%
  pivot_longer(
    cols = c(tot_t25, tot_t26),
    names_to = "year",
    values_to = "n_tot"
  ) %>%
  mutate(species = "Lutra lutra")

ggplot(plot_lutra,
       aes(x = transect,
           y = n_tot,
           fill = year)) +
  geom_col(position = "dodge") + 
  theme_light()  +
  scale_fill_manual(values = c(
    "tot_t25"      = "thistle3",
    "tot_t26"      = "rosybrown"),
    labels = c("2025",
               "2026")
    ) +
  labs(
    x = "Transects",
    y = "Nombre d'occasions positives",
    fill = "Année",
    title = "Nombre cumulé d'occasions positives à la détection
       de L. lutra par transect par an"
  )

plot_lutra2 <- plot_lutra %>%
  mutate(
    n_tot2 = case_when(
      year == "tot_t26" ~ -n_tot,
      TRUE ~ n_tot
    )
  )

ggplot(plot_lutra2,
       aes(x = transect,
           y = n_tot2,
           fill = year)) +
  geom_col() + 
  theme_light() +
  scale_fill_manual(values = c(
    "tot_t25"      = "thistle3",
    "tot_t26"      = "rosybrown"),
    labels = c("2025",
               "2026")
    )  +
  labs(
    x = "Transects",
    y = "Nombre d'occasions positives",
    fill = "Année",
    title = "Nombre cumulé d'occasions positives à la détection
       de L. lutra par transect par année"
  )
    

###2.22.COYPUS -----------------------------------------------------------------
####2.221.2025------------------------------------------------------------------
ggplot(coypus25, aes(x = transect , y = tot_t25)) +
  geom_col(fill = "lightblue") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Nombre d'occasions positives",
       title = "Nombre cumulé d'occasions positives à la détection
       de M. coypus par transect en 2025")

####2.222.2026------------------------------------------------------------------
ggplot(coypus26, aes(x = transect , y = tot_t26)) +
  geom_col(fill = "steelblue2") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Nombre d'occasions positives",
       title = "Nombre cumulé d'occasions positives à la détection
       de M. coypus par transect en 2026")

####2.223.All years-------------------------------------------------------------
plot_coypus <- coypus_all %>%
  select(transect, tot_t25, tot_t26) %>%
  pivot_longer(
    cols = c(tot_t25, tot_t26),
    names_to = "year",
    values_to = "n_tot"
  ) %>%
  mutate(species = "Myocastor coypus")

ggplot(plot_coypus,
       aes(x = transect,
           y = n_tot,
           fill = year)) +
  geom_col(position = "dodge") + 
  theme_light() +
  scale_fill_manual(values = c(
    "tot_t25"      = "lightblue",
    "tot_t26"      = "steelblue2"),
    labels = c("2025",
               "2026")) +
  labs(x = "Transects", y = "Nombre d'occasions positives",
       title = "Nombre cumulé d'occasions positives à la détection
       de M. coypus par transect par an")

plot_coypus2 <- plot_coypus %>%
  mutate(
    n_tot2 = case_when(
      year == "tot_t26" ~ -n_tot,
      TRUE ~ n_tot
    )
  )

ggplot(plot_coypus2,
       aes(x = transect,
           y = n_tot2,
           fill = year)) +
  geom_col() +
  scale_fill_manual(values = c(
    "tot_t25"      = "lightblue",
    "tot_t26"      = "steelblue2"),
    labels = c("2025",
               "2026")
    )+
  theme_light() +
  labs(x = "Transects", y = "Nombre d'occasions positives",
       fill = "Année",
       title = "Nombre cumulé d'occasions positives à la détection
       de M. coypus par transect par an")


###2.23. SP -----------------------------------------------------------------------
plot_all <- bind_rows(plot_lutra, plot_coypus) %>%
  mutate(
    n_tot2 = ifelse(year == "tot_t26", -n_tot, n_tot)
  )

ggplot(plot_all, aes(x = transect, y = n_tot2,
                 fill = interaction(species, year))) +
    geom_col(aes(group = species),
             position = position_dodge(width = 0.8)) +
    scale_fill_manual(values = c(
      "Lutra lutra.tot_t25"      = "thistle3",
      "Myocastor coypus.tot_t25" = "lightblue",
      "Lutra lutra.tot_t26"      = "rosybrown",
      "Myocastor coypus.tot_t26" = "steelblue2"),
    labels = c("L.lutra (2025)",
               "M.coypus (2025)",
               "L.lutra (2026)",
               "M.coypus (2026)")) +
    theme_light() +
    labs(title = "Nombre cumulé d'occasions positives à la détection
         des deux espèces par transect", y = "Nombre cumulé d'occasion positives", x = "Transects",
       fill= "Espèce par année")
    

##3.Presence abscence ----------------------------------------------------------
###3.1.Map ----------------------------------------------------------------------
# Add coordinates
coords <- tibble::tribble(
  ~transect_id, ~longitude, ~latitude,
  "L01",  3.877583,  43.649053,
  "L02",  3.891882,  43.636922,
  "L020", 3.8916794,  43.633211,
  "L03",  3.897472,  43.610037,
  "L04",  3.904098, 43.592512,
  "M01",  3.807342,  43.634319,
  "M02",  3.819479,  43.607017,
  "M03",  3.812337,  43.571335
)

plot_all <- plot_all %>% 
  mutate(transect_id = stringr::str_extract(toupper(transect), "[LM]0\\d+")) %>% 
  left_join(coords, by = "transect_id")

# Map
ggplot(plot_all) +
  aes(x = longitude, y = latitude, group = transect) +
  geom_point(color = "black") +
  coord_quickmap()


monde <- map_data("world")

# Dimensions d'un rectangle, en degrés (à ajuster selon l'échelle de la carte)
w <- 0.004   # largeur d'un rectangle
h <- 0.003   # hauteur

donnees25 <- plot_all %>%
  filter(year == "tot_t25") %>%
  mutate(
    remplissage = ifelse(n_tot >= 1, as.character(species), "Absente"),
    decal = ifelse(species == "Lutra lutra", 0, 1),
    xmin = longitude + (decal - 1) * w,
    xmax = longitude + decal * w,
    ymin = latitude - h / 2,
    ymax = latitude + h / 2
  )

ggplot() +
  geom_polygon(data = monde,
               aes(x = long, y = lat, group = group),
               fill = "white", color = "grey50") +
  geom_rect(data = donnees25,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                fill = remplissage),
            color = "black", linewidth = 0.3) +
  scale_fill_manual(
    name = NULL,
    values = c("Lutra lutra"       = "thistle3", 
               "Myocastor coypus"  = "lightblue", 
               "Absente"           = "white"),
    breaks = c("Lutra lutra", "Myocastor coypus", "Absente"),
    labels = c("L.lutra (présente)",
               "M.coypus (présent)",
               "Absente")
  ) +
  coord_quickmap(xlim = range(donnees25$longitude, na.rm = TRUE) + c(-0.03, 0.03),
                 ylim = range(donnees25$latitude,  na.rm = TRUE) + c(-0.03, 0.03)) +
  labs(x = "Longitude", y = "Latitude",
       title = "Présence/abscence des deux espèces 
       sur le Lez et la Mosson en 2025")

# Data presence/absence
donnees26 <- plot_all %>%
  filter(year == "tot_t26") %>%
  mutate(
    remplissage = ifelse(n_tot >= 1, as.character(species), "Absente"),
    decal = ifelse(species == "Lutra lutra", 0, 1),
    xmin = longitude + (decal - 1) * w,
    xmax = longitude + decal * w,
    ymin = latitude - h / 2,
    ymax = latitude + h / 2
  )

# Limites communales -----------------------------------------------------------
comm_M <- st_read(file.path(p.carto, "/Communes_Mosson.shp"))
comm_M <- st_transform(comm_M, 4326) #projection WGS84
comm_L <- st_read(file.path(p.carto, "/Communes_Lez.shp"))
comm_L <- st_transform(comm_L, 4326) #projection WGS84
comm_ML <- rbind(comm_L,comm_M)
comm <- st_read(file.path(p.carto, "/composition-communale-region-occitanie.shp"))
comm <- st_transform(comm, 4326) #projection WGS84
communes <- comm[st_intersects(comm, st_union(comm_ML), sparse = FALSE), ]

# Ruisseau ---------------------------------------------------------------------
lez <- st_read(file.path(p.carto, "/Lez.gpkg"))
lez <- st_transform(lez, 4326) #projection WGS84
mosson <- st_read(file.path(p.carto, "/Mosson.gpkg"))
mosson <- st_transform(mosson, 4326) #projection WGS84

ggplot() +
  geom_polygon(data = monde,                                                   #couche de base
               aes(x = long, y = lat, group = group),
               fill = "white", color = "grey50") +
  geom_sf(data = communes  , fill = NA, color = "grey", linewidth = 0.4) +     #limites communales
  geom_sf(data = lez  , fill = NA, color = "cadetblue2", linewidth = 0.7) +      #tracé du Lez 
  geom_sf(data = mosson  , fill = NA, color = "cadetblue2", linewidth = 0.7) +   #tracé de la Mosson 
  geom_rect(data = donnees25,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,   #coordonnées du rectangle
                fill = remplissage),                                  #couleur de remplissage = absence ou présence de l'espèce
            color = "black", linewidth = 0.3) +                       #contours du rectangle
  scale_fill_manual(
    name = NULL,
    values = c("Lutra lutra"       = "thistle3", 
               "Myocastor coypus"  = "lightblue", 
               "Absente"           = "white"),
    breaks = c("Lutra lutra", "Myocastor coypus", "Absente"),
    labels = c("Lutra lutra (présente)",
               "Myocastor coypus (présent)",
               "Absente")
  ) +
  coord_sf(xlim = range(donnees25$longitude, na.rm = TRUE) + c(-0.01, 0.01),    #xlim de la carte
           ylim = range(donnees25$latitude,  na.rm = TRUE) + c(-0.01, 0.01),    #ylim de la carte
           crs = 4326) +                                                        #projection WGS84
  labs(x = "Longitude", y = "Latitude",
       title = "Cartographie des présences/absences de
       L. lutra et M. coypus détectées en 2025")+
  annotation_scale(location = "bl") +                               #bl = bottom left, set up manually with pad_x et pad_y = unit(0.05, "cm")
  annotation_north_arrow(height = unit(0.8, "cm"),                  #taille de la flèche (hauteur)
                         width = unit(0.8, "cm"),                   #taille de la flèche (largeur)
                         style = north_arrow_fancy_orienteering(),
                         location = "tr",                           #tr = top right
                         )


ggplot() +
  geom_polygon(data = monde,                                                   #couche de base
               aes(x = long, y = lat, group = group),
               fill = "white", color = "grey50") +
  geom_sf(data = communes  , fill = NA, color = "grey", linewidth = 0.4) +     #limites communales
  geom_sf(data = lez  , fill = NA, color = "cadetblue2", linewidth = 0.7) +      #tracé du Lez 
  geom_sf(data = mosson  , fill = NA, color = "cadetblue2", linewidth = 0.7) +   #tracé de la Mosson 
  geom_rect(data = donnees26,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,   #coordonnées du rectangle
                fill = remplissage),                                  #couleur de remplissage = absence ou présence de l'espèce
            color = "black", linewidth = 0.3) +                       #contours du rectangle
  scale_fill_manual(
    name = NULL,
    values = c("Lutra lutra"       = "rosybrown", 
               "Myocastor coypus"  = "steelblue2", 
               "Absente"           = "white"),
    breaks = c("Lutra lutra", "Myocastor coypus", "Absente"),
    labels = c("Lutra lutra (présente)",
               "Myocastor coypus (présent)",
               "Absente")
  ) +
  coord_sf(xlim = range(donnees26$longitude, na.rm = TRUE) + c(-0.01, 0.01),    #xlim de la carte
           ylim = range(donnees26$latitude,  na.rm = TRUE) + c(-0.01, 0.01),    #ylim de la carte
           crs = 4326) +                                                        #projection WGS84
  labs(x = "Longitude", y = "Latitude",
       title = "Cartographie des présences/absences de
       L. lutra et M. coypus détectées en 2026")+
  annotation_scale(location = "bl") +                               #bl = bottom left, set up manually with pad_x et pad_y = unit(0.05, "cm")
  annotation_north_arrow(height = unit(0.8, "cm"),                  #taille de la flèche (hauteur)
                         width = unit(0.8, "cm"),                   #taille de la flèche (largeur)
                         style = north_arrow_fancy_orienteering(),
                         location = "tr"                           #tr = top right
  )


##4.Abondance des échantillons -------------------------------------------------
###4.1.Data --------------------------------------------------------------------
feces25 <- read.csv2(file.path(paste0(dir, "/data/processed/abondance_lutra_coypus_2025_2026-12-10.csv")), 
                    header = T, sep = ";", dec = ".", encoding = "latin1")
feces26 <- read.csv2(file.path(paste0(dir, "/data/processed/abondance_lutra_coypus_2026_2026-12-11.csv")), 
                     header = T, sep = ";", dec = ",")

head(feces25)
head(feces26)

# ###4.2.Plots -------------------------------------------------------------------
#cf Albane

###4.3.Map ---------------------------------------------------------------------
# Data
coords

kk25 <- feces25 %>% 
  mutate(transect_id = stringr::str_extract(toupper(Nom.Transe), "[LM]0\\d+")) %>% 
  left_join(coords, by = "transect_id")
kk25 <- kk25[, -c(3, 4)]

kk25_tr <- kk25 %>%
  group_by(transect_id) %>%
  summarise(
    n_tot = n(),
    n_lutra = sum(Especes == "Lutra lutra", na.rm = TRUE),
    prop_lutra = n_lutra / n_tot,
    n_coypus = sum(Especes == "Myocastor coypus", na.rm = TRUE),
    prop_coypus = n_coypus / n_tot
  ) %>%
  add_row(transect_id = "L020", n_tot = NA, n_lutra = NA, n_coypus = NA, .after = 2)

kk25_tr <- kk25_tr %>% 
  mutate(transect_id = stringr::str_extract(toupper(transect_id), "[LM]0\\d+")) %>% 
  left_join(coords, by = "transect_id")

kk25_tr

ggplot() +
  geom_polygon(data = monde,                                                   #couche de base
               aes(x = long, y = lat, group = group),
               fill = "white", color = "grey50") +
  geom_sf(data = communes  , fill = NA, color = "grey", linewidth = 0.4) +     #limites communales
  geom_sf(data = lez  , fill = NA, color = "cadetblue2", linewidth = 0.7) +      #tracé du Lez 
  geom_sf(data = mosson  , fill = NA, color = "cadetblue2", linewidth = 0.7) +   #tracé de la Mosson 
  geom_point(data = kk25_tr,
            aes(x = longitude, y = latitude,   #coordonnées du cercle
                size = n_tot),                                  #couleur de remplissage = absence ou présence de l'espèce
            color = "black", linewidth = 0.3) +                       #contours du rectangle
  scale_fill_manual(
    name = NULL,
    values = c("Lutra lutra"       = "rosybrown", 
               "Myocastor coypus"  = "steelblue2"),
    breaks = c("Lutra lutra", "Myocastor coypus"),
    labels = c("Lutra lutra",
               "Myocastor coypus")
  ) +
  coord_sf(xlim = range(kk25_tr$longitude, na.rm = TRUE) + c(-0.01, 0.01),    #xlim de la carte
           ylim = range(kk25_tr$latitude,  na.rm = TRUE) + c(-0.01, 0.01),    #ylim de la carte
           crs = 4326) +                                                        #projection WGS84
  labs(x = "Longitude", y = "Latitude",
       title = "Cartographie des échantillons détectés de
       L. lutra et M. coypus en 2025")+
  annotation_scale(location = "bl") +                               #bl = bottom left, set up manually with pad_x et pad_y = unit(0.05, "cm")
  annotation_north_arrow(height = unit(0.8, "cm"),                  #taille de la flèche (hauteur)
                         width = unit(0.8, "cm"),                   #taille de la flèche (largeur)
                         style = north_arrow_fancy_orienteering(),
                         location = "tr",                           #tr = top right
  )


#### CLAUDE POUR LES PIE CHARTS
# install.packages("PieGlyph")
library(PieGlyph)

#pour les tailles dans les légendes
classes <- c("1-8", "9-12", "13-16", "≥17")
rayons  <- setNames(c(0.20, 0.30, 0.42, 0.55), classes)  # en cm

kk25_tr <- kk25_tr %>%
  mutate(classe = cut(n_tot, breaks = c(0, 8, 12, 16, Inf), labels = classes))

transects25 <- kk25_tr %>% 
  filter(transect_id != "L020")

ggplot() +
  geom_polygon(data = monde, aes(x = long, y = lat, group = group),
               fill = "white", color = "grey50") +
  geom_sf(data = communes, fill = NA, color = "grey", linewidth = 0.4) +
  geom_sf(data = lez, fill = NA, color = "cadetblue2", linewidth = 0.7) +
  geom_sf(data = mosson, fill = NA, color = "cadetblue2", linewidth = 0.7) +
  geom_pie_glyph(data = kk25_tr,
                 aes(x = longitude, y = latitude, radius = classe),
                 slices = c("n_lutra", "n_coypus"),
                 colour = "black") +
  scale_radius_manual(values = rayons, guide = "none") +
  # points invisibles, uniquement pour la légende
  geom_point(data = kk25_tr,
             aes(x = longitude, y = latitude, size = classe),
             alpha = 0, show.legend = TRUE) +
  scale_size_manual(name = "Nb d'indices",
                    values = rayons * 26.7,  # rayon en cm -> taille de point
                    limits = classes) +
  geom_text(data = transects25,
            aes(x = longitude, y = latitude, label = transect_id),
            colour = "black", size = 3,
            hjust = 0, #décaler les labels verticalement
            nudge_x = 0.008) +  #décaler les labels horizontalement
  scale_fill_manual(name = NULL,
                    values = c(n_lutra = "rosybrown", n_coypus = "steelblue2"),
                    labels = c(n_lutra = "Lutra lutra",
                               n_coypus = "Myocastor coypus")) +
  guides(size = guide_legend(override.aes = list(alpha = 1, shape = 21,
                                                 fill = "white",
                                                 colour = "black")),
         fill = guide_legend(keywidth = unit(0.6, "cm"),
                             keyheight = unit(0.6, "cm"))) +
  theme(legend.key.size = unit(1.3, "cm")) +
  coord_sf(xlim = range(kk25_tr$longitude, na.rm = TRUE) + c(-0.01, 0.01),
           ylim = range(kk25_tr$latitude, na.rm = TRUE) + c(-0.01, 0.01),
           crs = 4326) +
  labs(x = "Longitude", y = "Latitude",
       title = "Indice de présence de L. lutra et M. coypus détectés en 2025") +
  annotation_scale(location = "bl") +
  annotation_north_arrow(location = "tr",
                         height = unit(0.8, "cm"), width = unit(0.8, "cm"),
                         style = north_arrow_fancy_orienteering())



###2026
kk26 <- feces26
kk26[,-c(12,13)]
kk26 <- kk26 %>% 
  mutate(transect_id = stringr::str_extract(toupper(transect_id), "[LM]0\\d+")) %>% 
  left_join(coords, by = "transect_id")

kk26_tr <- kk26 %>%
  group_by(transect_id) %>%
  summarise(
    n_tot = n(),
    n_lutra = sum(taxon_name == "Lutra lutra", na.rm = TRUE),
    prop_lutra = n_lutra / n_tot,
    n_coypus = sum(taxon_name == "Myocastor coypus", na.rm = TRUE),
    prop_coypus = n_coypus / n_tot
  )

kk26_tr <- kk26_tr %>% 
  mutate(transect_id = stringr::str_extract(toupper(transect_id), "[LM]0\\d+")) %>% 
  left_join(coords, by = "transect_id")

kk26_tr


##### PIE CHARTS
# install.packages("PieGlyph")
library(PieGlyph)

#pour les tailles dans les légendes
classes <- c("1-8", "9-12", "13-16", "≥17")
rayons  <- setNames(c(0.20, 0.30, 0.42, 0.55), classes)  # en cm

kk26_tr <- kk26_tr %>%
  mutate(classe = cut(n_tot, breaks = c(0, 8, 12, 16, Inf), labels = classes))

transects26 <- kk26_tr %>% 
  filter(transect_id != "L01")

ggplot() +
  geom_polygon(data = monde, aes(x = long, y = lat, group = group),
               fill = "white", color = "grey50") +
  geom_sf(data = communes, fill = NA, color = "grey", linewidth = 0.4) +
  geom_sf(data = lez, fill = NA, color = "cadetblue2", linewidth = 0.7) +
  geom_sf(data = mosson, fill = NA, color = "cadetblue2", linewidth = 0.7) +
  geom_pie_glyph(data = kk26_tr,
                 aes(x = longitude, y = latitude, radius = classe),
                 slices = c("n_lutra", "n_coypus"),
                 colour = "black") +
  scale_radius_manual(values = rayons, guide = "none") +
  # points invisibles, uniquement pour la légende
  geom_point(data = kk26_tr,
             aes(x = longitude, y = latitude, size = classe),
             alpha = 0, show.legend = TRUE) +
  scale_size_manual(name = "Nb d'indices",
                    values = rayons * 26.7,  # rayon en cm -> taille de point
                    limits = classes) +
  geom_text(data = transects26,
            aes(x = longitude, y = latitude, label = transect_id),
            colour = "black", size = 3,
            hjust = 0, #décaler les labels verticalement
            nudge_x = 0.008) +  #décaler les labels horizontalement
  scale_fill_manual(name = NULL,
                    values = c(n_lutra = "rosybrown", n_coypus = "steelblue2"),
                    labels = c(n_lutra = "Lutra lutra",
                               n_coypus = "Myocastor coypus")) +
  guides(size = guide_legend(override.aes = list(alpha = 1, shape = 21,
                                                 fill = "white",
                                                 colour = "black")),
         fill = guide_legend(keywidth = unit(0.6, "cm"),
                             keyheight = unit(0.6, "cm"))) +
  theme(legend.key.size = unit(1.3, "cm")) +
  coord_sf(xlim = range(kk26_tr$longitude, na.rm = TRUE) + c(-0.01, 0.01),
           ylim = range(kk26_tr$latitude, na.rm = TRUE) + c(-0.01, 0.01),
           crs = 4326) +
  labs(x = "Longitude", y = "Latitude",
       title = "Indice de présence de L. lutra et M. coypus détectés en 2026") +
  annotation_scale(location = "bl") +
  annotation_north_arrow(location = "tr",
                         height = unit(0.8, "cm"), width = unit(0.8, "cm"),
                         style = north_arrow_fancy_orienteering())

