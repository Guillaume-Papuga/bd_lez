###################################
#           SCRIPT 01             #
#     Created the 10/11/2026      #
#    Modified the 07/12/2026      #
###################################

# SETTINGS ---------------------------------------------------------------------
## Set the path ----------------------------------------------------------------
dir <- getwd()
p.raw.data <- file.path(paste0(dir, "/data/raw"))
p.proc.data <- file.path(paste0(dir, "/data/processed"))

##Packages ---------------------------------------------------------------------
  # Packages to manipulate data
library("dplyr") #data
library("tidyr") #data
library("lubridate") #date manipulations
  
  # Packages to do beautiful figures
  ##Graphics
library("ggplot2") 
library("sf") #maps
library("maps") #maps

  #Package to extract GBif data
library("rgbif")

## Time stamps for files' name -------------------------------------------------
today <- today()


## Load data M1 GEB ------------------------------------------------------------
lutra25 <- read.csv(file.path(paste0(dir, "/data/raw/lutra_presence_2025.csv")), 
                    header = T, sep = ",", dec = ".", skip = 1 # skipping line one un-useful
                    )
coypus25 <- read.csv(file.path(paste0(dir, "/data/raw/coypus_presence_2025.csv")), header = T, sep = ";", dec = ".") #raw data coypus

## Load data M2 GEB ------------------------------------------------------------
lutra26 <- read.csv(file.path(paste0(dir, "/data/raw/lutra_presence_2026.csv")), header = T, sep = ";", dec = ".") #raw data lutra
coypus26 <- read.csv(file.path(paste0(dir, "/data/raw/coypus_presence_2026.csv")), header = T, sep = ";", dec = ".") #raw data coypus

# DATA PRETREATMENT ------------------------------------------------------------
lutra25$species <- "Lutra lutra"
lutra25 <- lutra25 %>%
  rename("10-01-2025" = "X.01.10.2022.", #supposed missclic in the data's year
         "09-11-2025" = "X.11.09.2025.",
         "12-11-2025" = "X.11.12.2025.",
         "17-11-2025" = "X11.16.18.25") #16 to 18th nov 

lutra26$species <- "Lutra lutra"
lutra26 <- lutra26 %>%
  rename("13-11-2026" = "X13.11.2026",
         "17-11-2026" = "X17.11.2026",
         "18-11-2026" =  "X18.11.2026",
         "21-11-2016" =  "X21.11.2016",
         "25-11-2026" = "X25.11.2026",
         "27-11-2026" = "X27.11.2026",
         "29-11-2026" = "X29.11.2026",
         "2-12-2026" = "X2.12.2026" 
  )

coypus25$species <- "Myocastor coypus"
coypus25 <- coypus25 %>%
  rename("10-01-2025" = "X.01.10.2022.", #supposed missclic in the data's year
         "09-11-2025" = "X.11.09.2025.",
         "12-11-2025" = "X.11.12.2025.",
         "17-11-2025" = "X11.16.18.25") #16 to 18th nov 

coypus26$species <- "Myocastor coypus"
coypus26 <- coypus26 %>%
  rename("13-11-2026" = "X13.11.2026",
         "17-11-2026" = "X17.11.2026",
         "18-11-2026" =  "X18.11.2026",
         "21-11-2016" =  "X21.11.2016",
         "25-11-2026" = "X25.11.2026",
         "27-11-2026" = "X27.11.2026",
         "29-11-2026" = "X29.11.2026",
         "2-12-2026" = "X2.12.2026" 
  )

# DATA EXPLORATION -------------------------------------------------------------
## Sum per transects
lutra25 <- lutra25 %>%
  mutate(
    tot_t25 = rowSums(across(2:5), na.rm = TRUE)
    )

lutra26 <- lutra26 %>%
  mutate(
    tot_t26 = rowSums(across(2:9), na.rm = TRUE)
  )

coypus25 <- coypus25 %>%
  mutate(
    tot_t25 = rowSums(across(2:5), na.rm = TRUE)
  )

coypus26 <- coypus26 %>%
  mutate(
    tot_t26 = rowSums(across(2:9), na.rm = TRUE)
  )

## Bind tables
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

## Plot number of positive transects -------------------------------------------
### LUTRA ----------------------------------------------------------------------

#2025
ggplot(lutra25, aes(x = transect , y = tot_t25)) +
  geom_col(fill = "thistle3") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Number of posiitive transect")

#2026
ggplot(lutra26, aes(x = transect , y = tot_t26)) +
  geom_col(fill = "rosybrown") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Number of posiitive transect")

#all years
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
    "tot_t26"      = "rosybrown"
  )) +
  labs(
    x = "Transects",
    y = "Number of positive transect",
    fill = "Year"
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
    "tot_t26"      = "rosybrown"
  ))  +
  labs(
    x = "Transects",
    y = "Number of positive transect",
    fill = "Year"
  )
    

### COYPUS ---------------------------------------------------------------------

#2025
ggplot(coypus25, aes(x = transect , y = tot_t25)) +
  geom_col(fill = "lightblue") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Number of posiitive transect")

#2026
ggplot(coypus26, aes(x = transect , y = tot_t26)) +
  geom_col(fill = "steelblue2") +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Number of posiitive transect")

#all years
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
    "tot_t26"      = "steelblue2"
  )) +
  labs(
    x = "Transects",
    y = "Number of positive transect",
    fill = "Year"
  )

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
    "tot_t26"      = "steelblue2"
  )) + 
  theme_light() +
  labs(
    x = "Transects",
    y = "Number of positive transect",
    fill = "Year"
  )


### 2 SP -----------------------------------------------------------------------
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
      "Myocastor coypus.tot_t26" = "steelblue2"
    )) +
    theme_light() +
  labs(title = "Cummulative number of positive transects", y = "Number of positive transects", x = "Transects",
       fill= "Species per year")
    

## Mapping presence abscence ---------------------------------------------------
### Add coordinates ------------------------------------------------------------
coords <- tibble::tribble(
  ~transect_id, ~longitude, ~latitude,
  "L01",  3.877583,  43.649053,
  "L02",  3.891882,  43.636922,
  "L020", 3.897472,  43.610037,
  "L03",  3.904098,  43.592512,
  "L04",  3.8916794, 43.633211,
  "M01",  3.807342,  43.634319,
  "M02",  3.819479,  43.607017,
  "M03",  3.812337,  43.571335
)

plot_all <- plot_all %>% 
  mutate(transect_id = stringr::str_extract(toupper(transect), "[LM]0\\d+")) %>% 
  left_join(coords, by = "transect_id")

### Map ------------------------------------------------------------------------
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
    values = c("Lutra lutra"       = "rosybrown", 
               "Myocastor coypus"  = "steelblue2", 
               "Absente"           = "white"),
    breaks = c("Lutra lutra", "Myocastor coypus", "Absente"),
    labels = c("Lutra lutra (présente)",
               "Myocastor coypus (présent)",
               "Absente")
  ) +
  coord_quickmap(xlim = range(donnees25$longitude, na.rm = TRUE) + c(-0.03, 0.03),
                 ylim = range(donnees25$latitude,  na.rm = TRUE) + c(-0.03, 0.03)) +
  labs(x = "Longitude", y = "Latitude",
       caption = "Gauche = Lutra lutra, droite = Myocastor coypus")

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

ggplot() +
  geom_polygon(data = monde,
               aes(x = long, y = lat, group = group),
               fill = "white", color = "grey50") +
  geom_rect(data = donnees26,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                fill = remplissage),
            color = "black", linewidth = 0.3) +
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
  coord_quickmap(xlim = range(donnees26$longitude, na.rm = TRUE) + c(-0.03, 0.03),
                 ylim = range(donnees26$latitude,  na.rm = TRUE) + c(-0.03, 0.03)) +
  labs(x = "Longitude", y = "Latitude",
       caption = "Gauche = Lutra lutra, droite = Myocastor coypus")
