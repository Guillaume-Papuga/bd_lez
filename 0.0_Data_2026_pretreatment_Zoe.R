###################################
#           SCRIPT 01             #
#     Created the 07/12/2026      #
#    Modified the 10/12/2026      #
###################################

#0. SETTINGS ---------------------------------------------------------------------
## Set the path ----------------------------------------------------------------
dir <- getwd()
p.raw.data <- file.path(paste0(dir, "/data/raw"))
p.proc.data <- file.path(paste0(dir, "/data/processed"))

##Packages ---------------------------------------------------------------------
# Packages to manipulate data
library("dplyr")
library("sf")   #geographic data

## Load data csv ---------------------------------------------------------------
data26 <- read.csv(file.path(paste0(dir, "/data/raw/presence_absence_lutra_coypus_2026.csv")), 
                   header = T, sep = ";", dec = ".")
data25 <- read.csv(file.path(paste0(dir, "/data/raw/presence_absence_lutra_coypus_2025.csv")), 
                   header = T, sep = ";", dec = ".")

#1. Presence absence data pre-processing ----------------------------------------------------------
## Cleaning --------------------------------------------------------------------
names(data26)[2] <- "species"
names(data25)[2] <- "species"

## Re-arranging ----------------------------------------------------------------
### Per species ----------------------------------------------------------------
lutra26 <- data26 %>% 
  filter(species == "loutre")

coypus26 <- data26 %>% 
  filter(species == "ragondin")

lutra25 <- data25 %>% 
  filter(species == "loutre")

coypus25 <- data25 %>% 
  filter(species == "ragondin")

#check
lutra26
coypus26

lutra25
coypus25

nrow(data26) == nrow(lutra26) + nrow(coypus26) #must be TRUE
nrow(data25) == nrow(lutra25) + nrow(coypus25) #must be TRUE

### Martix occ x sites ---------------------------------------------------------
#### LUTRA 2025 ----------------------------------------------------------------
lutra25 <- lutra25[,-2]

lutra25_t <- as.data.frame(t(lutra25[-1])) #remove the date column
colnames(lutra25_t) <- lutra25$Date #date into column names
lutra25_t <- cbind(transect = rownames(lutra25_t), lutra25_t) #transects into a column
rownames(lutra25_t) <- NULL
lutra25_t

#export csv
write.csv2(lutra25_t, file.path(paste0(dir, "/data/processed/lutra_presence_2025_", today, ".csv")), na = "NA", row.names = F)

#### LUTRA 2026 ----------------------------------------------------------------
lutra26 <- lutra26[,-2]

lutra26_t <- as.data.frame(t(lutra26[-1])) #remove the date column
colnames(lutra26_t) <- lutra26$Date #date into column names
lutra26_t <- cbind(transect = rownames(lutra26_t), lutra26_t) #transects into a column
rownames(lutra26_t) <- NULL
lutra26_t

#export csv
write.csv2(lutra26_t, file.path(paste0(dir, "/data/processed/lutra_presence_2026_", today, ".csv")), na = "NA", row.names = F)

#### COYPUS 2025 --------------------------------------------------------------------
coypus25 <- coypus25[,-2]

coypus25_t <- as.data.frame(t(coypus25[-1])) #remove the date column
colnames(coypus25_t) <- coypus25$Date #date into column names
coypus25_t <- cbind(transect = rownames(coypus25_t), coypus25_t) #transects into a column
rownames(coypus25_t) <- NULL
coypus25_t

#export csv
write.csv2(coypus25_t, file.path(paste0(dir, "/data/processed/coypus_presence_2025_", today, ".csv")), na = "NA", row.names = F)

#### COYPUS 2026 --------------------------------------------------------------------
coypus26 <- coypus26[,-2]

coypus26_t <- as.data.frame(t(coypus26[-1])) #remove the date column
colnames(coypus26_t) <- coypus26$Date #date into column names
coypus26_t <- cbind(transect = rownames(coypus26_t), coypus26_t) #transects into a column
rownames(coypus26_t) <- NULL
coypus26_t

#export csv
write.csv2(coypus26_t, file.path(paste0(dir, "/data/processed/coypus_presence_2026_", today, ".csv")), na = "NA", row.names = F)


#### COYPUS --------------------------------------------------------------------
coypus26 <- coypus26[,-2]

coypus26_t <- as.data.frame(t(coypus26[-1])) #remove the date column
colnames(coypus26_t) <- coypus26$Date #date into column names
coypus26_t <- cbind(transect = rownames(coypus26_t), coypus26_t) #transects into a column
rownames(coypus26_t) <- NULL
coypus26_t

#export csv
write.csv2(coypus26_t, file.path(paste0(dir, "/data/processed/coypus_presence_2026_", today, ".csv")), na = "NA", row.names = F)



# #2. Feces abundance data -------------------------------------------------------
# 
# sample26 <- read.csv2(file.path(paste0(dir, "/data/raw/Faeces_nutria-group_hj8pg99.csv")),
#                      sep = ",", dec = ".", ) %>% 
#   select(c("Species", "Record_your_current_location.Latitude", "Record_your_current_location.Longitude")) %>%  #select needed variables
#   filter(Species != "none")                                                                                    #delete the other data than ours
# names(sample26)[2] <- "Latitude"
# names(sample26)[3] <- "Longitude"
#   
# transects26 <- read.csv2(file.path(paste0(dir, "/data/raw/Faeces_nutria.csv")),
#                       sep = ",", dec = ".", ) %>% 
#   select(c("Enter_a_date_and_time", "transect_number", "Collector_s_initials", "SubmitterName")) %>% #select needed variables
#   filter(SubmitterName == "Master_Rainet_2027") %>%                                                  #keep only our transects
#   select(-SubmitterName) %>%                                                                         #delete because not usefull anymore
#   mutate(
#     transect_id = case_when(                                               #to harmonise the naming
#       grepl("20", transect_number, ignore.case = TRUE) ~ "L20",
#       grepl("L03-2", transect_number, ignore.case = TRUE) ~ "L03",
#       grepl("L032", transect_number, ignore.case = TRUE) ~ "L03",
#       grepl("103", transect_number, ignore.case = TRUE) ~ "L03",
#       grepl("1032", transect_number, ignore.case = TRUE) ~ "L03",
#       grepl("L02 partie 2", transect_number, ignore.case = TRUE) ~ "L02",
#       grepl("L02 partie 3", transect_number, ignore.case = TRUE) ~ "L03",
#       grepl("104", transect_number, ignore.case = TRUE) ~ "L04",
#       grepl("M03 ", transect_number, ignore.case = TRUE) ~ "M03",
#       TRUE ~ transect_number                                                # to keeep the original value if no match
#       )
#   )
# 
# subset(sample26, sample26$Species == "otter") #4 loutre???!!! TO CHECK AFTER
# 
# unique(transects26$transect_id)
# 
# subset(transects26, transects26$transect_id == "M03")
# # Enter_a_date_and_time transect_number Collector_s_initials transect_id
# # 1  2026-12-02T09:12:00.000+01:00            M03                    HB         M03
# # 10 2026-11-21T09:14:00.000+01:00             M03     Rainet groupe CD         M03
# # MANQUE UNE SORTIE M03!!!!!
# 
# # Link feaces points to transect name for the 2026 session
# ## Data ------------------------------------------------------------------------
# CLC100_Transect <- st_read(file.path(p.carto, "CLC_Buffer100_tr.shp"))
# CLC100_Transect <- st_transform(CLC100_Transect, 2154) #projection L93
# CLC100_Transect <- CLC100_Transect %>% 
#   select(-c(transect, Spot)) %>%  
#   rename("delete" = "Nom.Transe")
# CLC100_Transect$Nom.Transe <- CLC100_Transect$delete
# CLC100_Transect <- CLC100_Transect %>% 
#   select(-c(delete)) %>% 
#   filter(fid != 12) # transect M03 en trop sur la couche .shp
# CLC100_Transect <- st_transform(CLC100_Transect, 2154)
# 
# sample26_sf <- st_as_sf(sample26, coords = c("Longitude","Latitude"))
# sample26_sf <- st_set_crs(sample26_sf, 4326)    #appliquer la projection WGS84 (car degrés)
# sample26_sf <- st_transform(sample26_sf, 2154)  #convertir la projection en L93 (plus simple pour sortir des mettres pour plus tard)
# 
# 
# # res.strict <- st_join(abundance_sf, CLC100_Transect["Nom.Transe"], join = st_intersects) # M02 fonctionne pas du coup 
# res.freed <- st_join(sample26_sf, CLC100_Transect["Nom.Transe"],
#                      join = st_is_within_distance, dist = 500) %>%  # 500 m de tolérance
#   filter(!is.na(Nom.Transe)) %>%  
#   rename("transect_id" = "Nom.Transe")
# 
# # write.csv2(res.freed, file.path(p.proc.data, paste0("/abondance_lutra_coypus_2025_",date,".csv")))
# 
# subset(res.freed, res.freed$Species == "otter") #10 loutre???!!! TO CHECK AFTER

feces26 <- read.csv2(file.path(paste0(dir, "/data/raw/datakk20261202.csv")), 
                     header = T, sep = ",", dec = ".")

unique(feces26$site)
feces26 <- feces26 %>%
  mutate(
    site_net = trimws(site),                      # supprime les espaces
    transect_id = case_when(                      # harmonise les noms
      grepl("20", site_net) ~ "L20",
      grepl("L03-2|L032|1032", site_net, ignore.case = TRUE) ~ "L03",
      grepl("L02 partie 2", site_net, ignore.case = TRUE) ~ "L02",
      grepl("L02 partie 3", site_net, ignore.case = TRUE) ~ "L03",
      grepl("104", site_net) ~ "L04",
      TRUE ~ site_net                             # sinon, garde la valeur nettoyée
    )
  ) %>%
  filter(transect_id %in% c("L01", "L02", "L20", "L03", "L04", "M01", "M02", "M03"))

unique(feces26$transect_id)

#add data lutra
feces26[35,] <- c("FRA- M2RAINET", "Lutra lutra", "France", "Occitanie", "Hérault", "Juvignac", 
                  "La Mosson - Bionne", "Transect Master RAINET M02", "NA", "NA", "M02",  "43.607017", 
                  "3.819479", "NA", "2026-11-25", "AG-JD-ZJ", "fèces", "NA", "M02", "M02")
feces26[36,] <- c("FRA- M2RAINET", "Lutra lutra", "France", "Occitanie", "Hérault", "Juvignac", 
                  "La Mosson - Bionne", "Transect Master RAINET M02", "NA", "NA", "M02",  "43.607017", 
                  "3.819479", "NA", "2026-12-02", "AG-ZJ", "fèces", "NA", "M02", "M02")
feces26[37,] <- c("FRA- M2RAINET", "Lutra lutra", "France", "Occitanie", "Hérault", "Castelnau-le-Lez", 
                  "Lez près Clinique du Parc", "Transect Master RAINET L02", "NA", "NA", "L02",  "43.636922", 
                  "3.891882", "NA", "2026-11-25", "MS-PF-LP", "fèces", "NA", "L02", "L02")
# Sortie 11-12-2026 M03
n <- nrow(feces26)
for (f in 38:71) {
  feces26[f,] <- c("FRA- M2RAINET", "Myocastor coypus", "France", "Occitanie", "Hérault", "Lavérune", 
                    "Prairie des Berges de La Mosson - Moulin de Tourtourel", "Transect Master RAINET M03", "NA", "NA", "M03",  "X", 
                    "Y", "NA", "2026-12-11", "MS-SF-HB-ZJL-AG", "fèces", "NA", "M03", "M03")
  
}

feces26[72,] <- c("FRA- M2RAINET", "Lutra lutra", "France", "Occitanie", "Hérault", "Lavérune", 
                  "Prairie des Berges de La Mosson - Moulin de Tourtourel", "Transect Master RAINET M03", "NA", "NA", "M03",  "X", 
                  "Y", "NA", "2026-12-11", "MS-SF-HB-ZJ-AG", "fèces", "NA", "M03", "M03")



write.csv2(feces26, file.path(paste0(dir, "/data/processed/abondance_lutra_coypus_2026_", today,".csv")), na = "NA", row.names = F)

