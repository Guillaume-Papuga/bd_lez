# 01. --------------------------------------------------------------------------
# LIBRARIES AND PATHS DEFINITION  ----------------------------------------------
# -> loads libraries for all scripts 
# -> defines paths to locate input data and write output files 
# -> defines date variable for automatic dating of files 
## Path ------------------------------------------------------------------------
dir <- getwd()
p.raw.data <- file.path(paste0(dir, "/data/raw"))
p.proc.data <- file.path(paste0(dir, "/data/processed"))

### 11.DM_figures.R
dir.create(file.path(dir, "/figures"), recursive = TRUE)
dir.create(file.path(dir, "/figures/data_mining"), recursive = TRUE)
dir.create(file.path(dir, "/figures/analysis"), recursive = TRUE)

p.figures.dm <- file.path(paste0(dir, "/figures/data_mining"))
p.figures.an <- file.path(paste0(dir, "/figures/analysis"))

### 11.DM_figures.R
# carto <- dirname(dirname(dir))
# p.carto <- file.path(paste0(carto, "/Documents-20261109/Cartographie"))

p.carto <- file.path(paste0(dir, "/data/couches-carto"))
p.flow <- file.path(paste0(dir, "/data/debit"))
p.dates <- file.path(paste0(dir, "/data/dates"))


## Libraries -------------------------------------------------------------------
packages = c("tidyverse", # packages' collection for data manipulation 
             "pheatmap", # presence absence matrix
             # 11.DM_figuresAG.R
             "sf", # st_read
             "ggplot2",
             "ggspatial",
             "ggrepel" # ajout des légendes de Nom.Transe cartographie
)

source(file = file.path(paste0(dir, "/03.functions.AG.R")))

# 01.(suite)--------------------------------------------------------------------
## date ------------------------------------------------------------------------
# Time stamps for files' name 
date <- today()

## Processed data loading ------------------------------------------------------
# Call to latest processed data function 
# -> maybe we do it here to not have to do it in every script 
latest.lutra_2025 <- get_latest_lutra2025(p.proc.data) 
data_lutra_2025 <- read.csv(file = file.path(latest.lutra_2025),sep = ";")

latest.coypus_2025 <- get_latest_coypus2025(p.proc.data) 
data_coypus_2025 <- read.csv(file = file.path(latest.coypus_2025), sep = ";")

latest.lutra_2026 <- get_latest_lutra2026(p.proc.data) 
data_lutra_2026 <- read.csv(file = file.path(latest.lutra_2026), sep = ";")

latest.coypus_2026 <- get_latest_coypus2026(p.proc.data) 
data_coypus_2026 <- read.csv(file = file.path(latest.coypus_2026), sep = ";")

# A ajouter pour modifier en une fois pour tous les df 
# function(i) {
#   
# }
data_coypus_2025 <- data_coypus_2025 %>%
  rename("01/10/2025" = "X01.10.2025",
         "09/11/2025" = "X09.11.2025",
         "12/11/2025" = "X12.11.2025",
         "16/11/2025" = "X16.11.2025",
         "18/11/2025" = "X18.11.2025")
data_coypus_2026 <- data_coypus_2026 %>%
  rename("13/11/2026" = "X13.11.2026",
         "17/11/2026" = "X17.11.2026",
         "18/11/2026" = "X18.11.2026",
         "21/11/2016" = "X21.11.2016",
         "25/11/2026" = "X25.11.2026",
         "27/11/2026" = "X27.11.2026",
         "29/11/2026" = "X29.11.2026",
         "2/12/2026" = "X02.12.2026",
         "11/12/2026" = "X11.12.2026")
data_lutra_2025 <- data_lutra_2025 %>%
  rename("01/10/2025" = "X01.10.2025",
         "09/11/2025" = "X09.11.2025",
         "12/11/2025" = "X12.11.2025",
         "16/11/2025" = "X16.11.2025",
         "18/11/2025" = "X18.11.2025")
data_lutra_2026 <- data_lutra_2026 %>%
  rename("13/11/2026" = "X13.11.2026",
         "17/11/2026" = "X17.11.2026",
         "18/11/2026" = "X18.11.2026",
         "21/11/2016" = "X21.11.2016",
         "25/11/2026" = "X25.11.2026",
         "27/11/2026" = "X27.11.2026",
         "29/11/2026" = "X29.11.2026",
         "2/12/2026" = "X02.12.2026",
         "11/12/2026" = "X11.12.2026")

# 02. --------------------------------------------------------------------------
# DATA PROCESSING --------------------------------------------------------------
# -> reads raw data and makes modifications to create processed data  
# -> saves processed data in /DATA/PROCESSED 

if (exists("data_lutra_2026") ==F) {
  # Data Myocastor coypus  
  data_coypus_2025 <- read.csv(file = file.path(paste0(p.raw.data, "/coypus_presence_2025.csv")), # reading the data file 
                               sep = ";") # setting column separator 
  
  data_coypus_2025 <- data_coypus_2025 %>% 
    # hamornizing the columns' names in between df 
    rename(human_disturbance = HD) %>% 
    # changing , to . to avoid NA and changing the columnn type 
    mutate(human_disturbance = as.numeric(gsub(",", ".", human_disturbance)))
  
  data_coypus_2025$specie <- "Myocastor coypus"
  data_coypus_2025 <- data_coypus_2025 %>%
    rename("01/10/2025" = "X.01.10.2022.",
           "09/11/2025" = "X.11.09.2025.",
           "12/11/2025" = "X.11.12.2025.",
           "16-18/11/2025" = "X11.16.18.25")
  
  # 2026 --------------
  data_coypus_2026 <- read.csv(file = file.path(paste0(p.raw.data, "/coypus_presence_2026.csv")), # reading the data file 
                               sep = ";") # setting column separator 
  
  data_coypus_2026$specie <- "Myocastor coypus"
  data_coypus_2026 <- data_coypus_2026 %>%
    rename("13/11/2026" = "X13.11.2026",
           "17/11/2026" = "X17.11.2026",
           "18/11/2026" = "X18.11.2026",
           "21/11/2016" = "X21.11.2016",
           "25/11/2026" = "X25.11.2026",
           "27/11/2026" = "X27.11.2026",
           "29/11/2026" = "X29.11.2026",
           "2/12/2026" = "X02.12.2026",
           "11/12/2026" = "X11.12.2026")
  
  
  # Data Lutra lutra 2025
  data_lutra_2025 <- read.csv(file = file.path(paste0(p.raw.data, "/lutra_presence_2025.csv")), # reading the data file 
                              sep = "," # setting column separator 
                              , skip = 1 # skipping line one un-useful
  ) 
  data_lutra_2025$specie <- "Lutra lutra"
  data_lutra_2025 <- data_lutra_2025 %>%
    rename("01/10/2025" = "X.01.10.2022.",
           "09/11/2025" = "X.11.09.2025.",
           "12/11/2025" = "X.11.12.2025.",
           "16-18/11/2025" = "X11.16.18.25")
  # 2026 ----------
  data_lutra_2026 <- read.csv(file = file.path(paste0(p.raw.data, "/lutra_presence_2026.csv")), # reading the data file 
                              sep = ";" # setting column separator 
  ) 
  data_lutra_2026$specie <- "Lutra lutra"
  data_lutra_2026 <- data_lutra_2026 %>%
    rename("13/11/2026" = "X13.11.2026",
           "17/11/2026" = "X17.11.2026",
           "18/11/2026" = "X18.11.2026",
           "21/11/2016" = "X21.11.2016",
           "25/11/2026" = "X25.11.2026",
           "27/11/2026" = "X27.11.2026",
           "29/11/2026" = "X29.11.2026",
           "2/12/2026" = "X02.12.2026",
           "11/12/2026" = "X11.12.2026")
  
  # Saving data 
  write.csv(data_lutra_2025, file = file.path(paste0(p.proc.data, "/lutra_processed_2025_", date,".csv")))
  write.csv(data_lutra_2026, file = file.path(paste0(p.proc.data, "/lutra_processed_2026_", date,".csv")))
  
  # saveRDS(data_lutra, file = file.path(paste0(p.proc.data, "/lutra_processed_", date,".RData")))
  
  write.csv(data_coypus_2025, file = file.path(paste0(p.proc.data, "/coypus_processed_2025_", date,".csv")))
  write.csv(data_coypus_2026, file = file.path(paste0(p.proc.data, "/coypus_processed_2026_", date,".csv")))
  
  # save(data_coypus, file = file.path(paste0(p.proc.data, "/coypus_processed_", date,".RData")))
}






