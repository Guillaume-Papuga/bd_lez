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
library("dplyr") #data manipulations
library("lubridate") #date manipulations
  
  # Packages to do beautiful figures
  ##Graphics
library("ggplot2") 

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
lutra25 <- data_lutra_2025 %>%
  rename("10/01/2022" = "X.01.10.2022.",
         "09/11/2025" = "X.11.09.2025.",
         "12/11/2025" = "X.11.12.2025.",
         "16-18/11/2025" = "X11.16.18.25")

lutra26$species <- "Lutra lutra"
lutra26 <- lutra26 %>%
  rename("13.11.2026" = "X13.11.2026",
         "17.11.2026" = "X17.11.2026",
         "18.11.2026" =  "X18.11.2026",
         "21.11.2016" =  "X21.11.2016",
         "25.11.2026" = "X25.11.2026",
         "27.11.2026" = "X27.11.2026",
         "29.11.2026" = "X29.11.2026",
         "2.12.2026" = "X2.12.2026" 
  )


coypus25$species <- "Myocastor coypus"
coypus25 <- coypus25 %>%
  rename("10/01/2022" = "X.01.10.2022.",
         "09/11/2025" = "X.11.09.2025.",
         "12/11/2025" = "X.11.12.2025.",
         "16-18/11/2025" = "X11.16.18.25")

coypus26$species <- "Myocastor coypus"
coypus26 <- coypus26 %>%
  rename("13.11.2026" = "X13.11.2026",
         "17.11.2026" = "X17.11.2026",
         "18.11.2026" =  "X18.11.2026",
         "21.11.2016" =  "X21.11.2016",
         "25.11.2026" = "X25.11.2026",
         "27.11.2026" = "X27.11.2026",
         "29.11.2026" = "X29.11.2026",
         "2.12.2026" = "X2.12.2026" 
  )

# DATA EXPLORATION -------------------------------------------------------------
