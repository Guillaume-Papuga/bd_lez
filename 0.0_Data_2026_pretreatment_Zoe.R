###################################
#           SCRIPT 01             #
#     Created the 07/12/2026      #
#    Modified the 07/12/2026      #
###################################

# SETTINGS ---------------------------------------------------------------------
## Set the path ----------------------------------------------------------------
dir <- getwd()
p.raw.data <- file.path(paste0(dir, "/data/raw"))
p.proc.data <- file.path(paste0(dir, "/data/processed"))

##Packages ---------------------------------------------------------------------
# Packages to manipulate data
library("dplyr")

## Load data csv ---------------------------------------------------------------
data26 <- read.csv(file.path(paste0(dir, "/data/raw/presence_absence_lutra_coypus_2026.csv")), header = T, sep = ",", dec = ".")

# Data pre-processing ----------------------------------------------------------
## Cleaning --------------------------------------------------------------------
names(data26)[2] <- "species"

## Re-arranging ----------------------------------------------------------------
### Per species ----------------------------------------------------------------
lutra26 <- data26 %>% 
  filter(species == "loutre")

coypus26 <- data26 %>% 
  filter(species == "ragondin")

#check
lutra26
coypus26

nrow(data26) == nrow(lutra26) + nrow(coypus26) #must be TRUE

### Martix occ x sites ---------------------------------------------------------
#### LUTRA ---------------------------------------------------------------------
lutra26 <- lutra26[,-2]

lutra26_t <- as.data.frame(t(lutra26[-1])) #remove the date column
colnames(lutra26_t) <- lutra26$Date #date into column names
lutra26_t <- cbind(transect = rownames(lutra26_t), lutra26_t) #transects into a column
rownames(lutra26_t) <- NULL
lutra26_t

#export csv
write.csv2(lutra26_t, file.path(paste0(dir, "/data/raw/lutra_presence_2026.csv")), na = "NA", row.names = F)



#### COYPUS --------------------------------------------------------------------
coypus26 <- coypus26[,-2]

coypus26_t <- as.data.frame(t(coypus26[-1])) #remove the date column
colnames(coypus26_t) <- coypus26$Date #date into column names
coypus26_t <- cbind(transect = rownames(coypus26_t), coypus26_t) #transects into a column
rownames(coypus26_t) <- NULL
coypus26_t

#export csv
write.csv2(coypus26_t, file.path(paste0(dir, "/data/raw/coypus_presence_2026.csv")), na = "NA", row.names = F)
