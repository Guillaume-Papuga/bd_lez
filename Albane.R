# 01. --------------------------------------------------------------------------
# LIBRARIES AND PATHS DEFINITION  ----------------------------------------------
# -> loads libraries for all scripts 
# -> defines paths to locate input data and write output files 
# -> defines date variable for automatic dating of files 
## Path ------------------------------------------------------------------------
dir <- getwd()
p.raw.data <- file.path(paste0(dir, "/data/raw"))
p.proc.data <- file.path(paste0(dir, "/data/processed"))

dir.create(file.path(dir, "/figures"), recursive = TRUE)
dir.create(file.path(dir, "/figures/data_mining"), recursive = TRUE)
dir.create(file.path(dir, "/figures/analysis"), recursive = TRUE)

p.figures.dm <- file.path(paste0(dir, "/figures/data_mining"))
p.figures.an <- file.path(paste0(dir, "/figures/analysis"))


## Libraries -------------------------------------------------------------------
packages = c("tidyverse", # packages' collection for data manipulation 
             "pheatmap" # presence absence matrix
) 
# source(file = file.path(paste0(dir, "/03.functions.R")))

# 03. --------------------------------------------------------------------------
# FUNCTIONS  -------------------------------------------------------------------
## Packages --------------------------------------------------------------------
#used in 01.R Package checking 
package.check <- lapply(
  packages,
  FUN = function(x) {
    if (!require(x, character.only = TRUE)) {
      install.packages(x, dependencies = TRUE)
      library(x, character.only = TRUE)
    }
  }
)
## data loading ----------------------------------------------------------------
# used in 10.R: lastest version of processed data for lutra lutra  
get_latest_lutra <- function(path) {# creates the list of all files matching the pattern in path
  files <- list.files(
    path,
    pattern = "lutra_processed_\\d{4}-\\d{2}-\\d{2}\\.csv$",# date definition pattern
    full.names = TRUE
  )
  
  if (length(files) == 0) { # error message if the pattern does not match 
    stop("No file found.")
  }
  
  dates <- as.Date( # substracts the basename of the files to only keep the dates
    sub(".*lutra_processed_(\\d{4}-\\d{2}-\\d{2})\\.csv", "\\1", basename(files))
  ) 
  
  files[which.max(dates)] # keeps the latest date/version of the file 
}

# used in 10.R: lastest version of processed data for Myocastor coypus
get_latest_coypus <- function(path) {# creates the list of all files matching the pattern in path
  files <- list.files(
    path,
    pattern = "coypus_processed_\\d{4}-\\d{2}-\\d{2}\\.csv$",# date definition pattern
    full.names = TRUE
  )
  
  if (length(files) == 0) { # error message if the pattern does not match 
    stop("No file found.")
  }
  
  dates <- as.Date( # substracts the basename of the files to only keep the dates
    sub(".*coypus_processed_(\\d{4}-\\d{2}-\\d{2})\\.csv", "\\1", basename(files))
  ) 
  
  files[which.max(dates)] # keeps the latest date/version of the file 
}

# 01.(suite)--------------------------------------------------------------------
## date ------------------------------------------------------------------------
# Time stamps for files' name 
date <- today()

## Processed data loading ------------------------------------------------------
# Call to latest processed data function 
# -> maybe we do it here to not have to do it in every script 
latest.lutra_2025 <- get_latest_lutra(p.proc.data) 
data_lutra_2025 <- read.csv(file = file.path(latest.lutra_2025))

latest.coypus_2025 <- get_latest_coypus(p.proc.data) 
data_coypus_2025 <- read.csv(file = file.path(latest.coypus_2025))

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
    rename("10/01/2022" = "X.01.10.2022.",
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
           "2/12/2026" = "X2.12.2026")
  
  # Data Lutra lutra 2025
  data_lutra_2025 <- read.csv(file = file.path(paste0(p.raw.data, "/lutra_presence_2025.csv")), # reading the data file 
                         sep = "," # setting column separator 
                         , skip = 1 # skipping line one un-useful
  ) 
  data_lutra_2025$specie <- "Lutra lutra"
  data_lutra_2025 <- data_lutra_2025 %>%
    rename("10/01/2022" = "X.01.10.2022.",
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
           "2/12/2026" = "X2.12.2026")
  
  # Saving data 
  write.csv(data_lutra_2025, file = file.path(paste0(p.proc.data, "/lutra_processed_2025_", date,".csv")))
  write.csv(data_lutra_2026, file = file.path(paste0(p.proc.data, "/lutra_processed_2026_", date,".csv")))
  
  # saveRDS(data_lutra, file = file.path(paste0(p.proc.data, "/lutra_processed_", date,".RData")))
  
  write.csv(data_coypus_2025, file = file.path(paste0(p.proc.data, "/coypus_processed_2025_", date,".csv")))
  write.csv(data_coypus_2026, file = file.path(paste0(p.proc.data, "/coypus_processed_2026_", date,".csv")))
  
  # save(data_coypus, file = file.path(paste0(p.proc.data, "/coypus_processed_", date,".RData")))
}

# 11. --------------------------------------------------------------------------
# DATA MINING ------------------------------------------------------------------
# -> Figures to describe data structure 
## Presence-absence matrix ----------------------------------------------------- 

sp <- c(
        # "coypus_2025", "lutra_2025",
        "coypus_2026", "lutra_2026"
        )
  
for (s in sp) {
  y <- get(paste0("data_",s))
  rownames(y) <- y$transect
  y <- y[,2:5]
  
  png(file.path(p.figures.dm,paste0("pz.abs.matrix.",s,".png")),
      width = 1000,
      height = 800)
  pheatmap(y,
           color = c("grey94", "#1F968BFF"),
           cluster_rows = FALSE,
           cluster_cols = FALSE,
           legend = TRUE,
           na_col = "indianred1",
           angle_col = c("45"),
           legend_breaks = c(0,1),
           main = (paste0("Présence absence ",s)),
           fontsize = 14
           
  )
  dev.off()
}





