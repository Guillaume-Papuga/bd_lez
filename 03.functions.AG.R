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
get_latest_lutra2025 <- function(path) {# creates the list of all files matching the pattern in path
  files <- list.files(
    path,
    pattern = "lutra_presence_2025_\\d{4}-\\d{2}-\\d{2}\\.csv$",# date definition pattern
    full.names = TRUE
  )
  
  if (length(files) == 0) { # error message if the pattern does not match 
    stop("No file found.")
  }
  
  dates <- as.Date( # substracts the basename of the files to only keep the dates
    sub(".*lutra_presence_2025_(\\d{4}-\\d{2}-\\d{2})\\.csv", "\\1", basename(files))
  ) 
  
  files[which.max(dates)] # keeps the latest date/version of the file 
}

# used in 10.R: lastest version of processed data for Myocastor coypus
get_latest_coypus2025 <- function(path) {# creates the list of all files matching the pattern in path
  files <- list.files(
    path,
    pattern = "coypus_presence_2025_\\d{4}-\\d{2}-\\d{2}\\.csv$",# date definition pattern
    full.names = TRUE
  )
  
  if (length(files) == 0) { # error message if the pattern does not match 
    stop("No file found.")
  }
  
  dates <- as.Date( # substracts the basename of the files to only keep the dates
    sub(".*coypus_presence_2025_(\\d{4}-\\d{2}-\\d{2})\\.csv", "\\1", basename(files))
  ) 
  
  files[which.max(dates)] # keeps the latest date/version of the file 
}


# ----------
get_latest_lutra2026 <- function(path) {# creates the list of all files matching the pattern in path
  files <- list.files(
    path,
    pattern = "lutra_presence_2026_\\d{4}-\\d{2}-\\d{2}\\.csv$",# date definition pattern
    full.names = TRUE
  )
  
  if (length(files) == 0) { # error message if the pattern does not match 
    stop("No file found.")
  }
  
  dates <- as.Date( # substracts the basename of the files to only keep the dates
    sub(".*lutra_presence_2026_(\\d{4}-\\d{2}-\\d{2})\\.csv", "\\1", basename(files))
  ) 
  
  files[which.max(dates)] # keeps the latest date/version of the file 
}

# used in 10.R: lastest version of processed data for Myocastor coypus
get_latest_coypus2026 <- function(path) {# creates the list of all files matching the pattern in path
  files <- list.files(
    path,
    pattern = "coypus_presence_2026_\\d{4}-\\d{2}-\\d{2}\\.csv$",# date definition pattern
    full.names = TRUE
  )
  
  if (length(files) == 0) { # error message if the pattern does not match 
    stop("No file found.")
  }
  
  dates <- as.Date( # substracts the basename of the files to only keep the dates
    sub(".*coypus_presence_2026_(\\d{4}-\\d{2}-\\d{2})\\.csv", "\\1", basename(files))
  ) 
  
  files[which.max(dates)] # keeps the latest date/version of the file 
}

## data loading ----------------------------------------------------------------
# used in 05.R: lastest version of processed meteo data

data_meteo<-read.csv2(file.path(p.proc.data,'data_meteo_processed.csv'), sep=";", h=T)	
