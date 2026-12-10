# 05
# DATA COVARIATES --------------------------------------------------------------
# -> creates covariates datas for analysis 
## Urban Area ------------------------------------------------------------------
source(file = file.path(paste0(dir, "/111.DM_dataCLC_proportion.AG.R")))

## Filtering -------------------------------------------------------------------
Urban_area <- Surfaces |>
  filter(Code_18 %in% c('112','121','122'))|>
  group_by(River)|>
  summarize(Proportion_Urbain = sum(Proportion_CLC))|>
  filter(River != c("Lez", "Mosson"))
Urban_area[nrow(Urban_area)+1,1] <- "L01"
Urban_area[nrow(Urban_area),2] <- 0

# 112	Discontinuous urban fabric
# 121	Industrial or commercial units
# 122	Road and rail networks and associated land

## Flow rate -------------------------------------------------------------------
read.csv()






