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

## Plot ------------------------------------------------------------------------
### LUTRA ----------------------------------------------------------------------

#2025
ggplot(lutra25, aes(x = transect , y = tot_t25)) +
  geom_col() +
  # geom_text(aes(label = n_estimates,
  #               y = n_estimates + max(n_estimates) * 0.03),
  #           size = 3.5) +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Number of posiitive transect")

#2026
ggplot(lutra26, aes(x = transect , y = tot_t26)) +
  geom_col() +
  # geom_text(aes(label = n_estimates,
  #               y = n_estimates + max(n_estimates) * 0.03),
  #           size = 3.5) +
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
  # geom_text(aes(label = n_tot,
  #               y = n_tot + 0.07),
  #           size = 3,
  #           # colour = year
  #           ) +
  theme_light() +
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
  # geom_text(aes(label = n_tot,
  #               y = n_tot + 0.07),
  #           size = 3,
  #           # colour = year
  #           ) +
  theme_light() +
  labs(
    x = "Transects",
    y = "Number of positive transect",
    fill = "Year"
  )
    

### COYPUS ---------------------------------------------------------------------

#2025
ggplot(coypus25, aes(x = transect , y = tot_t25)) +
  geom_col() +
  # geom_text(aes(label = n_estimates,
  #               y = n_estimates + max(n_estimates) * 0.03),
  #           size = 3.5) +
  theme_light() +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5, hjust = 0.5)) +
  labs(x = "Transects", y = "Number of posiitive transect")

#2026
ggplot(coypus26, aes(x = transect , y = tot_t26)) +
  geom_col() +
  # geom_text(aes(label = n_estimates,
  #               y = n_estimates + max(n_estimates) * 0.03),
  #           size = 3.5) +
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
      "Lutra lutra.tot_t25"      = "lightsalmon2",
      "Myocastor coypus.tot_t25" = "lightblue",
      "Lutra lutra.tot_t26"      = "coral",
      "Myocastor coypus.tot_t26" = "steelblue2"
    )) +
    theme_light()
  