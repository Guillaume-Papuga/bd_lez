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
flow_Lez_amont <- read.csv(file.path(p.flow,"/data_debit_LezY3200020_2025-2026.csv"),
         sep = ",")
flow_Lez_amont$Date..TU. <- substr(flow_Lez_amont$Date..TU. , 
                                   start = 1,
                                   stop = 10)

flow_Lez_aval <- read.csv(file.path(p.flow,"/data_debit_LezY3210021_2025-2026.csv"),
                           sep = ",")
flow_Lez_aval$Date..TU. <- substr(flow_Lez_aval$Date..TU. , 
                                   start = 1,
                                   stop = 10)

flow_Mosson <- read.csv(file.path(p.flow,"/data_debit_MossonY3110003_2025-2026.csv"),
                           sep = ",")
flow_Mosson$Date..TU. <- substr(flow_Mosson$Date..TU. , 
                                  start = 1,
                                  stop = 10)
# flow_Mosson$Valeur..en.m..s. <- -flow_Mosson$Valeur..en.m..s.

flow <- rbind(flow_Lez_amont, flow_Mosson)

png(file.path(p.figures.dm,paste0("flow.rate.png")),
    width = 800,
    height = 300)
ggplot() +
  geom_col(data = flow_Lez_amont, aes(x = Date..TU., y = Valeur..en.m..s., fill = "flow_Lez_amont")
           ) +
  geom_col(data = flow_Mosson, aes(x = Date..TU., y = Valeur..en.m..s., fill = "flow_Mosson")
           )+
  scale_x_discrete(breaks = c('2025-01-01',
                              '2025-07-31',
                              '2026-01-01',
                              '2026-07-31',
                              '2026-12-06'))+
  scale_fill_manual(
    name   = "Rivière", 
    values = c("flow_Lez_amont" = "#222E50","flow_Mosson" = "#435B9D"),
    labels = c("flow_Lez_amont" = "Lez","flow_Mosson" = "Mosson")
  )+
  
  labs(title = "Débit Moyen journalier aux stations Y3200020 (Lez) et Y3110003 (Mosson)",
       caption = "Source : Eau de France, Hydroportail",
       x = "Date", y = "Débit moyen journalier (m/s)") +
  theme(
    legend.title = element_text(size = 14, face = "bold"),
    legend.text  = element_text(size = 14),
    axis.title = element_text(size = 14),
    axis.text = element_text(inherit.blank = T),
    plot.title = element_text(size = 16, face = "bold")
  )
dev.off()
### Correlation flow rate Lez - Mosson ----------------------------------------- 
flow.cor <- flow_Mosson |>
  left_join(flow_Lez_amont, by = "Date..TU.")
cor(flow.cor$Valeur..en.m..s..x, flow.cor$Valeur..en.m..s..y,
    use = "complete.obs")

