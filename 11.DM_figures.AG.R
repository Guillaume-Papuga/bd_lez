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
  y <- y[,3:10]
  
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

## Pourcentage de recouvrement CLC ---------------------------------------------
CLC100_Lez <- st_read(file.path(p.carto, "CLC_Buffer100_Lez.shp"))
CLC100_Mosson <- st_read(file.path(p.carto, "CLC_Buffer100_Mosson.shp"))
CLC100_Transect <- st_read(file.path(p.carto, "CLC_Buffer100_tr.shp"))








