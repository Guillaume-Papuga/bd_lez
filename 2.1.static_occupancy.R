# 2.1. -------------------------------------------------------------------------
# Static Occupancy Modeling  ---------------------------------------------------
# -> prepare data for occupancy model 
# -> run analysis 
# -> load figure script 

library(unmarked)	# charger le package unmarked
library(AICcmodavg)	# charger le package AICcmodavg
library(boot)

# Data -------------------------------------------------------------------------
## Detection histories ---------------------------------------------------------
sp <- c("data_coypus_2026", "data_coypus_2025",
        "data_lutra_2026", "data_lutra_2025")
for (s in sp) {
  detect <- get(s) # chargement du df 
  yy <- str_sub(s,-2,-1) # on récup l'année 
  
  # rownames(detect) <- detect[,1] # on passe les nom de transect en rownames
  # detect[,1] <- NULL # on suppr la col de transect 
  if (yy == 26) {
    detect <- detect[2:nrow(detect),] # on suppr L01 car pas prospecté 
  }
  nsites <- length(detect[,1]) # on recupère le nb de sites
  
  hist<-rep(x = NA, times = nsites) # on créé le vecteur pour récupérer les histoires de capture 
  for (i in 1:nsites) {
    hist[i]<-paste(detect[i,2:ncol(detect)], sep="", collapse="") # boucle pour histoire de capture 
    hist[i]<-gsub("NA","",hist[i])
  } 
  
  if (yy == 26){# 3 occasions pour 2026
    df <- data.frame(occ.1 = rep(NA, times = nsites), # on créé le df pour récupérer
                   occ.2 = rep(NA, times = nsites), # les statuts d'occ par occasion de capture 
                   occ.3 = rep(NA, times = nsites)) # (enlever les NA de nn prospection )
    for (o in 1:3){
      for (i in 1:nsites) {
        df[i,o] <- substr(hist[i],start = o, stop = o) # on attribut par occasion et site au df 
      }}
    
    }else{ # 4 occasions pour 2025
    df <- data.frame(occ.1 = rep(NA, times = nsites), # on créé le df pour récupérer
                     occ.2 = rep(NA, times = nsites), # les statuts d'occ par occasion de capture 
                     occ.3 = rep(NA, times = nsites), # les statuts d'occ par occasion de capture 
                     occ.4 = rep(NA, times = nsites)) 
    for (o in 1:4){
      for (i in 1:nsites) {
        df[i,o] <- substr(hist[i],start = o, stop = o) # on attribut par occasion et site au df 
        
      }
    }
  }
  rownames(df) <- detect$transect
  assign(paste0("hist_",s),df) # on stock par sp et pas année 
}

## Covariates ------------------------------------------------------------------
source(file = file.path(paste0(dir, "/05.Data_Covariates.AG.R")))


### Ordonnées pour 2025 ---------------------------------------------------------
obscov.2025<-list(Urb=Urban_area2025,
                  )	
### Ordonnées pour 2026 ---------------------------------------------------------
obscov.2026<-list(Urb=Urban_area2026,
                  )	





