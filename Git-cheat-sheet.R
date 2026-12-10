# GIT CHEAT SHEET --------------------------------------------------------------
## remove commits ---------------------------------------------------------------
# -> (faire attention à garder les modifs dans un bloc note avant de lancer dans
#    le terminale) : A faire en DERNIER recours 

# git reset --hard HEAD~1

### Version douce --------------------------------------------------------------
# -> pas de suppression des modifs seulement des commits 
# git reset --soft HEAD~1


## Gadget mais rigolo ----------------------------------------------------------
# -> Obtenir un diagramme résumé d'un repo GitHub
# remplacer "hub" par "diagram" dans URL de repos : 

# -> Obtenir un résumé d'un repo GitHub
# remplacer "hub" par "ingest" dans URL de repos : 


# R cheat sheet ----------------------------------------------------------------
# -> toutes les functions d'un package 
methods(class = "sf")

## base ------------------------------------------------------------------------
cor(x, y, use = "complete.obs") # pour skip la présence de NA 

## Package : sf ----------------------------------------------------------------
# st_join : recupérer les intersections 
# join = st_is_within_distance, dist = 500 # avec de la liberté sur intersection 
# join = st_intersects # si on veut intersection stricte

