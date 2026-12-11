## test

data<-read.csv2('lutra_presence.csv', sep=",", h=T)	
View(data)

# 01. packages.R
# 02 load_data.R :
## construire un référentiel (on ne touche jamais aux excels ; on fait les modifs toujours sur R)
## write.csv -> data processed (import d'abord en xls) et on règle les décimales
## structure : enlever les onglets (tout sur un meme fichier en gros bloc)
## pas de fusion des cellules !!
## définition du nom des variables (glossaire)

# 03 jeudedonnee1.R
## description du jeu de données
## nom des différentes variabkes
## > read(...)
## > str
## write.csv()
