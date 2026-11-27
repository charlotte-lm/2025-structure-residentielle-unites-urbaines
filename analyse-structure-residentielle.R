#################################################################

# analyse de la structure residentielle dans 10 unites urbaines
# de France metropolitaine a l'echelle du carroyage de
# l'insee 2020 et cartographie

#################################################################

# workspace, librairies, variables, data
# ======================================

## workspace
workspace <- "" ### A RENSEIGNER
setwd(workspace)

## libraries
library(openxlsx) # chargement fichiers excel
library(dplyr) # manipulation data
library(sf)  # manipulation geo
library(happign) # wfs contours administratifs
library(FactoMineR) # pca
library(fastcluster) # cah sans matrice de distance complete
library(mapsf) # cartographie des resultat 
library(maptiles) # fonds de carte

## variables
select_ui <- list("Strasbourg (partie française)", "Montpellier", "Rouen","Grenoble", "Rennes", "Saint-Étienne", "Tours", "Valenciennes (partie française)" ,"Metz", "Orléans") # unites urbaines sélectionnees (population comprise entre 290 000 et 490 000 habitants)

## data
### interne
xlsx_ui = "data/UU2020_au_01-01-2020.xlsx" # tableau correspondance unités urbaines
gpkg_carreaux = "" # carreaux 200m Insee ### A RENSEIGNER

### ign via happign
  # View(get_layers_metadata(data_type = "wfs")) # liste couches disponibles
wfs_com = "ADMINEXPRESS-COG.2019:commune" # communes 2019 (année carreaux) dont population
  # View(as.data.frame(get_wfs_attributes(layer = "ADMINEXPRESS-COG.2019:commune"))) # liste attibuts
# ======


# import et preparation des donnees
# =================================

## import data Insee unites urbaines et filtre sur selection
## ____________________________________________________________

### import tableaux unites urbaines
df_ui_compo <- read.xlsx(xlsx_ui, "Composition_communale", startRow = 6, colNames = TRUE) # table correspondance communes - unites urbaines

df_ui_tab <- read.xlsx(xlsx_ui, "UU2020", startRow = 6, colNames = TRUE) # tableau unités urbaines (nom, code, nb communes...)

### tableau des unites urbaines selectionnees
df_ui <- df_ui_tab %>%
  filter(LIBUU2020 %in% select_ui) # filtre dplyr sur les noms des unites urbaines selectionnees
  # sum(df_ui$NB_COM) # nb total de communes = 489

### ajout colonne libelle_carto
  # df_ui$LIBUU2020
df_ui <- df_ui %>%
  mutate(libelle_carto = recode(LIBUU2020,
         "Valenciennes (partie française)" = "Valenciennes",
         "Strasbourg (partie française)" = "Strasbourg",
         .default = LIBUU2020))

### tableau des communes des unites urbaines selectionnees
df_ui_com <- df_ui_compo %>%
  filter(UU2020 %in% df_ui$UU2020) # filtre dplyr sur les codes geo des unites urbaines selectionnees (489 communes sélectionnées)


### nettoyage environnement
rm(df_ui_compo)
rm(df_ui_tab)


## import communes geo IGN des unites urbaines selectionnees
## _________________________________________________________

### import wfs happign 
sf_ui_com <- get_wfs(layer = wfs_com,
                ecql_filter = paste0("insee_com = '", 
                                     paste(df_ui_com$CODGEO, # filtre sur codes geo
                                           collapse = "' OR insee_com = '"), 
                                     "'"))
  # st_crs(sf_ui_com) # verif crs

### conversion CRS
sf_ui_com <- st_transform(sf_ui_com, 2154)

### ajout code UU2020 sur sf_ui_com
sf_ui_com <- sf_ui_com %>% 
  left_join(df_ui_com %>%
              select(CODGEO, UU2020), 
            by = c("insee_com" = "CODGEO"))


## import carreaux geo et data Insee des unites urbaines selectionnees
## ___________________________________________________________________

### construction requete 
conditions_requete_carreaux <- sapply(seq(1, 26, by = 5), # début de codes geo identifies (5 characteres, jusqu'a 6 codes concatenes)
                                      function(pos) { # pour chaque element de la sequence
                                        paste0("SUBSTR(lcog_geo, ", # construction partie requete condition
                                               pos,
                                               ", 5) IN ('",
                                               paste(df_ui_com$CODGEO,
                                                     collapse = "','"),
                                               "')")}) 

requete_gpkg_carreaux <- paste0("SELECT * FROM carreaux_200m_met WHERE ",
                                paste(conditions_requete_carreaux, collapse = " OR "))

### import sf
sf_ui_carreaux <- st_read(gpkg_carreaux, query = requete_gpkg_carreaux) # import sf des carreaux des communes selectionees
  # st_crs(sf_ui_carreaux) # verif crs

# ======


# analyse en composantes principales
# ====================================

## ajout code ui
int_carreaux_com <- st_intersects(sf_ui_carreaux, sf_ui_com) # indice intersections pour chaque carreaux

sf_ui_carreaux$UU2020 <- sapply(int_carreaux_com, function(i) { 
  if (length(i) == 0) NA_character_ else sf_ui_com$UU2020[i[1]] # si liste d'intersections vide, NA, sinon, premiere intersection conservee
})
  # View(sf_ui_carreaux[is.na(sf_ui_carreaux$UU2020),])

## supression carreaux non affectes
sf_ui_carreaux <- sf_ui_carreaux %>%
  filter(!is.na(sf_ui_carreaux$UU2020))

  # summary(sf_ui_carreaux)
  # hist(sf_ui_carreaux$ind, 200) hist(sf_ui_carreaux$men, add = TRUE, 200)


## préparation du df pour pca
sf_ui_carreaux <-sf_ui_carreaux %>%
  filter(men_coll + men_mais >= 1) # seuls les careaux comptant au moins 1 menage sont conserves

df_pca_ui_carreaux <- data.frame(sf_ui_carreaux) %>% # selection des variables (etude structure residentielle)
  select(idcar_200m,
         men, # nb menages
         men_prop, # nb menages proprietaires
         men_surf, # surface logement carreau
         men_coll, # nb menages en logements collectifs
         log_soc, # nb menages en logement social
         UU2020) %>%
  mutate(
    men_prop = men_prop / men, # calculs taux
    men_coll = men_coll / men,
    log_soc = log_soc / men,
    men_surf = men_surf / men, # surface moyenne logement par menage
    UU2020 = as.factor(UU2020) # UU2020 comme modalite
  )

## pca avec FactoMineR
pca <- PCA(df_pca_ui_carreaux[,2:7], scale.unit = TRUE, quali.sup = 6, graph = FALSE) # plus des trois quart de l'inertie representee sur le premier plan factoriel ; quali.sup = UU2020
 
# analyse de la PCA
  # pca$eig
  # plot(pca, choix = "ind", axes = c(1, 2), col.quali="yellow", label = "none", habillage = "UU2020",  cex = .5)
  # plot(pca, choix = "var", axes = c(1, 2))

# ======


# classification ascendante hierarchique
# ======================================

## cordonnees 2 axes
coords_pca <- pca$ind$coord[, 1:2] # coordonnees 2 premiers axes pca

## cah avec hclust (car matrice de distance trop lourde pour etre calculee avec dist)
hc <- hclust.vector(coords_pca, method = "ward", metric = "euclidean")
  # plot(hc, labels = FALSE) # dendogramme
  # rect.hclust(hc, k = 6, border = "red") # test nb classes

## arbre coupe a 5 cluters
clusters <- cutree(hc, k = 5)

## nettoyage environnement
rm(coords_pca)

# ======


# observation CAH dans PCA et reclassification clusters
# =====================================================

df_pca_ui_carreaux$cluster <-as.factor(clusters) # ajout cluster à df_pca_ui_carreaux

pca_cluster <- PCA(df_pca_ui_carreaux[,2:8], scale.unit = TRUE, quali.sup = c(6, 7), graph = FALSE)
  # plot(pca_cluster, choix = "ind", axes = c(1, 2), col.quali="yellow", label = "none", habillage = "cluster",  cex = .5, new.plot = TRUE)
  # plot(pca_cluster, choix = "var", axes = c(1,2))

# reclassificaton des clusters et ajout à df_pca_ui_carreaux
reclass <- c("1" = 3, "2" = 4, "3" = 5, "4" = 1, "5" = 2) # reclassification clusters
clusters_new <- reclass[as.character(clusters)] # renvoie dans cluster_new la valeur de cluster correspondante dans reclass 
names(clusters_new) <- names(clusters) # remplacement nom pas ceux de cluster 
df_pca_ui_carreaux$cluster_new <-as.factor(clusters_new) # ajout cluster_new à df_pca_ui_carreaux

# ======


# preparation objets pour cartographie
# ========================================
list_ui <- unique(sf_ui_carreaux$UU2020) # liste ui a cartographier

## nouvelle version de sf_ui_carreaux avec valeurs de pca et cluster
sf_ui_carreaux <- sf_ui_carreaux %>% 
  select (idcar_200m, geom) %>%
  left_join(df_pca_ui_carreaux,
            by = "idcar_200m")

## creation des objets carreaux sf par ui
list_sf_ui_carreaux <-vector("list", length(list_ui)) # liste pour stocker les objets carreaux sf
names(list_sf_ui_carreaux) <- list_ui # ajout noms objets

for (i in seq_along(list_ui)) { # creation d'un objet sf carreaux par UU2020
  code <- list_ui[i]
  sf <- sf_ui_carreaux %>%
    filter(UU2020 == code)
  list_sf_ui_carreaux[[i]] <- sf
}

## creation des objets communes sf par ui
list_sf_ui_com <-vector("list", length(list_ui)) # liste pour stocker les objets sf
names(list_sf_ui_com) <- list_ui # ajout noms objets

for (i in seq_along(list_ui)) { # creation d'un objet sf communes par UU2020
  code <- list_ui[i]
  sf <- sf_ui_com %>%
    filter(UU2020 == code)
  list_sf_ui_com[[i]] <- sf
}

# ======


# parametrage des bbox
# ====================

## recherche taille unique bbox (dimensions max de bbox d'origine)
list_sf_ui_bbox <- lapply(list_sf_ui_com, st_bbox) # liste des bbox d'origine

largeurs <- numeric(length(list_sf_ui_bbox)) # stockage des largeurs
hauteurs <- numeric(length(list_sf_ui_bbox)) # stockage des hauteurs

for (i in seq_along(list_sf_ui_bbox)) { # pour chaque ui
  bb <- list_sf_ui_bbox[[i]] # recherche bbox dans liste
  largeurs[i]  <- bb["xmax"] - bb["xmin"] # calcul largeurs et hauteurs
  hauteurs[i]  <- bb["ymax"] - bb["ymin"]
}

max_largeur <- max(largeurs) # largeur maximale
max_hauteur <- max(hauteurs) # hauteur maximale

## parametrage des bbox (bbox )
list_sf_ui_bbox_new <- list_sf_ui_bbox # objet nouvelles bbox

for (i in seq_along(list_ui)) {
  bb <- list_sf_ui_bbox[[i]]
  x_centre <- (bb[["xmin"]] + bb[["xmax"]]) / 2 # recherche centre bbox origine
  y_centre <- (bb[["ymin"]] + bb[["ymax"]]) / 2
  bb_vecteur <- c(
    # calcul coordonnees nvelles bbox et ajout 2000 m de marge
    xmin = x_centre - max_largeur/2-1000, # 
    ymin = y_centre - max_hauteur/2-1000,
    xmax = x_centre + max_largeur/2+1000,
    ymax = y_centre + max_hauteur/2+1000
  )
  bb_new <- st_bbox(bb_vecteur, crs = st_crs(bb))
  list_sf_ui_bbox_new[[i]] <- bb_new
} ###

# ======


# autres parametres cartographie
# ============================================

# libelles classes
libelles_clusters <- c(
  "habitat dense à très dense, surtout en location,\nsurface faible à très faible, logements sociaux\nnombreux",
  "habitat dense à très dense, surtout en location,\nsurface faible à très faible, logements sociaux\npeu nombreux",
  "habitat dense, mixité maisons-habitats collectifs,\nplutôt en location, surface moyenne",
  "habitat peu dense, maisons plutôt en propriété,\nsurface élevée",
  "habitat très peu dense, maisons surtout\nen propriété, surface élevée à très élevée")

# sous-titre
subtitle <- "Analyse de la structuration residentielle\nde dix unités urbaines de France hexagonale\npar classification du carroyage de l'Insee\nà 200 mètres"

# sources
sources <- "Sources : Insee, IGN - Fond de carte : OSM, CartoDB Positron\nRéalisation : Charlotte Le Mogne"

# palette
palette_clusters <- c(
  "1" = "#610345",  
  "2" = "#F72C25",  
  "3" = "#F3B700",  
  "4" = "#235789", 
  "5" = "#06D6A0"   
)

# ======


# creation des cartes
# ===================
pdf("atlas_structure résidentielle_unitées urbaines.pdf", paper = "a4r", width = 0, height = 0) # lancement ecriture pdf

# page 1
par(oma = c(0,0,0,0), mar = c(0,0,0,0)) # Réinitialiser les marges
plot.new()

## titre
par(fig = c(0.3, 0.7, 0.5, 0.65), new = TRUE) 
par(mar = c(0,0,0,0))
plot.new()
text(0.5, 0.5, "Analyse de la structure résidentielle
     de dix unités urbaines", cex = 1.2, font = 2)

## sous-titre
par(fig = c(0.3, 0.7, 0.35, 0.5), new = TRUE) 
par(mar = c(0,0,0,0))
plot.new()
text(0.5, 0.5, "Analyse en composantes principales et classification des carreaux
  des unités urbaines de Saint-Étienne, Rouen, Montpellier, Rennes, Tours,
  Grenoble, Orléans, Metz, Valenciennes et Strasbourg
  
  R avec FactoMineR, fastcluster, mapsf et maptiles
  -
  Charlotte Le Mogne | M2 SIGAT", cex = 0.75, font = 1)

## miniatures cartes
positions <- list( # positions sur les bords de l'espace de travail, debut en haut a gauche puis sens horaire
  c(0, 0.24, 0.65, 0.95), # coin haut gauche
  c(0.26, 0.49, 0.65, 0.95), 
  c(0.51, 0.74, 0.65, 0.95),
  c(0.76, 1, 0.65, 0.95),  # coin haut droit
  c(0.76, 1, 0.35, 0.65),
  c(0.76, 1, 0.05, 0.35), # coin bas droite
  c(0.51, 0.74, 0.05, 0.35),
  c(0.26, 0.49, 0.05, 0.35),
  c(0, 0.24, 0.05, 0.35), # coin bas gauche
  c(0, 0.24, 0.35, 0.65))

for (i in 1:10) { # pour chaque ui
  code <- list_ui[i]
  bb <- list_sf_ui_bbox_new[[i]]
  sf_com <- list_sf_ui_com[[i]]
  sf_carreaux <- list_sf_ui_carreaux[[i]]
  tiles <- get_tiles(bb, provider = "CartoDB.PositronNoLabels", crop = TRUE, zoom = 11)
  
  par(fig = positions[[i]], new = TRUE) # import positions
  par(mar = c(0,0,0,0))
  
  plot.window(xlim = c(bb[["xmin"]], bb[["xmax"]]), # espace graphique avec plot.window
              ylim = c(bb[["ymin"]], bb[["ymax"]]),
              asp  = 1)
  
  plot_tiles(tiles) # fond de carte
  
  mf_map(sf_com, type="base", col="grey100", border="grey40", lwd=0.3, add=TRUE, alpha = 0.6) # communes
  mf_map(sf_carreaux, var="cluster_new", type="typo", pal=palette_clusters, border=NA, leg_pos=NA, add=TRUE) # carreaux
}

# cartes
for (i in seq_along(list_ui)) { # pour chaque ui
  # parametrage boucle
  code <- list_ui[i]
  bb <- list_sf_ui_bbox_new[[i]]
  title <- df_ui$libelle_carto[df_ui$UU2020 == code]
  sf_com <- list_sf_ui_com[[i]]
  sf_carreaux <- list_sf_ui_carreaux[[i]]
  tiles <- get_tiles(bb, provider = "CartoDB.PositronNoLabels", crop = TRUE, zoom = 11)
  
  # parametrage graphique
  par(oma = c(1,1,1,1), mar = c(0,0,0,0)) #marges
  
  # titre
  par(fig = c(0, 0.35, 0.9, 1), new = FALSE)
  plot.new()
  text(0, 0.2, title, cex = 2, font = 2, pos = 4)
  
  # sous titre
  par(fig = c(0, 0.35, 0.75, 0.9), new = TRUE)
  plot.new()
  text(0, 0.2, subtitle, cex = 1, font = 1, pos = 4)
  
  # legende 
  par(fig = c(0, 0.35, 0.15, 0.75), new = TRUE)
  plot.new()
  
  legend("left",
         legend = libelles_clusters,
         fill = palette_clusters,
         title = NA,
         cex = 0.8,
         title.font = 2,
         bty = "n",
         y.intersp = 2)
  
  # sources
  par(fig = c(0, 0.35, 0, 0.15), new = TRUE)
  plot.new()
  text(0, 0.3, sources, cex = 0.5, pos = 4)
  
  # carte / parametrage
  par(fig = c(0.35, 1, 0, 1), new = TRUE)
  par(mar = c(0,0,0,0))
  plot.new()
  
  # carte / fond de carte
  plot.window(xlim = c(bb[["xmin"]], bb[["xmax"]]), # espace graphique
              ylim = c(bb[["ymin"]], bb[["ymax"]]),
              asp  = 1)
  plot_tiles(tiles) #fond de carte osm
  
  # carte / communes et carreaux
  plot.window(xlim = c(bb[["xmin"]], bb[["xmax"]]), # espace graphique
              ylim = c(bb[["ymin"]], bb[["ymax"]]),
              asp  = 1)
  
  mf_map(sf_com, type="base", col="grey100", border="grey40", lwd=0.5, add=TRUE, alpha = 0.6) # communes
  mf_map(sf_carreaux, var="cluster_new", type="typo", pal=palette_clusters, border=NA, leg_pos=NA, add=TRUE) # carreaux
  
  # carte / fleche nord
  x_fleche <- bb[["xmax"]] - 1000 # parametrage position
  y_fleche <- bb[["ymax"]] - 1000
  
  polygon(x = c(x_fleche, x_fleche - 200, x_fleche + 200), y = c(y_fleche + 600, y_fleche, y_fleche), col = "grey40", border = "grey40") # polygone fleche
  text(x_fleche, y_fleche - 1000, "N", cex = 1, font = 2, col = "grey40") # texte fleche
  
  # carte / echelle
  x_scale <- bb[["xmin"]] + 500
  y_scale <- bb[["ymin"]] + 200
  segments(x_scale, y_scale, x_scale + 5000, y_scale, lwd = 1, col = "grey40") # barre 5km
  text(x_scale + 2500, y_scale + 900, "5 km", cex = 0.8, col = "grey40") # texte 5km
}

dev.off() # fin d'écriture du pdf
browseURL("atlas-structure-residentielle-unites-urbaines.pdf")

## =====

