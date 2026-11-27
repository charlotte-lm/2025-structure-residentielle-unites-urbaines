# Structure résidentielle dans 10 unités urbaines (carroyage Insee 200 m)

Analyse en composantes principales et classification ascendante hiérarchique du carroyage à 200 mètres de l'Insee dans dix unités urbaines de France hexagonale : Saint-Étienne, Rouen, Montpellier, Rennes, Tours, Grenoble, Orléans, Metz, Valenciennes et Strasbourg.

## Contenu du dépôt

- `analyse-structure-residentielle.R` : script principal d'analyse et de cartographie en R (ACP, CAH et export de l'atlas PDF)
- `data/` *(non versionné)* : données sources brutes (Insee, IGN)

## Données

- **Unités urbaines** : Insee, Base des unités urbaines 2020   
source : <https://www.insee.fr/fr/information/4802589>  
fichier : (`UU2020_au_01-01-2020.xlsx`)  

- **Données carroyées** : Insee, Revenus, pauvreté et niveau de vie, Données carroyées, Dispositif Fichier localisé social et fiscal (Filosofi) 
source : <https://www.insee.fr/fr/statistiques/6215138?sommaire=6215217#dictionnaire>  
fichier : <https://www.insee.fr/fr/statistiques/fichier/7655475/Filosofi2019_carreaux_200m_gpkg.zip>  

- **Contours administratifs** : IGN, contours communaux (`ADMINEXPRESS-COG.2019:commune`) 
source : WFS avec `happign`

- **Fonds de carte** : `CartoDB.PositronNoLabels` via `maptiles`

### Variables et indicateurs mobilisés

Variables transformées et utilisées pour l'analyse de la structure résidentielle (en ratios / surface moyenne par ménage) :

- Nombre de ménages (`men`)
- Part des ménages propriétaires (`men_prop / men`)
- Surface moyenne des logements par ménage (`men_surf / men`)
- Part des ménages en logements collectifs (`men_coll / men`)
- Part des ménages en logement social (`log_soc / men`)

Dictionnaire des indicateurs de référence du carroyage à 200 m :

- `idcar_200m` : identifiant Inspire du carreau de 200 m
- `I_est_200` : vaut 1 si le carreau est imputé par une valeur approchée, 0 sinon
- `lcog_geo` : code officiel géographique de la ou des commune(s) dans laquelle (lesquelles) se trouve le carreau
- `men` : nombre de ménages
- `Men_1ind` : nombre de ménages d’un seul individu
- `men_prop` : nombre de ménages propriétaires
- `men_surf` : somme de la surface des logements du carreau
- `men_coll` : nombre de ménages en logements collectifs
- `men_mais` : nombre de ménages en maison
- `Log_av45` : nombre de logements construits avant 1945
- `Log_45_70` : nombre de logements construits entre 1945 et 1969
- `Log_70_90` : nombre de logements construits entre 1970 et 1989
- `Log_ap90` : nombre de logements construits depuis 1990
- `Log_inc` : nombre de logements dont la date de construction est inconnue
- `log_soc` : nombre de logements sociaux

## Configuration

**Packages R à installer au préalable :**

- **`openxlsx`**
- **`dplyr`**
- **`sf`**
- **`happign`**
- **`FactoMineR`**
- **`fastcluster`**
- **`mapsf`**
- **`maptiles`**

**Paramètres à renseigner en tête de script :**

- `workspace` : chemin du répertoire de travail local
- `gpkg_carreaux` : chemin vers le GeoPackage des carreaux Insee 200 m (`carreaux_200m_met`)
- `xlsx_ui` : chemin vers le fichier `UU2020_au_01-01-2020.xlsx` (par défaut à la racine du répertoire de travail)

## Workflow

1. **Préparation des données** : sélection des dix unités urbaines et de leurs communes, requête SQL ciblée sur le GeoPackage des carreaux 200 m, intersection spatiale avec les communes et filtrage des carreaux comportant au moins un ménage.
2. **ACP et CAH** : calcul des ratios résidentiels par carreau, analyse en composantes principales (`FactoMineR`), classification ascendante hiérarchique (`fastcluster`, critère de Ward) en 5 classes et reclassification des clusters.
3. **Cartographie** : standardisation de la taille des emprises (`bbox`) sur l'ensemble des unités urbaines et export d'un atlas PDF (`atlas-structure-residentielle-unites-urbaines.pdf`) via `mapsf` et `maptiles`.