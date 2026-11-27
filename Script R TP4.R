## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(message = FALSE, warning = FALSE, fig.width = 8, fig.height = 5.5)


## ----preparation--------------------------------------------------------------
library(sf)
library(terra)
library(tmap)
library(dplyr)

racine <- normalizePath(getwd(), winslash = "/")
while (!dir.exists(file.path(racine, "03_donnees"))) {
  parent <- dirname(racine)
  if (parent == racine) stop("Ouvrez ce fichier depuis le dossier du cours (SEP) ou l'un de ses sous-dossiers.")
  racine <- parent
}
don <- file.path(racine, "03_donnees")
dir.create("sorties", showWarnings = FALSE)
dep <- st_read(file.path(don, "senegal_indicateurs.gpkg"), "departements", quiet = TRUE)
pays <- st_read(file.path(don, "limites", "senegal_limites_2024.gpkg"), "pays", quiet = TRUE)


## ----surfaces-----------------------------------------------------------------
geodesique <- as.numeric(st_area(dep)) / 1e6
systemes <- c(UTM_28N = "EPSG:32628", Mercator_web = "EPSG:3857", Albers_Afrique = "ESRI:102022")
# À FAIRE : Pour chaque système, calculer les surfaces projetées (km²) et l'écart relatif moyen à la surface géodésique (%)
...


## ----carte--------------------------------------------------------------------
dep_utm <- st_transform(dep, 32628)
# À FAIRE : Construire avec tmap la carte de la densité (quintiles, palette orangée), avec titre, échelle, nord et source
...
carte


## ----export_carte-------------------------------------------------------------
# À FAIRE : Enregistrer la carte dans sorties/tp4_densite.png (largeur 2000 pixels, 200 points par pouce)
...


## ----chirps-------------------------------------------------------------------
p <- rast(file.path(don, "climat", "chirps_senegal_mensuel_1991_2023.nc"))
p
range(time(p))
# À FAIRE : Agréger les cumuls par année (tapp, index "years"), puis calculer la normale 1991-2020
...
# À FAIRE : Calculer l'anomalie relative de 2023 (en % de la normale) et la cartographier avec les limites du pays
...

