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
list.files(file.path(don, "rasters"))


pop <- rast(file.path(don,"rasters","population_worldpop_2020.tif"))

## ----surfaces-----------------------------------------------------------------
st_crs(dep)$epsg
geodesique <- as.numeric(st_area(dep)) / 1e6
systemes <- c(UTM_28N = "EPSG:32628", Mercator_web = "EPSG:3857", Albers_Afrique = "ESRI:102022")
# À FAIRE : Pour chaque système, calculer les surfaces projetées (km²) et l'écart relatif moyen à la surface géodésique (%)

#Surfaces projetées (km²) pour chaque système : une colonne par CRS
surfaces_proj <- sapply(systemes, function(crs) {
  as.numeric(st_area(st_transform(dep, crs))) / 1e6 # as.numeric car st_area() renvoie un objet de classe units (avec l'unité m^2 attachée
})
# surfaces_proj est une matrice : lignes = départements, colonnes = systèmes

#Écart relatif (%) par entité, signé : (projetée - géodésique) / géodésique
ecarts <- (surfaces_proj - geodesique) / geodesique * 100
#Écart relatif moyen par système
ecart_moyen_abs <- colMeans(abs(ecarts), na.rm = TRUE)   # moyenne en valeur absolue
resultats <- data.frame(
  systeme = names(systemes),
  crs = unname(systemes),
  surface_totale_km2 = colSums(surfaces_proj, na.rm = TRUE),
  ecart_moyen_abs_pct = round(ecart_moyen_abs, 3),
  row.names = NULL
)

print(resultats)
cat("Surface géodésique totale (km²) :", round(sum(geodesique, na.rm = TRUE), 1), "\n")


## ----carte--------------------------------------------------------------------
dep_utm <- st_transform(dep, 32628)
# À FAIRE : Construire avec tmap la carte de la densité (quintiles, palette orangée), avec titre, échelle, nord et source
pop_dep <- exactextractr::exact_extract(pop, dep, "sum")

dep_utm <- dep_utm |>
  mutate(densite = pop_dep / surfaces_proj[,"UTM_28N"])

carte <- tm_shape(dep_utm) +
  tm_polygons(
    fill = "densite",
    fill.scale = tm_scale_intervals( #discréditer suivant les quintiles
      style  = "quantile",
      n      = 5, #pour les quintiles
      values = "brewer.oranges",
      label.format = list(digits = 0, big.mark = " ")
    ),
    fill.legend = tm_legend(title = "Densité (hab./km²)"),
    col = "white", lwd = 0.6
  ) +
  tm_title("Densité de population par département, Sénégal") +
  tm_scalebar(position = tm_pos_out("center", "bottom")) +
  tm_compass(type = "arrow", position = c("right", "top")) +
  tm_credits("Source : World pop, HDX",
             position = tm_pos_out("center", "bottom"), size = 0.7) +
  tm_layout(frame = FALSE, legend.outside = TRUE)
carte
## ----export_carte-------------------------------------------------------------
# À FAIRE : Enregistrer la carte dans sorties/tp4_densite.png (largeur 2000 pixels, 200 points par pouce)
tmap_save(carte,
          filename = "sorties/tp4_densite.png",
          width = 2000, units = "px", dpi = 200)


## ----chirps-------------------------------------------------------------------
p <- rast(file.path(don, "climat", "chirps_senegal_mensuel_1991_2023.nc"))
p
range(time(p))
# À FAIRE : Agréger les cumuls par année (tapp, index "years"), puis calculer la normale 1991-2020
# Cumul annuel : somme des 12 mois de chaque année (une couche par année)
p_an <- tapp(p, index = "years", fun = "sum", na.rm = TRUE)
class(p_an)# raster
#p_an est un raster avec 33 couches (de 91 à 2023). On voit que les couches sont données par l'index

p_mois <- tapp(p, index = "months", fun = "sum", na.rm = TRUE)
#ici, puisque l'index, c'est month, alors c'est 12 couches.
#lignes, colonnes (l'espace, X et Y) et couches (le temps)
#tapp agrège seulement sur la dimension temporelle, pas spatiale. 
#C'est pour cela que la taille x,y et la résolution ne change pas. 

names(p_an) <- unique(format(time(p), "%Y"))   # noms = années

# Normale 1991-2020 : moyenne des cumuls annuels sur la période
annees <- as.numeric(names(p_an))
normale <- mean(p_an[[annees >= 1991 & annees <= 2020]], na.rm = TRUE)
#mean est une fonction de synthèse qui s'applique entre les couches, pixel par pixel
# mean n'a pas d'argument de regroupement. c'est pour cela que le résultat est une seule couche. 
names(normale) <- "normale_1991_2020"

normale
plot(normale, main = "Normale pluviométrique 1991-2020 (mm/an)")

# À FAIRE : Calculer l'anomalie relative de 2023 (en % de la normale) et la cartographier avec les limites du pays
anom <- (p_an[["2023"]] - normale) / normale * 100
names(anom) <- "anomalie_2023"
crs(anom, describe = TRUE)$code#CRS84
st_crs(dep)#4326
pays <- dep |> st_union() |> st_as_sf() #union fusionne les ligne des polygones internes
anom_sn <- mask(crop(anom, vect(pays)), #crop(anom, ...) réduit l'emprise du raster au rectangle englobant le pays
                vect(pays) #mask (.., vect) met à NA toutes les cellules situées hors du polygone du pays
                )

carte_anom <- tm_shape(anom_sn) +
  tm_raster(
    col = "anomalie_2023",
    col.scale = tm_scale_continuous(
      values = "brewer.br_bg",
      midpoint = 0,
      limits = c(-45, 45),            # bornes symétriques : le blanc reste centré sur 0
      ticks = seq(-40, 40, by = 20),  # graduations lisibles
      label.format = list(suffix = " %")
    ),
    col.legend = tm_legend(
      title = "Anomalie\n(% de la normale)",
      position = tm_pos_out("right", "center"),
      orientation = "portrait",
      height = 20,                    # barre plus haute
      width = 4,
      title.size = 0.9,
      text.size = 0.8,
      frame = FALSE
    )
  ) +
  tm_shape(pays) +
  tm_borders(col = "black", lwd = 1.2) +
  tm_title("Anomalie pluviométrique relative 2023 (réf. 1991-2020)") +
  tm_scalebar(position = tm_pos_out("center", "bottom")) +
  tm_compass(type = "arrow", position = c("right", "top")) +
  tm_layout(frame = FALSE, legend.outside = TRUE)

carte_anom
