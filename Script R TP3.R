## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(message = FALSE, warning = FALSE, fig.width = 8, fig.height = 5.5)


## ----preparation--------------------------------------------------------------
library(sf)
library(classInt)
library(ggplot2)
library(dplyr)


racine <- normalizePath(getwd(), winslash = "/")
while (!dir.exists(file.path(racine, "03_donnees"))) {
  parent <- dirname(racine)
  if (parent == racine) stop("Ouvrez ce fichier depuis le dossier du cours (SEP) ou l'un de ses sous-dossiers.")
  racine <- parent
}
don <- file.path(racine, "03_donnees")
dir.create("sorties", showWarnings = FALSE)
gpkg <- file.path(don, "senegal_indicateurs.gpkg")
st_layers(gpkg)
dep <- st_transform(st_read(gpkg, "departements", quiet = TRUE), 32628) #la couche département du fichier gpkg
arr <- st_transform(st_read(gpkg, "arrondissements", quiet = TRUE), 32628) #la couche arrondissement du fichier gpkg

## ----resume-------------------------------------------------------------------
x <- dep$acces_pied_min
# À FAIRE : Calculer moyenne, médiane, écart type, quartiles et coefficient d'asymétrie (formule des moments)
resultats <- data.frame(
  Indicateur = c(
    "Le temps moyen d'accès  : ",
    "Le temps médian d'accès à pied  : ",
    "L'écart type du temps d'accès  : ",
    "Le premier quartile du temps d'accès : ",
    "Le troisième quartile du temps d'accès : ",
    "Le coefficient d'asymétrie du temps d'accès :  "
  ),
  Valeur = c(
    mean(x, na.rm = TRUE),
    median(x, na.rm = TRUE),
    sd(x, na.rm = TRUE),
    quantile(x, 0.25,na.rm = TRUE),
    quantile(x, 0.75, na.rm = TRUE),
    mean((x - mean(x, na.rm = TRUE))^3, na.rm = TRUE) / sd(x, na.rm = TRUE)^3
  )
)
print(resultats)

## ----graphiques, fig.height = 4-----------------------------------------------
par(mfrow = c(1, 2))
# À FAIRE : Tracer l'histogramme et la boîte à moustaches du temps d'accès
hist(x, main = "Histogramme", xlab = "Valeurs", 
     ylab = "Fréquence", col = "skyblue", border = "white")

boxplot(x, main = "Boîte à moustaches", ylab = "Valeurs",
        col = "lightgreen", horizontal = FALSE)


## ----moyennes-----------------------------------------------------------------
# À FAIRE : Comparer la moyenne simple et la moyenne pondérée par la population du temps d'accès,
moyennes <- data.frame(indicateur=c("moyenne simple", "moyenne pondérée"),
                       valeur=c(mean(x,na.rm = T),
                                weighted.mean(x,dep$population,na.rm = T)))

print(moyennes)
#la moyenne pondérée est inférieur à la moyenne simple du temps d'accès. 

## ----qualitative--------------------------------------------------------------
# À FAIRE : Créer la variable « enclavement » : faible (< 20 %), modéré (20 à 50 %), fort (50 % et plus)
dep$enclavement <- cut(
  dep$part_pop_plus_1h_pied,
  breaks = c(0, 0.2, 0.5, Inf),
  labels = c("Faible", "modéré", "fort"),
  right = F,
  include.lowest = TRUE
)
table(dep$enclavement)


## ----carte_qualitative--------------------------------------------------------
# À FAIRE : Cartographier l'enclavement avec ggplot2 (geom_sf), une palette ordonnée et un titre
library(ggplot2)
library(sf)

ggplot(dep) +
  geom_sf(aes(fill = dep$enclavement), color = "white", linewidth = 0.2) +
  scale_fill_manual(
    values = c(
      "Faible" = "#D9F0D3",
      "modéré" = "#78C679",
      "fort" = "#238443"
    ),
    name = "Niveau d'enclavement"
  ) +
  labs(
    title = "Cartographie du niveau d'enclavement au Sénégal",
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "right"
  )


## ----discretisations, fig.width = 10, fig.height = 7--------------------------
methodes <- c(equal = "Amplitudes égales", quantile = "Quantiles", fisher = "Seuils naturels (Fisher-Jenks)",
              sd = "Moyenne et écart type")
# À FAIRE : Calculer les bornes de 5 classes avec classIntervals (style m), puis cartographier

par(mfrow = c(2, 2), mar = c(1, 1, 2, 1))

for (m in names(methodes)) {
  
  # Calcul des bornes de 5 classes
  bornes <- classIntervals(dep$part_pop_plus_1h_pied, n = 3, style = m)$brks
  
  # Création des 5 catégories
  dep$classe <- cut(dep$part_pop_plus_1h_pied, breaks = bornes,
                    include.lowest = TRUE)
  
  # Cartographie
  p <- ggplot(dep) +
    geom_sf(aes(fill = classe), color = "white", linewidth = 0.2) +
    scale_fill_brewer(palette = "YlOrRd", name = "Enclavement") +
    labs(title = methodes[m]) +
    theme_void() +
    theme(plot.title = element_text(face = "bold", size = 11),
          legend.position = "bottom")
  
  print(p)
}


## ----driftmap, fig.width = 10, fig.height = 4---------------------------------
colnames(arr)
xy <- st_coordinates(st_centroid(arr)) / 1000          # km, UTM 28 N
#calcul des coordonnées géographiques (X et Y) du centroïde de chaque entité de arr, puis convertion de ces coordonnées de mètres en kilomètres.

v <- arr$pluie_normale_mm
bande <- function(coord, n = 6) cut(coord, breaks = seq(min(coord), max(coord), #création des seuils de coupure; cut répartis les observations dans les seuils retenus.
                                                        length.out = n + 1),
                                    include.lowest = TRUE, #inclut la valeur minimale dans l'intervalle
                                    labels = FALSE)
# À FAIRE : Calculer moyenne et médiane de v par bande de latitude (Y) et par bande de longitude (X)
# Discrétisation des coordonnées en 6 bandes
bande_lat <- bande(xy[, 2])
bande_lon <- bande(xy[, 1])

# Moyenne et médiane par bande de latitude
lat <- sapply(1:6, function(i) mean(v[bande_lat == i], #pour chaque bande de latitudes, on calcule la moyenne en enlevant les valeurs manquantes
                                    na.rm = TRUE))
lat_med <- sapply(1:6, function(i) median(v[bande_lat == i], #pour chaque bande de latitudes, on calcule la médiane en enlevant les valeurs manquantes
                                          na.rm = TRUE))

# Moyenne et médiane par bande de longitude
lon <- sapply(1:6, function(i) mean(v[bande_lon == i], #pour chaque bande de longitude, on calcule la moyenne en enlevant les valeurs manquantes
                                    na.rm = TRUE))
lon_med <- sapply(1:6, function(i) median(v[bande_lon == i], #pour chaque bande de longitude, on calcule la médiane en enlevant les valeurs manquantes
                                          na.rm = TRUE))


par(mfrow = c(1, 2))
plot(lat, # les données à représentés (axe des ordonnées)
     seq_along(lat), #génère une séquence d'entier égale au nbre d'élts de lat
     #cela permet de positionner les 6 valeurs de lat sur l'axe vertical
     type = "b", #les points seront reliés par des lignes
     pch = 19, #forme des points (cercle ronds)
     col = "#C0392B", #couleur
     xlab = "Pluie normale (mm)", 
     ylab = "Bande (1 = sud)", 
     main = "Par bande de latitude", # titres
     xlim = range(c(lat, lat_med))) #identifie la plus petite et la plus grande valeur des deux séries, de façon simulatanée
#cela permet de définir l'envergure de l'axe des abscisses
lines(lat_med, seq_along(lat_med), type = "b", pch = 15,
      lty = 2, #ligne discontinue
      col = "#003F60")
plot(seq_along(lon), lon, type = "b", pch = 19, col = "#C0392B", xlab = "Bande (1 = ouest)",
     ylab = "Pluie normale (mm)", main = "Par bande de longitude", ylim = range(c(lon, lon_med)))
lines(seq_along(lon_med), lon_med, type = "b", pch = 15, lty = 2, col = "#003F60")
par(mfrow = c(1, 1))


## ----angleplot----------------------------------------------------------------
paires <- t(combn(nrow(arr), 2)) # génère toutes les combinaisons de paires d'arrondissement
dx <- xy[paires[, 2], "X"] - xy[paires[, 1], "X"] #écart est ouest entre les deux centroïdes.   C'est positif si le deuxième est plus à l'est
dy <- xy[paires[, 2], "Y"] - xy[paires[, 1], "Y"] #écart nord sud entre les deux centroïdes. Si c positif, le deuxième est plus au nord. 
# À FAIRE : Calculer l'angle de chaque couple (degrés, entre 0 et 180) et l'écart absolu de pluie
angle <- (atan2(dy, dx) * 180 / pi) %% 180 #on calcul l'arc tangente et on fait modulo pi
ecart <- abs(v[paires[, 2]] - v[paires[, 1]])# la différence de pluie entre les deux arrondissements 

classes <- cut(angle, seq(0, 180, 15), include.lowest = TRUE) #on génère des classes par bon de 15
med <- tapply(ecart, classes, median)
#tapply(X, INDEX, FUN) découpe X selon les niveaux de INDEX, puis applique FUN à chaque groupe.
#pour chaque classe d'angle, on prend les écarts de pluie des paires concernées et on en calcule la médiane.

plot(angle, ecart, pch = 16, cex = 0.3, col = adjustcolor("#003F60", 0.15), xlab = "Angle (0 = est-ouest, 90 = nord-sud)",
     ylab = "|écart de pluie normale| (mm)", ylim = c(0, quantile(ecart, 0.98)))
lines(seq(7.5, 172.5, 15),# positions x des 12 points, soit le centre de chaque classe de 15° (7,5 est le milieu de [0,15], 22,5 celui de (15,30], etc., jusqu'à 172,5 pour (165,180]).
      med, #les 12 écarts médians, positions y.
      type = "b", pch = 19, col = "#C0392B", lwd = 2) #relier par un


## ----maup---------------------------------------------------------------------
# À FAIRE : Calculer la corrélation entre log(densité) et log(temps d'accès) par département, puis par arrondissement

cor_log <- function(d) {
  x <- log(d$densite_hab_km2); y <- log(d$acces_pied_min)# calcul du logarithme de la densité et du temps d'accès
  ok <- is.finite(x) & is.finite(y) #on s'assure qu'il n'y a pas des valeurs manquantes (quand temp ou densité=0) et log(0) = -Inf       
  if (sum(ok) < 3) return(NA_real_)   #s'il y a moins de 3 valeurs, la corrélation n'a plus de sens                    # trop peu d'observations
  cor(x[ok], y[ok])
}

donnees <- st_drop_geometry(arr)                         # enlève la géométrie (sf)
#arr est un objet sf : un tableau de données dont une colonne spéciale, geometry, contient les polygones (contours) de chaque arrondissement. 
#st_drop_geometry() supprime cette colonne et renvoie un data.frame ordinaire, avec uniquement les attributs (densité, temps d'accès, département, etc.).
# Avec un objet sf, group_by() puis summarise() fusionne les géométries de chaque groupe (opération coûteuse).
#Gagner en rapidité et en mémoire. Les polygones sont lourds. Les retirer rend le calcul plus rapide.

# Corrélation par département, puis par arrondissement
cor_dep <- donnees |> group_by(departement)    |> group_modify(~ tibble(r = cor_log(.x), n = nrow(.x)))
cor_arr <- donnees |> group_by(arrondissement) |> group_modify(~ tibble(r = cor_log(.x), n = nrow(.x)))

paste("le coef de  corrélation de pearson entre la densité et le temps d'accès à Dakar est : ", cor_dep$r[cor_dep$departement == "Dakar"])
paste("le coef de  corrélation de pearson entre la densité et le temps d'accès à Tambacounda est : ", cor_dep$r[cor_dep$departement == "Tambacounda"])
