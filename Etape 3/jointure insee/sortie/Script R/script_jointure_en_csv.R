# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3, tache 1 : import et jointure spatiale avec les donnees carroyees Insee
#
# Entrees (lecture seule) :
#   ../../Etape 1/donnee/donnee/insee/donnee traiter/carreaux_paris_200m.csv   (carreaux Insee)
#   ../../Etape 1/donnee/donnee fusionner/kebabs_fusion.csv                     (776 kebabs)
#   ../../Etape 1/donnee/donnee/base kebab_oms/donnee traiter/kebabs_osm_propre.csv
#   ../../Etape 1/donnee/donnee/base_kebab_frite/donnee traiter/kebabfrites_propre.csv
#   ../../Etape 2/carte densite 200m/kebabs_par_carreau.csv                     (controle)
# Sortie (dans ce dossier) : jointure_kebabs_insee.csv
#
# Jointure spatiale : chaque kebab est place dans le carreau de 200 m qui
# contient sa position (projection EPSG:3035, comme la grille de l'Insee), puis
# on compte les kebabs de chaque carreau et on les met a cote des variables
# Insee du carreau. Deux comptages : 776 (base actuelle) et 866 ("pire cas" ou
# les 90 fusions incertaines sont defaites).
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_jointure.R

# ---------------------------------------------------------------- chemins
args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
racine <- normalizePath(file.path(ici, "..", ".."), winslash = "/")
etape1 <- file.path(racine, "Etape 1", "donnee")
if (!dir.exists(etape1)) etape1 <- file.path(racine, "donnee")   # au cas ou "Etape 1" serait a la racine
lire <- function(...) read.csv(file.path(...), sep = ";", fileEncoding = "UTF-8-BOM",
                               stringsAsFactors = FALSE, check.names = FALSE)

# ---------------------------------------------------------------- 1. import
insee <- lire(etape1, "donnee", "insee", "donnee traiter", "carreaux_paris_200m.csv")
fusion <- lire(etape1, "donnee fusionner", "kebabs_fusion.csv")
osm <- lire(etape1, "donnee", "base kebab_oms", "donnee traiter", "kebabs_osm_propre.csv")
kf <- lire(etape1, "donnee", "base_kebab_frite", "donnee traiter", "kebabfrites_propre.csv")
cat("Import : carreaux Insee", nrow(insee), "| kebabs", nrow(fusion), "\n")

# ---------------------------------------------------------------- projection EPSG:3035 (LAEA)
A <- 6378137; Fa <- 1 / 298.257222101; E2 <- 2 * Fa - Fa^2; E <- sqrt(E2)
PHI0 <- 52 * pi / 180; LAM0 <- 10 * pi / 180; FE <- 4321000; FN <- 3210000
q_ <- function(phi) { s <- sin(phi); (1 - E2) * (s / (1 - E2 * s^2) - (1 / (2 * E)) * log((1 - E * s) / (1 + E * s))) }
QP <- q_(pi / 2); BETA0 <- asin(q_(PHI0) / QP); RQ <- A * sqrt(QP / 2)
D <- A * (cos(PHI0) / sqrt(1 - E2 * sin(PHI0)^2)) / (RQ * cos(BETA0))
vers_3035 <- function(lon, lat) {
  phi <- lat * pi / 180; lam <- lon * pi / 180; beta <- asin(q_(phi) / QP)
  b <- RQ * sqrt(2 / (1 + sin(BETA0) * sin(beta) + cos(BETA0) * cos(beta) * cos(lam - LAM0)))
  cbind(x = FE + b * D * cos(beta) * sin(lam - LAM0),
        y = FN + (b / D) * (cos(BETA0) * sin(beta) - sin(BETA0) * cos(beta) * cos(lam - LAM0)))
}
# controle sur l'exemple officiel de l'IOGP (50 N, 5 E -> 3962799,45 E ; 2999718,85 N)
stopifnot(abs(vers_3035(5, 50)[1, "x"] - 3962799.45) < 0.01, abs(vers_3035(5, 50)[1, "y"] - 2999718.85) < 0.01)

carreau_de <- function(lon, lat) {
  xy <- vers_3035(lon, lat)
  sprintf("CRS3035RES200mN%.0fE%.0f", floor(xy[, "y"] / 200) * 200, floor(xy[, "x"] / 200) * 200)
}

# ---------------------------------------------------------------- 2. les deux versions des kebabs
k776 <- data.frame(lon = fusion$lon, lat = fusion$lat)
incert <- fusion$fusion_incertaine == 1
o <- osm[match(fusion$id_osm[incert], osm$id_osm), ]
k <- kf[match(fusion$id_kf[incert], kf$id_kf), ]
k866 <- rbind(k776[!incert, ], data.frame(lon = o$lon, lat = o$lat), data.frame(lon = k$lon, lat = k$lat))
stopifnot(nrow(k776) == 776, nrow(k866) == 866, !anyNA(k866))

# ---------------------------------------------------------------- 3. jointure spatiale
compte <- function(pts) {
  id <- carreau_de(pts$lon, pts$lat)
  list(par_carreau = table(factor(id[id %in% insee$idcar_200m], levels = insee$idcar_200m)),
       hors = sum(!id %in% insee$idcar_200m))
}
c776 <- compte(k776); c866 <- compte(k866)

tab <- data.frame(idcar_200m = insee$idcar_200m,
                  nb_kebabs_776 = as.integer(c776$par_carreau),
                  nb_kebabs_866 = as.integer(c866$par_carreau))
tab <- cbind(tab, insee[, setdiff(names(insee), "idcar_200m")])

# ---------------------------------------------------------------- 4. controles
etape2 <- lire(racine, "Etape 2", "carte densite 200m", "kebabs_par_carreau.csv")
memes_carreaux <- identical(etape2$idcar_200m, tab$idcar_200m)
memes_comptes <- memes_carreaux && all(etape2$nb_kebabs_776 == tab$nb_kebabs_776) && all(etape2$nb_kebabs_866 == tab$nb_kebabs_866)

write.table(tab, file.path(ici, "jointure_kebabs_insee.csv"), sep = ";", dec = ".", row.names = FALSE,
            fileEncoding = "UTF-8", na = "")

cat("Jointure : ", nrow(tab), " carreaux, ", ncol(tab), " colonnes\n", sep = "")
cat("776 kebabs : ", sum(tab$nb_kebabs_776), " dans un carreau habite + ", c776$hors, " hors grille = ",
    sum(tab$nb_kebabs_776) + c776$hors, "\n", sep = "")
cat("866 kebabs : ", sum(tab$nb_kebabs_866), " dans un carreau habite + ", c866$hors, " hors grille = ",
    sum(tab$nb_kebabs_866) + c866$hors, "\n", sep = "")
cat("Carreaux avec au moins 1 kebab (776) :", sum(tab$nb_kebabs_776 > 0), "\n")
cat("Identique au comptage de l'etape 2 :", memes_comptes, "\n")
