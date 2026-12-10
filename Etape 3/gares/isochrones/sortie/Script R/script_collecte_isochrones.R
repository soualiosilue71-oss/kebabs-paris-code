# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3 : collecte des isochrones a pied (4 et 10 minutes) autour des 7 grandes gares
#
# Source : Geoplateforme de l'IGN, service de calcul d'isochrones (gratuit, sans cle)
#   https://data.geopf.fr/navigation/isochrone  - ressource bdtopo-valhalla, profil pieton, depart de la gare
# Regles : ../md/fiche_regles_isochrones.md (21/11/2026)
# Entree (lecture seule) : ../../../../../Etape 1/donnee/donnee/gare/donnee traiter/gares_paris_propre.csv
# Sorties : ../../donnee/donnee brute/isochrone_<code UIC>_<minutes>min.json (reponses brutes, non modifiees)
#           ../../donnee/donnee brute/source.txt (adresse des requetes et date)
# Seules les coordonnees publiques des gares sont envoyees. Une pause d'une seconde separe deux requetes.
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_collecte_isochrones.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
brut <- file.path(ici, "..", "..", "donnee", "donnee brute")
racine <- file.path(ici, "..", "..", "..", "..", "..")
g <- read.csv(file.path(racine, "Etape 1", "donnee", "donnee", "gare", "donnee traiter", "gares_paris_propre.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, colClasses = c(codes_uic = "character"))
g <- g[g$grande_gare == 1, ]
stopifnot(nrow(g) == 7)

MINUTES <- c(4, 10)
URL <- "https://data.geopf.fr/navigation/isochrone?resource=bdtopo-valhalla&point=%.6f,%.6f&costType=time&costValue=%d&profile=pedestrian&direction=departure&timeUnit=second&geometryFormat=geojson"
code <- sub(";.*", "", g$codes_uic)                 # premier code UIC de la gare
journal <- character(0)
for (i in seq_len(nrow(g))) for (m in MINUTES) {
  adresse <- sprintf(URL, g$lon[i], g$lat[i], m * 60)
  fichier <- file.path(brut, sprintf("isochrone_%s_%02dmin.json", code[i], m))
  download.file(adresse, fichier, quiet = TRUE, mode = "wb")
  taille <- file.size(fichier)
  stopifnot(taille > 200, grepl('"geometry"', paste(readLines(fichier, warn = FALSE), collapse = "")))
  journal <- c(journal, sprintf("%s | %s | %d min | %d octets | %s", basename(fichier), g$nom[i], m, taille, adresse))
  cat(basename(fichier), ":", g$nom[i], m, "min,", taille, "octets\n")
  Sys.sleep(1)
}
writeLines(c("Isochrones a pied autour des 7 grandes gares de Paris",
             "Source : Geoplateforme de l'IGN, service de calcul d'isochrones (https://data.geopf.fr/navigation/isochrone),",
             "ressource bdtopo-valhalla (reseau BD TOPO), profil pedestrian, direction departure. Licence Ouverte Etalab 2.0.",
             paste("Telechargement :", format(Sys.time(), "%d/%m/%Y %H:%M")), "", journal),
           file.path(brut, "source.txt"), useBytes = TRUE)
