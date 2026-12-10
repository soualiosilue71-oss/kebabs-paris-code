# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3 : hypothese H5 - les kebabs proches d'une grande gare sont-ils moins bien notes ?
#
# Regles fixees avant le calcul : ../md/fiche_regles_notes_gares.md (21/11/2026)
# Entrees (lecture seule) :
#   ../../../../Etape 1/donnee/donnee fusionner/kebabs_fusion.csv
#   ../../../../Etape 1/donnee/donnee/gare/donnee traiter/gares_paris_propre.csv
#   ../../../gares/isochrones/donnee/donnee brute/isochrone_*.json (verification)
# Sorties :
#   ../../donnee/kebabs_notes_gares.csv     -> chaque kebab note : distance, tranche, zone a pied, note, avis
#   ../../donnee/resultats_notes_gares.csv  -> par tranche et par version : effectifs, note moyenne et mediane
#   ../../donnee/tests_notes_gares.csv      -> Spearman et Kruskal-Wallis (principal et verifications)
#   ../visualisation/figure_notes_gares.png
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_notes_gares.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
dossier <- file.path(ici, "..", "..")
etape3 <- file.path(dossier, "..")
etape1 <- file.path(etape3, "..", "Etape 1", "donnee")
k <- read.csv(file.path(etape1, "donnee fusionner", "kebabs_fusion.csv"), sep = ";", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
g <- read.csv(file.path(etape1, "donnee", "gare", "donnee traiter", "gares_paris_propre.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, colClasses = c(codes_uic = "character"))
g <- g[g$grande_gare == 1, ]
stopifnot(nrow(k) == 776, nrow(g) == 7)
MIN_AVIS <- 5
TR <- c("moins de 300 m", "300 à 800 m", "plus de 800 m")
ZO <- c("moins de 4 min", "4 à 10 min", "plus de 10 min")

# ---------------------------------------------------------------- distance a la grande gare la plus proche (EPSG:3035)
A <- 6378137; Fa <- 1 / 298.257222101; E2 <- 2 * Fa - Fa^2; E <- sqrt(E2)
PHI0 <- 52 * pi / 180; LAM0 <- 10 * pi / 180; FE <- 4321000; FN <- 3210000
q_ <- function(phi) { s <- sin(phi); (1 - E2) * (s / (1 - E2 * s^2) - (1 / (2 * E)) * log((1 - E * s) / (1 + E * s))) }
QP <- q_(pi / 2); BETA0 <- asin(q_(PHI0) / QP); RQ <- A * sqrt(QP / 2)
D <- A * (cos(PHI0) / sqrt(1 - E2 * sin(PHI0)^2)) / (RQ * cos(BETA0))
vers_3035 <- function(lon, lat) {
  beta <- asin(q_(lat * pi / 180) / QP); lam <- lon * pi / 180
  B <- RQ * sqrt(2 / (1 + sin(BETA0) * sin(beta) + cos(BETA0) * cos(beta) * cos(lam - LAM0)))
  cbind(x = FE + B * D * cos(beta) * sin(lam - LAM0), y = FN + (B / D) * (cos(BETA0) * sin(beta) - sin(BETA0) * cos(beta) * cos(lam - LAM0)))
}
n <- k[!is.na(k$note_kf) & k$precis == 1, ]
pk <- vers_3035(n$lon, n$lat); pg <- vers_3035(g$lon, g$lat)
dist <- sapply(seq_len(nrow(pg)), function(i) sqrt((pk[, "x"] - pg[i, "x"])^2 + (pk[, "y"] - pg[i, "y"])^2))
n$dist_grande_gare <- round(apply(dist, 1, min))
n$grande_gare <- g$nom[apply(dist, 1, which.min)]
n$tranche <- factor(ifelse(n$dist_grande_gare < 300, TR[1], ifelse(n$dist_grande_gare <= 800, TR[2], TR[3])), levels = TR)

# ---------------------------------------------------------------- zones a pied (isochrones IGN, verification)
dedans <- function(px, py, x, y) { m <- length(x); j <- c(m, seq_len(m - 1)); res <- logical(length(px))
  for (i in seq_len(m)) res <- xor(res, ((y[i] > py) != (y[j[i]] > py)) & (px < (x[j[i]] - x[i]) * (py - y[i]) / (y[j[i]] - y[i]) + x[i])); res }
fichiers <- list.files(file.path(etape3, "gares", "isochrones", "donnee", "donnee brute"), pattern = "^isochrone_.*\\.json$", full.names = TRUE)
stopifnot(length(fichiers) == 14)
dans_zone <- function(minutes) Reduce(`|`, lapply(fichiers[grepl(sprintf("_%02dmin", minutes), fichiers)], function(fi) {
  txt <- paste(readLines(fi, warn = FALSE), collapse = "")
  cc <- regmatches(txt, regexpr('"coordinates":\\[\\[\\[[^"]*\\]\\]\\]', txt))
  v <- as.numeric(regmatches(cc, gregexpr("-?[0-9]+\\.?[0-9]*", cc))[[1]])
  dedans(n$lon, n$lat, v[c(TRUE, FALSE)], v[c(FALSE, TRUE)])
}))
z4 <- dans_zone(4); z10 <- dans_zone(10)
n$zone_a_pied <- factor(ifelse(z4, ZO[1], ifelse(z10, ZO[2], ZO[3])), levels = ZO)

write.table(data.frame(id_fusion = n$id_fusion, nom = n$nom, lon = n$lon, lat = n$lat, note = n$note_kf, avis = n$nb_avis_kf,
                       grande_gare = n$grande_gare, dist_grande_gare = n$dist_grande_gare, tranche = n$tranche, zone_a_pied = n$zone_a_pied),
            file.path(dossier, "donnee", "kebabs_notes_gares.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8")

# ---------------------------------------------------------------- tableaux et tests
resume <- function(d, groupe, version) do.call(rbind, lapply(levels(d[[groupe]]), function(t) {
  s <- d[d[[groupe]] == t, ]
  data.frame(version = version, groupe = t, kebabs = nrow(s), note_moyenne = if (nrow(s)) mean(s$note_kf) else NA,
             note_mediane = if (nrow(s)) median(s$note_kf) else NA, avis_median = if (nrow(s)) median(s$nb_avis_kf) else NA)
}))
sp <- function(d) suppressWarnings(cor.test(d$dist_grande_gare, d$note_kf, method = "spearman", exact = FALSE))
kw <- function(d, groupe) kruskal.test(d$note_kf, d[[groupe]])
n5 <- n[n$nb_avis_kf >= MIN_AVIS, ]
res <- rbind(resume(n, "tranche", "principal : cercles, tous les avis"),
             resume(n, "zone_a_pied", "vérification 1 : zones à pied, tous les avis"),
             resume(n5, "tranche", sprintf("vérification 2 : cercles, au moins %d avis", MIN_AVIS)))
write.table(res, file.path(dossier, "donnee", "resultats_notes_gares.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8", na = "")

s1 <- sp(n); k1 <- kw(n, "tranche")
tests <- data.frame(
  version = c("principal", "principal", "vérification 1 (zones à pied)", sprintf("vérification 2 (au moins %d avis)", MIN_AVIS), sprintf("vérification 2 (au moins %d avis)", MIN_AVIS)),
  test = c("Spearman distance / note", "Kruskal-Wallis 3 tranches", "Kruskal-Wallis 3 zones", "Spearman distance / note", "Kruskal-Wallis 3 tranches"),
  kebabs = c(nrow(n), nrow(n), nrow(n), nrow(n5), nrow(n5)),
  statistique = c(unname(s1$estimate), unname(k1$statistic), unname(kw(n, "zone_a_pied")$statistic), unname(sp(n5)$estimate), unname(kw(n5, "tranche")$statistic)),
  p = c(s1$p.value, k1$p.value, kw(n, "zone_a_pied")$p.value, sp(n5)$p.value, kw(n5, "tranche")$p.value))
tests$p_holm <- NA
tests$p_holm[1:2] <- p.adjust(tests$p[1:2], "holm")      # famille principale : 2 tests
write.table(tests, file.path(dossier, "donnee", "tests_notes_gares.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8", na = "")

# ---------------------------------------------------------------- graphique : notes par tranche (boites) et moyennes
virgule <- function(x, d = 2) gsub(".", ",", formatC(x, format = "f", digits = d), fixed = TRUE)
png(file.path(ici, "..", "visualisation", "figure_notes_gares.png"), width = 1600, height = 1000, res = 200)
par(mar = c(6, 4.5, 3, 1), family = "sans")
eff <- table(n$tranche)
boxplot(note_kf ~ tranche, data = n, col = "#c6dbef", border = "#3b528b", ylim = c(0.8, 5.4), outline = TRUE, pch = 16, cex = 0.5,
        names = paste0(TR, "\n(", eff, " kebabs)"), xlab = "", ylab = "Note kebab-frites (sur 5)", cex.axis = 0.8, cex.lab = 0.85, mgp = c(3, 1.6, 0))
moy <- tapply(n$note_kf, n$tranche, mean)
points(seq_along(moy), moy, pch = 18, col = "#d95f02", cex = 1.6)
text(seq_along(moy), 5.3, paste("moyenne", virgule(moy)), cex = 0.75, col = "#d95f02")
title("Note des kebabs selon la distance à la grande gare la plus proche", cex.main = 0.9)
mtext(sprintf("Boîtes : notes (trait = médiane) ; losange : moyenne. Spearman distance / note = %s (p corrigé = %s). Kebabs notés et localisés précisément.\nSources : kebab-frites.com (notes), OpenStreetMap, SNCF.",
              virgule(s1$estimate), virgule(tests$p_holm[1])), side = 1, line = 4.5, cex = 0.55)
dev.off()

# ---------------------------------------------------------------- affichage
cat("Kebabs notes et precis :", nrow(n), "; dont au moins", MIN_AVIS, "avis :", nrow(n5), "\n")
print(cbind(res[1:3], round(res[4:6], 2)), row.names = FALSE)
print(cbind(tests[1:3], statistique = round(tests$statistique, 3), p = signif(tests$p, 3), p_holm = signif(tests$p_holm, 3)), row.names = FALSE)
