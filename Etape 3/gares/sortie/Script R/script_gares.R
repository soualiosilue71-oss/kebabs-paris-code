# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3 : kebabs et gares
#   ajoute aux carreaux la distance a la grande gare la plus proche et a la gare la plus proche,
#   puis refait les correlations avec les variables socio-demographiques
#
# Regles fixees avant le calcul : ../md/fiche_regles_gares.md (15/11/2026)
# Entrees (lecture seule) :
#   ../../../jointure insee/donnee/jointure_kebabs_insee.csv
#   ../../../correlation/donnee/variables_correlation.csv
#   ../../../../Etape 1/donnee/donnee/gare/donnee traiter/gares_paris_propre.csv
# Sorties :
#   ../../donnee/jointure_avec_gares.csv           -> jointure + dist_grande_gare + dist_gare
#   ../../donnee/resultats_corr_gares.csv          -> les 6 correlations (+ partielles)
#   ../../donnee/tranches_gares.csv           -> lecture par tranches de distance
#   ../visualisation/figure_tranches_gares.png
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_gares.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
dossier <- normalizePath(file.path(ici, "..", ".."), winslash = "/")          # Etape 3/gares
etape3 <- file.path(dossier, "..")
t <- read.csv(file.path(etape3, "jointure insee", "donnee", "jointure_kebabs_insee.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
v <- read.csv(file.path(etape3, "correlation", "donnee", "variables_correlation.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
g <- read.csv(file.path(etape3, "..", "Etape 1", "donnee", "donnee", "gare", "donnee traiter", "gares_paris_propre.csv"),
              sep = ";", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, colClasses = c(codes_uic = "character"))
stopifnot(nrow(t) == 2170, identical(t$idcar_200m, v$idcar_200m), nrow(g) == 27, sum(g$grande_gare == 1) == 7)

# ---------------------------------------------------------------- projection EPSG:3035 (Lambert azimutale egale aire, GRS80)
laea <- function(lon, lat) {
  a <- 6378137; e2 <- 0.00669438002290; e <- sqrt(e2)
  rad <- pi / 180; phi0 <- 52 * rad; lam0 <- 10 * rad
  q <- function(p) (1 - e2) * (sin(p) / (1 - e2 * sin(p)^2) - log((1 - e * sin(p)) / (1 + e * sin(p))) / (2 * e))
  qp <- q(pi / 2); beta <- function(p) asin(q(p) / qp)
  Rq <- a * sqrt(qp / 2); b0 <- beta(phi0)
  D <- a * cos(phi0) / sqrt(1 - e2 * sin(phi0)^2) / (Rq * cos(b0))
  phi <- lat * rad; lam <- lon * rad; b <- beta(phi)
  B <- Rq * sqrt(2 / (1 + sin(b0) * sin(b) + cos(b0) * cos(b) * cos(lam - lam0)))
  cbind(x = 4321000 + B * D * cos(b) * sin(lam - lam0),
        y = 3210000 + (B / D) * (cos(b0) * sin(b) - sin(b0) * cos(b) * cos(lam - lam0)))
}
# controle : les centres des carreaux reprojetes depuis lon/lat doivent retomber sur x_3035 / y_3035
ctrl <- laea(t$lon, t$lat)
ecart <- max(abs(ctrl[, "x"] - t$x_3035), abs(ctrl[, "y"] - t$y_3035))
stopifnot(ecart < 2)

# ---------------------------------------------------------------- distances
pg <- laea(g$lon, g$lat)
plus_proche <- function(sel) apply(cbind(t$x_3035, t$y_3035), 1, function(c)
  min(sqrt((pg[sel, "x"] - c[1])^2 + (pg[sel, "y"] - c[2])^2)))
t$dist_grande_gare <- round(plus_proche(g$grande_gare == 1))
t$dist_gare <- round(plus_proche(rep(TRUE, nrow(g))))
write.table(t, file.path(dossier, "donnee", "jointure_avec_gares.csv"), sep = ";", dec = ".",
            row.names = FALSE, fileEncoding = "UTF-8", na = "")

# ---------------------------------------------------------------- correlations (6 tests, Holm)
v$dist_grande_gare <- t$dist_grande_gare
v$dist_gare <- t$dist_gare
VARS <- c(densite_population = "Densité de population", age_median = "Âge médian (approché)",
          taux_pauvrete = "Taux de pauvreté", taux_logement_social = "Taux de logement social",
          dist_grande_gare = "Distance à la grande gare", dist_gare = "Distance à la gare")
partielle <- function(a, b, z) {
  ea <- resid(lm(rank(a) ~ rank(z))); eb <- resid(lm(rank(b) ~ rank(z)))
  r <- cor(ea, eb); n <- length(a); tt <- r * sqrt((n - 3) / (1 - r^2))
  c(r, 2 * pt(-abs(tt), df = n - 3))
}
res <- do.call(rbind, lapply(names(VARS), function(k) {
  ok <- !is.na(v[[k]])
  s <- suppressWarnings(cor.test(v$densite_kebabs[ok], v[[k]][ok], method = "spearman", exact = FALSE))
  pa <- if (k == "densite_population") c(NA, NA) else partielle(v$densite_kebabs[ok], v[[k]][ok], v$densite_population[ok])
  data.frame(variable = k, carreaux = sum(ok), spearman = unname(s$estimate), p_spearman = s$p.value,
             spearman_partielle = pa[1], p_partielle = pa[2])
}))
res$p_spearman_holm <- p.adjust(res$p_spearman, "holm")
res$p_partielle_holm <- NA
res$p_partielle_holm[!is.na(res$p_partielle)] <- p.adjust(res$p_partielle[!is.na(res$p_partielle)], "holm")
write.table(res, file.path(dossier, "donnee", "resultats_corr_gares.csv"), sep = ";", dec = ".",
            row.names = FALSE, fileEncoding = "UTF-8", na = "")

# ---------------------------------------------------------------- lecture par tranches (fixees avant : 300 m, 800 m)
TR <- c("moins de 300 m", "300 à 800 m", "plus de 800 m")
tr <- factor(ifelse(t$dist_grande_gare < 300, TR[1], ifelse(t$dist_grande_gare <= 800, TR[2], TR[3])), levels = TR)
tab <- data.frame(tranche = TR, carreaux = as.vector(table(tr)),
                  kebabs = as.vector(tapply(t$nb_kebabs_776, tr, sum)),
                  habitants = as.vector(tapply(t$ind, tr, sum)))
tab$kebabs_par_km2 <- tab$kebabs / (tab$carreaux * 0.04)
tab$kebabs_pour_10000_hab <- 10000 * tab$kebabs / tab$habitants
tab$part_carreaux_avec_kebab <- as.vector(tapply(t$nb_kebabs_776 > 0, tr, mean))
write.table(tab, file.path(dossier, "donnee", "tranches_gares.csv"), sep = ";", dec = ".",
            row.names = FALSE, fileEncoding = "UTF-8", na = "")

virgule <- function(x, d = 1) gsub(".", ",", formatC(x, format = "f", digits = d), fixed = TRUE)
png(file.path(ici, "..", "visualisation", "figure_tranches_gares.png"), width = 1600, height = 1000, res = 200)
par(mar = c(5.5, 4.5, 3, 1), family = "sans")
bp <- barplot(tab$kebabs_par_km2, names.arg = paste0(TR, "\n(", tab$carreaux, " carreaux)"), col = "#3b528b",
              border = NA, ylim = c(0, max(tab$kebabs_par_km2) * 1.25), cex.names = 0.8, cex.axis = 0.8,
              ylab = "Kebabs par km²", cex.lab = 0.85, mgp = c(3, 1.5, 0))
text(bp, tab$kebabs_par_km2, virgule(tab$kebabs_par_km2), pos = 3, cex = 0.8)
title("Densité de kebabs selon la distance à la grande gare la plus proche", cex.main = 0.9)
mtext("Distance à vol d'oiseau depuis le centre du carreau de 200 m (7 grandes gares). Tranches fixées avant le calcul.\nSources : Insee Filosofi 2021, OSM, kebab-frites, SNCF.",
      side = 1, line = 4, cex = 0.55)
dev.off()

# les 6 correlations ensemble (barres : Spearman ; croix : partielle sans la densite de population)
png(file.path(ici, "..", "visualisation", "figure_correlations_gares.png"), width = 1600, height = 950, res = 200)
par(mar = c(6, 13, 3, 2), family = "sans")
couleur <- ifelse(res$p_spearman_holm < 0.05, ifelse(res$spearman > 0, "#21918c", "#d95f02"), "grey70")
bp <- barplot(rev(res$spearman), names.arg = rev(VARS[res$variable]), horiz = TRUE, las = 1, xlim = c(-0.4, 0.4),
              col = rev(couleur), border = NA, cex.names = 0.85, cex.axis = 0.8,
              xlab = "Corrélation de Spearman avec la densité de kebabs", cex.lab = 0.85)
abline(v = 0, col = "grey30")
points(rev(res$spearman_partielle), bp, pch = 4, cex = 0.9)
pa0 <- ifelse(is.na(res$spearman_partielle), res$spearman, res$spearman_partielle)
xlab_pos <- ifelse(res$spearman >= 0, pmax(res$spearman, pa0) + 0.01, pmin(res$spearman, pa0) - 0.01)
text(rev(xlab_pos), bp, virgule(rev(res$spearman), 2), pos = ifelse(rev(res$spearman) >= 0, 4, 2), cex = 0.8)
title("Kebabs, profil des habitants et gares (2 170 carreaux de 200 m)", cex.main = 0.9)
mtext("Barres : Spearman (gris = non significatif après correction de Holm sur 6 tests, 5 %) ; croix : même calcul sans l'effet de la densité de population.\nSources : Insee Filosofi 2021, OSM, kebab-frites, SNCF.",
      side = 1, line = 4.8, cex = 0.55)
dev.off()

# ---------------------------------------------------------------- affichage
cat("Controle projection : ecart max", round(ecart, 2), "m\n")
cat("dist_grande_gare : min", min(t$dist_grande_gare), "mediane", median(t$dist_grande_gare), "max", max(t$dist_grande_gare), "\n")
cat("dist_gare        : min", min(t$dist_gare), "mediane", median(t$dist_gare), "max", max(t$dist_gare), "\n")
print(data.frame(variable = res$variable, n = res$carreaux, spearman = round(res$spearman, 3),
                 p_holm = signif(res$p_spearman_holm, 3), partielle = round(res$spearman_partielle, 3),
                 p_partielle_holm = signif(res$p_partielle_holm, 3)))
print(cbind(tab[, 1:4], round(tab[, 5:7], 2)))
cat("Correlation entre les deux distances (Spearman) :", round(cor(t$dist_grande_gare, t$dist_gare, method = "spearman"), 2), "\n")
cat("Correlation dist_grande_gare / densite de population :", round(cor(t$dist_grande_gare, v$densite_population, method = "spearman"), 2), "\n")
