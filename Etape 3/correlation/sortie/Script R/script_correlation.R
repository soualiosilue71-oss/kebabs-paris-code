# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3, tache 2 : etude de correlation entre la densite de kebabs et
#   la densite de population, l'age median, le taux de pauvrete et le taux de logement social
#
# Entree (lecture seule) : ../../../jointure insee/donnee/jointure_kebabs_insee.csv (2 170 carreaux de 200 m)
# Sorties :
#   ../../donnee/variables_correlation.csv     -> les 5 variables de chaque carreau
#   ../../donnee/resultats_correlation.csv     -> les correlations
#   ../visualisation/figure_correlations.png   -> les 4 correlations en barres
#   ../visualisation/figure_quintiles.png      -> densite de kebabs par groupe de chaque variable
#
# Methode (expliquee avant le calcul) :
#   - correlation de Spearman (rangs), et Pearson a titre de comparaison
#   - correction de Holm pour les 4 tests, seuil 5 %
#   - correlation partielle : meme calcul en retirant l'effet de la densite de population
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_correlation.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
dossier <- normalizePath(file.path(ici, "..", ".."), winslash = "/")          # Etape 3/correlation
jointure <- file.path(dossier, "..", "jointure insee", "donnee", "jointure_kebabs_insee.csv")

t <- read.csv(jointure, sep = ";", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
stopifnot(nrow(t) == 2170)

# ---------------------------------------------------------------- 1. les variables
SURFACE <- 0.04                                   # km2 d'un carreau de 200 m
v <- data.frame(idcar_200m = t$idcar_200m)
v$densite_kebabs <- t$nb_kebabs_776 / SURFACE
v$densite_population <- t$ind / SURFACE
v$taux_pauvrete <- ifelse(t$men > 0, t$men_pauv / t$men, NA)
v$taux_logement_social <- ifelse(t$men > 0, t$log_soc / t$men, NA)
# age median approche : age qui coupe les habitants du carreau en deux moities,
# par interpolation lineaire dans les tranches d'age de l'Insee (80 ans et plus borne a 100 ans)
bornes <- c(0, 4, 6, 11, 18, 25, 40, 55, 65, 80, 100)
tranches <- c("ind_0_3", "ind_4_5", "ind_6_10", "ind_11_17", "ind_18_24", "ind_25_39",
              "ind_40_54", "ind_55_64", "ind_65_79", "ind_80p")
v$age_median <- apply(as.matrix(t[, tranches]), 1, function(e) {
  tot <- sum(e); if (tot <= 0) return(NA)
  cum <- cumsum(e); i <- which(cum >= tot / 2)[1]
  avant <- if (i == 1) 0 else cum[i - 1]
  bornes[i] + (tot / 2 - avant) / e[i] * (bornes[i + 1] - bornes[i])
})
write.table(v, file.path(dossier, "donnee", "variables_correlation.csv"), sep = ";", dec = ".",
            row.names = FALSE, fileEncoding = "UTF-8", na = "")

# ---------------------------------------------------------------- 2. les correlations
VARS <- c(densite_population = "Densité de population", age_median = "Âge médian (approché)",
          taux_pauvrete = "Taux de pauvreté", taux_logement_social = "Taux de logement social")

partielle <- function(a, b, z) {          # Spearman partielle : correlation des residus des rangs
  ea <- resid(lm(rank(a) ~ rank(z))); eb <- resid(lm(rank(b) ~ rank(z)))
  r <- cor(ea, eb); n <- length(a); tt <- r * sqrt((n - 3) / (1 - r^2))
  c(r, 2 * pt(-abs(tt), df = n - 3))
}

res <- do.call(rbind, lapply(names(VARS), function(k) {
  ok <- !is.na(v[[k]])
  s <- suppressWarnings(cor.test(v$densite_kebabs[ok], v[[k]][ok], method = "spearman", exact = FALSE))
  p <- cor.test(v$densite_kebabs[ok], v[[k]][ok], method = "pearson")
  pa <- if (k == "densite_population") c(NA, NA) else partielle(v$densite_kebabs[ok], v[[k]][ok], v$densite_population[ok])
  data.frame(variable = k, carreaux = sum(ok), spearman = unname(s$estimate), p_spearman = s$p.value,
             pearson = unname(p$estimate), p_pearson = p$p.value, spearman_partielle = pa[1], p_partielle = pa[2])
}))
res$p_spearman_holm <- p.adjust(res$p_spearman, "holm")
res$p_partielle_holm <- NA
res$p_partielle_holm[!is.na(res$p_partielle)] <- p.adjust(res$p_partielle[!is.na(res$p_partielle)], "holm")
write.table(res, file.path(dossier, "donnee", "resultats_correlation.csv"), sep = ";", dec = ".",
            row.names = FALSE, fileEncoding = "UTF-8", na = "")

# ---------------------------------------------------------------- 3. graphiques
virgule <- function(x, d = 2) gsub(".", ",", formatC(x, format = "f", digits = d), fixed = TRUE)

png(file.path(ici, "..", "visualisation", "figure_correlations.png"), width = 1600, height = 850, res = 200)
par(mar = c(6, 12, 3, 2), family = "sans")
couleur <- ifelse(res$p_spearman_holm < 0.05, ifelse(res$spearman > 0, "#21918c", "#d95f02"), "grey70")
bp <- barplot(rev(res$spearman), names.arg = rev(VARS[res$variable]), horiz = TRUE, las = 1, xlim = c(-0.4, 0.4),
              col = rev(couleur), border = NA, cex.names = 0.85, cex.axis = 0.8,
              xlab = "Corrélation de Spearman avec la densité de kebabs", cex.lab = 0.85)
abline(v = 0, col = "grey30")
points(rev(res$pearson), bp, pch = 4, cex = 0.9)
text(rev(res$spearman), bp, virgule(rev(res$spearman)), pos = ifelse(rev(res$spearman) >= 0, 4, 2), cex = 0.8)
title("Densité de kebabs et profil des habitants (2 170 carreaux de 200 m)", cex.main = 0.9)
mtext("Barres : Spearman (gris = non significatif après correction de Holm, 5 %) ; croix : Pearson. Sources : Insee Filosofi 2021, OSM, kebab-frites.",
      side = 1, line = 4.5, cex = 0.55)
dev.off()

# densite moyenne de kebabs par groupe (quintile) de chaque variable : forme du lien
# 5 groupes de meme effectif d'apres le classement des carreaux (les egalites, nombreuses pour le
# logement social a 0, sont departagees par l'ordre du fichier)
groupes <- function(x) factor(ceiling(5 * rank(x, ties.method = "first") / length(x)), levels = 1:5)
png(file.path(ici, "..", "visualisation", "figure_quintiles.png"), width = 1800, height = 1200, res = 200)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1), family = "sans")
for (k in names(VARS)) {
  x <- v[[k]]; ok <- !is.na(x)
  g <- groupes(x[ok])
  m <- tapply(v$densite_kebabs[ok], g, mean)
  bp <- barplot(m, col = "#3b528b", border = NA, ylim = c(0, max(m) * 1.25), cex.names = 0.85, cex.axis = 0.8,
                xlab = "Groupe de carreaux (1 = valeurs les plus basses, 5 = les plus hautes)", ylab = "Kebabs par km²",
                cex.lab = 0.75)
  text(bp, m, virgule(m, 1), pos = 3, cex = 0.75)
  title(VARS[k], cex.main = 0.9)
}
dev.off()

# ---------------------------------------------------------------- 4. affichage
cat("Variables : ", nrow(v), " carreaux ; age median approche manquant : ", sum(is.na(v$age_median)),
    " ; taux manquants (0 menage) : ", sum(is.na(v$taux_pauvrete)), "\n", sep = "")
print(data.frame(variable = res$variable, n = res$carreaux, spearman = round(res$spearman, 3),
                 p_holm = signif(res$p_spearman_holm, 3), pearson = round(res$pearson, 3),
                 partielle = round(res$spearman_partielle, 3), p_partielle_holm = signif(res$p_partielle_holm, 3)))
for (k in names(VARS)) {
  x <- v[[k]]; ok <- !is.na(x)
  g <- groupes(x[ok])
  cat(k, ": kebabs/km2 par groupe 1 a 5 =", round(tapply(v$densite_kebabs[ok], g, mean), 1), "\n")
}
