# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3 : verifications (robustesse) de l'etude de correlation
#   1. pire cas : 866 kebabs (les 90 fusions incertaines defaites)
#   2. carreaux plus grands : 400 m, 600 m et 1 km (regroupement des carreaux de 200 m)
#
# Entree (lecture seule) : ../../../jointure insee/donnee/jointure_kebabs_insee.csv
# Sorties :
#   ../../donnee/resultats_verifications.csv
#   ../visualisation/figure_verifications.png
#
# Regles fixees avant le calcul (plan du 15/11/2026) :
#   - memes variables, meme test (Spearman), correction de Holm (4 tests), seuil 5 %,
#     correlation partielle sans l'effet de la densite de population
#   - regroupement : on additionne kebabs, habitants, menages, menages pauvres, logements
#     sociaux et tranches d'age des carreaux de 200 m, puis on recalcule les variables ;
#     surface d'un grand carreau = nombre de carreaux habites x 0,04 km2 ;
#     un grand carreau est garde s'il compte au moins 20 habitants
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_verifications.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
dossier <- normalizePath(file.path(ici, "..", ".."), winslash = "/")
t <- read.csv(file.path(dossier, "..", "jointure insee", "donnee", "jointure_kebabs_insee.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
stopifnot(nrow(t) == 2170)

SURFACE <- 0.04
POP_MIN <- 20
TRANCHES <- c("ind_0_3", "ind_4_5", "ind_6_10", "ind_11_17", "ind_18_24", "ind_25_39",
              "ind_40_54", "ind_55_64", "ind_65_79", "ind_80p")
BORNES <- c(0, 4, 6, 11, 18, 25, 40, 55, 65, 80, 100)
VARS <- c(densite_population = "Densité de population", age_median = "Âge médian (approché)",
          taux_pauvrete = "Taux de pauvreté", taux_logement_social = "Taux de logement social")

age_median <- function(m) apply(m, 1, function(e) {
  tot <- sum(e); if (tot <= 0) return(NA)
  cum <- cumsum(e); i <- which(cum >= tot / 2)[1]
  avant <- if (i == 1) 0 else cum[i - 1]
  BORNES[i] + (tot / 2 - avant) / e[i] * (BORNES[i + 1] - BORNES[i])
})

# construit les variables a partir d'effectifs (carreaux de 200 m ou regroupes)
variables <- function(kebabs, n_car, ind, men, men_pauv, log_soc, ages) {
  data.frame(densite_kebabs = kebabs / (n_car * SURFACE),
             densite_population = ind / (n_car * SURFACE),
             age_median = age_median(ages),
             taux_pauvrete = ifelse(men > 0, men_pauv / men, NA),
             taux_logement_social = ifelse(men > 0, log_soc / men, NA))
}

regroupe <- function(taille) {
  cle <- paste(floor((t$x_3035 - 100) / taille), floor((t$y_3035 - 100) / taille))
  s <- function(v) as.vector(tapply(v, cle, sum))
  ages <- sapply(TRANCHES, function(k) s(t[[k]]))
  d <- variables(s(t$nb_kebabs_776), s(rep(1, nrow(t))), s(t$ind), s(t$men), s(t$men_pauv), s(t$log_soc), ages)
  d[s(t$ind) >= POP_MIN, ]
}

partielle <- function(a, b, z) {
  ea <- resid(lm(rank(a) ~ rank(z))); eb <- resid(lm(rank(b) ~ rank(z)))
  r <- cor(ea, eb); n <- length(a); tt <- r * sqrt((n - 3) / (1 - r^2))
  c(r, 2 * pt(-abs(tt), df = n - 3))
}

correlations <- function(d, version) {
  r <- do.call(rbind, lapply(names(VARS), function(k) {
    ok <- !is.na(d[[k]])
    s <- suppressWarnings(cor.test(d$densite_kebabs[ok], d[[k]][ok], method = "spearman", exact = FALSE))
    pa <- if (k == "densite_population") c(NA, NA) else partielle(d$densite_kebabs[ok], d[[k]][ok], d$densite_population[ok])
    data.frame(version = version, variable = k, carreaux = sum(ok), spearman = unname(s$estimate), p = s$p.value,
               partielle = pa[1], p_partielle = pa[2])
  }))
  r$p_holm <- p.adjust(r$p, "holm")
  r$p_partielle_holm <- NA
  r$p_partielle_holm[!is.na(r$p_partielle)] <- p.adjust(r$p_partielle[!is.na(r$p_partielle)], "holm")
  r
}

# ---------------------------------------------------------------- les 5 versions
ages200 <- as.matrix(t[, TRANCHES])
v776 <- variables(t$nb_kebabs_776, 1, t$ind, t$men, t$men_pauv, t$log_soc, ages200)
v866 <- variables(t$nb_kebabs_866, 1, t$ind, t$men, t$men_pauv, t$log_soc, ages200)
VERSIONS <- c("200 m (776 kebabs)", "200 m, pire cas (866 kebabs)", "400 m", "600 m", "1 km")
res <- rbind(correlations(v776, VERSIONS[1]), correlations(v866, VERSIONS[2]),
             correlations(regroupe(400), VERSIONS[3]), correlations(regroupe(600), VERSIONS[4]),
             correlations(regroupe(1000), VERSIONS[5]))
write.table(res, file.path(dossier, "donnee", "resultats_verifications.csv"), sep = ";", dec = ".",
            row.names = FALSE, fileEncoding = "UTF-8", na = "")

# ---------------------------------------------------------------- graphique
m <- sapply(VERSIONS, function(v) res$spearman[res$version == v])
rownames(m) <- VARS[res$variable[res$version == VERSIONS[1]]]
sig <- sapply(VERSIONS, function(v) res$p_holm[res$version == v] < 0.05)
png(file.path(ici, "..", "visualisation", "figure_verifications.png"), width = 1800, height = 1000, res = 200)
par(mar = c(5, 4.5, 3, 1), family = "sans", xpd = NA)
cols <- c("#440154", "#3b528b", "#21918c", "#5ec962", "#fde725")
bp <- barplot(t(m), beside = TRUE, col = cols, border = NA, ylim = c(-0.8, 0.8), cex.names = 0.8, cex.axis = 0.8,
              ylab = "Corrélation de Spearman avec la densité de kebabs", cex.lab = 0.8)
abline(h = 0, col = "grey30", xpd = FALSE)
if (any(!sig)) text(bp[!t(sig)], t(m)[!t(sig)] + sign(t(m)[!t(sig)]) * 0.05, "ns", cex = 0.6)
legend("topright", VERSIONS, fill = cols, border = NA, bty = "n", cex = 0.65, ncol = 2)
title("Les corrélations selon la version des données", cex.main = 0.9)
mtext("« ns » : non significatif après correction de Holm (5 %). Sources : Insee Filosofi 2021, OSM, kebab-frites.",
      side = 1, line = 3.5, cex = 0.6)
dev.off()

# ---------------------------------------------------------------- affichage
for (v in VERSIONS) {
  r <- res[res$version == v, ]
  cat(sprintf("%-30s n=%4d | ", v, max(r$carreaux)),
      paste(sprintf("%s %+.2f%s", substr(r$variable, 1, 12), r$spearman, ifelse(r$p_holm < 0.05, "*", " ")), collapse = " | "),
      "\n   partielles :", paste(sprintf("%+.2f%s", r$partielle[-1], ifelse(r$p_partielle_holm[-1] < 0.05, "*", " ")), collapse = " "), "\n")
}
