# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 4 : modele explicatif - le carreau de 200 m a-t-il au moins un kebab ?
#   regression logistique (modele principal) et foret aleatoire (second modele),
#   validation croisee decoupee par arrondissement (20 groupes), seuil 22 %,
#   verification avec le pire cas (866 kebabs)
#
# Regles fixees avant le calcul : ../md/fiche_regles_modele.md (19/11/2026)
# Entrees (lecture seule) :
#   ../../../../Etape 3/gares/donnee/jointure_avec_gares.csv
#   ../../../../Etape 1/donnee/donnee/arrondissements/donnee brute/arrondissements_brut.geojson
# Sorties :
#   ../../donnee/donnees_modele.csv            -> variables du modele et arrondissement de chaque carreau
#   ../../donnee/predictions_modele.csv        -> probabilites predites en validation croisee
#   ../../donnee/resultats_modele.csv          -> AUC, matrice de confusion, F1... de chaque modele
#   ../../donnee/coefficients_logistique.csv   -> rapports de chances (776 et 866 kebabs)
#   ../../donnee/importance_foret.csv          -> importance des variables (foret aleatoire)
#   ../visualisation/figure_rapports_chances.png
#   ../visualisation/figure_courbes_roc.png
#   ../visualisation/figure_importance_foret.png
# R de base + package randomForest. Lancer depuis ce dossier : Rscript script_modele.R

if (!requireNamespace("randomForest", quietly = TRUE))
  stop("Le package randomForest n'est pas installe : lancer install.packages(\"randomForest\") dans R.")
suppressMessages(library(randomForest))

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
dossier <- normalizePath(file.path(ici, "..", ".."), winslash = "/")            # Etape 4/modele
racine <- file.path(dossier, "..", "..")
t <- read.csv(file.path(racine, "Etape 3", "gares", "donnee", "jointure_avec_gares.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
stopifnot(nrow(t) == 2170, sum(t$nb_kebabs_776) == 774)

SEUIL <- 0.22
set.seed(2026)

# ---------------------------------------------------------------- 1. arrondissement de chaque carreau
# celui qui contient le centre du carreau ; sinon (carreau de bord) le plus proche du centre
geo <- paste(readLines(file.path(racine, "Etape 1", "donnee", "donnee", "arrondissements", "donnee brute",
                                 "arrondissements_brut.geojson"), encoding = "UTF-8", warn = FALSE), collapse = "")
morceaux <- strsplit(geo, '\\{"type":"Feature"')[[1]][-1]
stopifnot(length(morceaux) == 20)
polys <- lapply(morceaux, function(m) {
  coords <- regmatches(m, regexpr('"coordinates":\\[\\[\\[[^"]*\\]\\]\\]', m))
  n <- as.numeric(regmatches(coords, gregexpr("-?[0-9]+\\.?[0-9]*(e-?[0-9]+)?", coords))[[1]])
  list(num = as.integer(sub('.*"c_ar":"?([0-9]+).*', "\\1", m)), lon = n[c(TRUE, FALSE)], lat = n[c(FALSE, TRUE)])
})
stopifnot(setequal(sapply(polys, `[[`, "num"), 1:20))
dedans <- function(x, y, p) {                     # test du rayon (nombre de croisements impair = dedans)
  px <- p$lon; py <- p$lat; j <- c(length(px), seq_len(length(px) - 1))
  croise <- ((py > y) != (py[j] > y)) & (x < (px[j] - px) * (y - py) / (py[j] - py) + px)
  sum(croise) %% 2 == 1
}
arr_centre <- sapply(seq_len(nrow(t)), function(i) {
  ok <- which(sapply(polys, function(p) dedans(t$lon[i], t$lat[i], p)))
  if (length(ok) == 1) return(polys[[ok]]$num)
  d <- sapply(polys, function(p) min(((p$lon - t$lon[i]) * cos(t$lat[i] * pi / 180))^2 + (p$lat - t$lat[i])^2))
  polys[[which.min(d)]]$num
})
hors_paris <- sum(sapply(seq_len(nrow(t)), function(i) !any(sapply(polys, function(p) dedans(t$lon[i], t$lat[i], p)))))

# ---------------------------------------------------------------- 2. variables (comme a l'etape 3)
bornes <- c(0, 4, 6, 11, 18, 25, 40, 55, 65, 80, 100)
tranches <- c("ind_0_3", "ind_4_5", "ind_6_10", "ind_11_17", "ind_18_24", "ind_25_39",
              "ind_40_54", "ind_55_64", "ind_65_79", "ind_80p")
age_median <- apply(as.matrix(t[, tranches]), 1, function(e) {
  tot <- sum(e); if (tot <= 0) return(NA)
  cum <- cumsum(e); i <- which(cum >= tot / 2)[1]
  avant <- if (i == 1) 0 else cum[i - 1]
  bornes[i] + (tot / 2 - avant) / e[i] * (bornes[i + 1] - bornes[i])
})
d <- data.frame(idcar_200m = t$idcar_200m, arrondissement = arr_centre,
                kebab = as.integer(t$nb_kebabs_776 > 0), kebab_866 = as.integer(t$nb_kebabs_866 > 0),
                densite_population = t$ind / 0.04, age_median = age_median,
                taux_pauvrete = ifelse(t$men > 0, t$men_pauv / t$men, NA),
                taux_logement_social = ifelse(t$men > 0, t$log_soc / t$men, NA),
                dist_grande_gare = t$dist_grande_gare)
n_avant <- nrow(d)
d <- d[complete.cases(d), ]
retires <- n_avant - nrow(d)
write.table(d, file.path(dossier, "donnee", "donnees_modele.csv"), sep = ";", dec = ".", row.names = FALSE,
            fileEncoding = "UTF-8", na = "")

VARS <- c(log_densite_population = "Densité de population (log)", age_median = "Âge médian",
          taux_pauvrete = "Taux de pauvreté", taux_logement_social = "Taux de logement social",
          log_dist_grande_gare = "Distance à la grande gare (log)")
X <- data.frame(log_densite_population = log(d$densite_population), age_median = d$age_median,
                taux_pauvrete = d$taux_pauvrete, taux_logement_social = d$taux_logement_social,
                log_dist_grande_gare = log(d$dist_grande_gare))
X <- as.data.frame(scale(X))                       # centrees-reduites : un ecart-type = 1

# ---------------------------------------------------------------- 3. validation croisee par arrondissement
validation <- function(y, modele) {
  p <- rep(NA, length(y))
  for (a in 1:20) {
    test <- d$arrondissement == a
    p[test] <- modele(X[!test, ], y[!test], X[test, ])
  }
  p
}
logit <- function(xa, ya, xt) predict(glm(ya ~ ., data = cbind(xa, ya = ya), family = binomial), xt, type = "response")
foret <- function(xa, ya, xt) predict(randomForest(xa, factor(ya), ntree = 500), xt, type = "prob")[, "1"]

auc <- function(y, p) { r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
mesures <- function(nom, y, p) {
  pred <- as.integer(p > SEUIL)
  vp <- sum(pred == 1 & y == 1); fp <- sum(pred == 1 & y == 0); fn <- sum(pred == 0 & y == 1); vn <- sum(pred == 0 & y == 0)
  prec <- if (vp + fp > 0) vp / (vp + fp) else 0; sens <- vp / (vp + fn)
  data.frame(modele = nom, carreaux = length(y), auc = if (length(unique(p)) > 1) auc(y, p) else 0.5,
             vrais_positifs = vp, faux_positifs = fp, faux_negatifs = fn, vrais_negatifs = vn,
             bien_classes = (vp + vn) / length(y), sensibilite = sens, specificite = vn / (vn + fp),
             precision = prec, f1 = if (prec + sens > 0) 2 * prec * sens / (prec + sens) else 0)
}

p_logit <- validation(d$kebab, logit)
p_foret <- validation(d$kebab, foret)
p_logit_866 <- validation(d$kebab_866, logit)
res <- rbind(mesures("Naïf (toujours « pas de kebab »)", d$kebab, rep(0, nrow(d))),
             mesures("Régression logistique", d$kebab, p_logit),
             mesures("Forêt aléatoire", d$kebab, p_foret),
             mesures("Régression logistique, pire cas (866)", d$kebab_866, p_logit_866))
write.table(res, file.path(dossier, "donnee", "resultats_modele.csv"), sep = ";", dec = ".", row.names = FALSE,
            fileEncoding = "UTF-8")
write.table(data.frame(idcar_200m = d$idcar_200m, arrondissement = d$arrondissement, kebab = d$kebab,
                       p_logistique = round(p_logit, 4), p_foret = round(p_foret, 4), kebab_866 = d$kebab_866,
                       p_logistique_866 = round(p_logit_866, 4)),
            file.path(dossier, "donnee", "predictions_modele.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8")

# ---------------------------------------------------------------- 4. interpretation (modeles sur tous les carreaux)
coefs <- function(y, version) {
  m <- glm(y ~ ., data = cbind(X, y = y), family = binomial)
  s <- summary(m)$coefficients[-1, ]; ic <- confint.default(m)[-1, ]
  data.frame(version = version, variable = rownames(s), rapport_chances = exp(s[, 1]),
             ic95_bas = exp(ic[, 1]), ic95_haut = exp(ic[, 2]), p = s[, 4], row.names = NULL)
}
co <- rbind(coefs(d$kebab, "776 kebabs"), coefs(d$kebab_866, "pire cas (866 kebabs)"))
write.table(co, file.path(dossier, "donnee", "coefficients_logistique.csv"), sep = ";", dec = ".", row.names = FALSE,
            fileEncoding = "UTF-8")

set.seed(2026)
rf <- randomForest(X, factor(d$kebab), ntree = 500, importance = TRUE)
imp <- data.frame(variable = rownames(importance(rf)), baisse_precision = importance(rf)[, "MeanDecreaseAccuracy"],
                  baisse_gini = importance(rf)[, "MeanDecreaseGini"], row.names = NULL)
write.table(imp, file.path(dossier, "donnee", "importance_foret.csv"), sep = ";", dec = ".", row.names = FALSE,
            fileEncoding = "UTF-8")

# ---------------------------------------------------------------- 5. graphiques
virgule <- function(x, n = 2) gsub(".", ",", formatC(x, format = "f", digits = n), fixed = TRUE)
SOURCE <- "Sources : Insee Filosofi 2021, OSM, kebab-frites, SNCF."

c776 <- co[co$version == "776 kebabs", ]
png(file.path(ici, "..", "visualisation", "figure_rapports_chances.png"), width = 1600, height = 900, res = 200)
par(mar = c(5.5, 13, 3, 2), family = "sans")
o <- rev(seq_len(nrow(c776)))
plot(c776$rapport_chances[o], seq_along(o), log = "x", xlim = c(0.4, 6), ylim = c(0.7, length(o) + 0.5), pch = 19, yaxt = "n", ylab = "",
     xlab = "Rapport de chances pour un écart-type de plus (échelle log)", cex.lab = 0.8, cex.axis = 0.8,
     col = ifelse(c776$p[o] < 0.05, ifelse(c776$rapport_chances[o] > 1, "#21918c", "#d95f02"), "grey60"))
segments(c776$ic95_bas[o], seq_along(o), c776$ic95_haut[o], seq_along(o),
         col = ifelse(c776$p[o] < 0.05, ifelse(c776$rapport_chances[o] > 1, "#21918c", "#d95f02"), "grey60"), lwd = 2)
abline(v = 1, col = "grey30", lty = 2)
axis(2, at = seq_along(o), labels = VARS[c776$variable[o]], las = 1, cex.axis = 0.8, tick = FALSE)
text(c776$rapport_chances[o], seq_along(o), virgule(c776$rapport_chances[o]), pos = 3, cex = 0.7)
title("Régression logistique : chances qu'un carreau ait un kebab", cex.main = 0.9)
mtext(paste("Point : rapport de chances ; trait : intervalle de confiance à 95 % ; gris = non significatif (5 %). >1 : plus de chances.\n", SOURCE),
      side = 1, line = 4.3, cex = 0.55)
dev.off()

roc <- function(y, p) { s <- sort(unique(c(-Inf, p, Inf)), decreasing = TRUE)
  cbind(sapply(s, function(k) mean(p[y == 0] >= k)), sapply(s, function(k) mean(p[y == 1] >= k))) }
png(file.path(ici, "..", "visualisation", "figure_courbes_roc.png"), width = 1200, height = 1150, res = 200)
par(mar = c(6, 4.5, 3, 1), family = "sans", pty = "s")
r1 <- roc(d$kebab, p_logit); r2 <- roc(d$kebab, p_foret)
plot(r1, type = "l", lwd = 2, col = "#3b528b", xlab = "Taux de faux positifs (1 − spécificité)", ylab = "Taux de vrais positifs (sensibilité)",
     cex.lab = 0.8, cex.axis = 0.8, xlim = c(0, 1), ylim = c(0, 1))
lines(r2, lwd = 2, col = "#5ec962"); abline(0, 1, lty = 2, col = "grey50")
legend("bottomright", c(paste0("Régression logistique (AUC ", virgule(res$auc[2]), ")"),
                        paste0("Forêt aléatoire (AUC ", virgule(res$auc[3]), ")"), "Hasard (AUC 0,50)"),
       col = c("#3b528b", "#5ec962", "grey50"), lwd = c(2, 2, 1), lty = c(1, 1, 2), bty = "n", cex = 0.7)
title("Courbes ROC (validation croisée par arrondissement)", cex.main = 0.85)
mtext(SOURCE, side = 1, line = 4.5, cex = 0.55)
dev.off()

png(file.path(ici, "..", "visualisation", "figure_importance_foret.png"), width = 1600, height = 800, res = 200)
par(mar = c(5, 13, 3, 2), family = "sans")
o <- order(imp$baisse_precision)
bp <- barplot(imp$baisse_precision[o], names.arg = VARS[imp$variable[o]], horiz = TRUE, las = 1, col = "#5ec962", border = NA,
              cex.names = 0.8, cex.axis = 0.8, xlab = "Importance (baisse de précision si la variable est brouillée)", cex.lab = 0.8,
              xlim = c(0, max(imp$baisse_precision) * 1.15))
text(imp$baisse_precision[o], bp, virgule(imp$baisse_precision[o], 1), pos = 4, cex = 0.7)
title("Forêt aléatoire : importance des variables", cex.main = 0.9)
mtext(SOURCE, side = 1, line = 4, cex = 0.55)
dev.off()

# ---------------------------------------------------------------- 6. affichage
cat("Carreaux :", nrow(d), "(retires :", retires, ") ; part avec kebab :", round(mean(d$kebab), 3),
    "; centres hors de Paris (arrondissement le plus proche) :", hors_paris, "\n")
cat("Carreaux par arrondissement :", paste(names(table(d$arrondissement)), table(d$arrondissement), sep = ":", collapse = " "), "\n")
print(cbind(res[, 1:2], round(res[, 3:12], 3)), row.names = FALSE)
print(cbind(co[, 1:2], round(co[, 3:5], 3), p = signif(co$p, 3)), row.names = FALSE)
print(cbind(imp[1], round(imp[2:3], 1)), row.names = FALSE)
