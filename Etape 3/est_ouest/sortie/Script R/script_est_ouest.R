# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3 : hypothese H4 - fracture est-ouest et centre-peripherie
#
# Regles fixees avant le calcul : ../md/fiche_regles_est_ouest.md (21/11/2026). Base : 776 kebabs, pas de pire cas.
# Entrees (lecture seule) :
#   ../../../../Etape 4/modele/donnee/donnees_modele.csv     (variables des 2 170 carreaux)
#   ../../../gares/donnee/jointure_avec_gares.csv            (position et nombre de kebabs des carreaux)
# Sorties :
#   ../../donnee/carreaux_est_ouest.csv     -> position est-ouest, distance au centre, groupes de chaque carreau
#   ../../donnee/groupes_est_ouest.csv      -> par groupe (est / ouest, anneaux) : carreaux, kebabs, densite
#   ../../donnee/tests_est_ouest.csv        -> tests principaux (Holm), correlations partielles, modele logistique
#   ../visualisation/figure_est_ouest.png
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_est_ouest.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
dossier <- file.path(ici, "..", "..")
etape3 <- file.path(dossier, "..")
lire <- function(...) read.csv(file.path(...), sep = ";", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
d <- lire(etape3, "..", "Etape 4", "modele", "donnee", "donnees_modele.csv")
j <- lire(etape3, "gares", "donnee", "jointure_avec_gares.csv")
j <- j[match(d$idcar_200m, j$idcar_200m), ]
stopifnot(nrow(d) == 2170, !anyNA(j$x_3035), sum(j$nb_kebabs_776) == 774)

LON0 <- 2.348800; LAT0 <- 48.853406                      # point zero des routes de France (Notre-Dame)
ANNEAUX <- c("moins de 2 km", "2 à 4 km", "plus de 4 km")
COTES <- c("ouest", "est")

# ---------------------------------------------------------------- les deux mesures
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
p0 <- vers_3035(LON0, LAT0)
v <- data.frame(idcar_200m = d$idcar_200m, kebabs = j$nb_kebabs_776, densite_kebabs = j$nb_kebabs_776 / 0.04,
                est_km = (j$lon - LON0) * 111.32 * cos(LAT0 * pi / 180),
                dist_centre_km = sqrt((j$x_3035 - p0[1, "x"])^2 + (j$y_3035 - p0[1, "y"])^2) / 1000)
v$cote <- factor(ifelse(v$est_km > 0, "est", "ouest"), levels = COTES)
v$anneau <- factor(ifelse(v$dist_centre_km < 2, ANNEAUX[1], ifelse(v$dist_centre_km <= 4, ANNEAUX[2], ANNEAUX[3])), levels = ANNEAUX)
write.table(v, file.path(dossier, "donnee", "carreaux_est_ouest.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8")

# ---------------------------------------------------------------- groupes
grp <- function(g, nom) do.call(rbind, lapply(levels(v[[g]]), function(k) { s <- v[[g]] == k
  data.frame(decoupage = nom, groupe = k, carreaux = sum(s), kebabs = sum(v$kebabs[s]), kebabs_par_km2 = sum(v$kebabs[s]) / (sum(s) * 0.04),
             part_carreaux_avec_kebab = mean(v$kebabs[s] > 0), habitants = sum(j$ind[s])) }))
groupes <- rbind(grp("cote", "est-ouest"), grp("anneau", "centre-périphérie"))
groupes$kebabs_pour_10000_hab <- 10000 * groupes$kebabs / groupes$habitants
write.table(groupes, file.path(dossier, "donnee", "groupes_est_ouest.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8")

# ---------------------------------------------------------------- tests principaux (Holm sur 4 tests)
sp <- function(x) suppressWarnings(cor.test(x, v$densite_kebabs, method = "spearman", exact = FALSE))
s1 <- sp(v$est_km); s2 <- sp(v$dist_centre_km)
mw <- suppressWarnings(wilcox.test(densite_kebabs ~ cote, data = v, exact = FALSE))
kw <- kruskal.test(densite_kebabs ~ anneau, data = v)
partielle <- function(a, b, z) {
  ea <- resid(lm(rank(a) ~ rank(z))); eb <- resid(lm(rank(b) ~ rank(z)))
  r <- cor(ea, eb); n <- length(a); tt <- r * sqrt((n - 3) / (1 - r^2)); c(r, 2 * pt(-abs(tt), df = n - 3))
}
pa1 <- partielle(v$densite_kebabs, v$est_km, d$densite_population)
pa2 <- partielle(v$densite_kebabs, v$dist_centre_km, d$densite_population)

# ---------------------------------------------------------------- modele logistique de l'etape 4 + les deux mesures
X5 <- data.frame(log_densite_population = log(d$densite_population), age_median = d$age_median, taux_pauvrete = d$taux_pauvrete,
                 taux_logement_social = d$taux_logement_social, log_dist_grande_gare = log(d$dist_grande_gare))
X7 <- cbind(X5, est_km = v$est_km, dist_centre_km = v$dist_centre_km)
X5 <- as.data.frame(scale(X5)); X7 <- as.data.frame(scale(X7))
m5 <- glm(d$kebab ~ ., data = X5, family = binomial)
m7 <- glm(d$kebab ~ ., data = X7, family = binomial)
lr <- anova(m5, m7, test = "LRT")
co7 <- summary(m7)$coefficients; ic7 <- confint.default(m7)
or <- function(k) c(exp(co7[k, 1]), exp(ic7[k, ]), co7[k, 4])

tests <- data.frame(
  famille = c(rep("principal (Holm, 4 tests)", 4), rep("partielle (sans densité de population)", 2),
              "modèle : 5 + 2 variables (rapport de vraisemblance)", rep("modèle : rapport de chances (1 écart-type)", 2)),
  test = c("Spearman est-ouest / densité de kebabs", "Spearman distance au centre / densité de kebabs",
           "Mann-Whitney est contre ouest", "Kruskal-Wallis 3 anneaux",
           "Spearman partielle est-ouest", "Spearman partielle distance au centre",
           "ajout est-ouest + distance au centre", "est-ouest (vers l'est)", "distance au centre (vers la périphérie)"),
  valeur = c(unname(s1$estimate), unname(s2$estimate), unname(mw$statistic), unname(kw$statistic), pa1[1], pa2[1],
             lr$Deviance[2], or("est_km")[1], or("dist_centre_km")[1]),
  ic95_bas = c(rep(NA, 7), or("est_km")[2], or("dist_centre_km")[2]),
  ic95_haut = c(rep(NA, 7), or("est_km")[3], or("dist_centre_km")[3]),
  p = c(s1$p.value, s2$p.value, mw$p.value, kw$p.value, pa1[2], pa2[2], lr$`Pr(>Chi)`[2], or("est_km")[4], or("dist_centre_km")[4]))
tests$p_holm <- NA; tests$p_holm[1:4] <- p.adjust(tests$p[1:4], "holm")
write.table(tests, file.path(dossier, "donnee", "tests_est_ouest.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8", na = "")

# ---------------------------------------------------------------- graphique
virgule <- function(x, n = 1) gsub(".", ",", formatC(x, format = "f", digits = n), fixed = TRUE)
png(file.path(ici, "..", "visualisation", "figure_est_ouest.png"), width = 1800, height = 900, res = 200)
par(mfrow = c(1, 2), mar = c(5, 4.5, 3, 1), family = "sans", oma = c(1.5, 0, 0, 0))
for (dc in c("est-ouest", "centre-périphérie")) {
  g <- groupes[groupes$decoupage == dc, ]
  bp <- barplot(g$kebabs_par_km2, names.arg = paste0(g$groupe, "\n(", g$carreaux, " carreaux)"), col = "#3b528b", border = NA,
                ylim = c(0, max(groupes$kebabs_par_km2) * 1.25), ylab = "Kebabs par km²", cex.names = 0.75, cex.axis = 0.8, cex.lab = 0.85,
                mgp = c(3, 1.6, 0))
  text(bp, g$kebabs_par_km2, virgule(g$kebabs_par_km2), pos = 3, cex = 0.75)
  title(if (dc == "est-ouest") "Est et ouest de Paris" else "Distance au centre (Notre-Dame)", cex.main = 0.9)
}
mtext("Méridien et centre : point zéro des routes de France (Notre-Dame). 2 170 carreaux habités de 200 m (774 des 776 kebabs). Sources : Insee Filosofi 2021, OSM, kebab-frites.",
      side = 1, outer = TRUE, line = 0.3, cex = 0.55)
dev.off()

# ---------------------------------------------------------------- affichage
print(cbind(groupes[1:4], round(groupes[5:6], 3), round(groupes[8], 2)), row.names = FALSE)
print(cbind(tests[1:2], valeur = round(tests$valeur, 3), ic_bas = round(tests$ic95_bas, 3), ic_haut = round(tests$ic95_haut, 3),
            p = signif(tests$p, 3), p_holm = signif(tests$p_holm, 3)), row.names = FALSE)
cat("Correlation est-ouest / distance au centre :", round(cor(v$est_km, v$dist_centre_km, method = "spearman"), 2), "\n")
