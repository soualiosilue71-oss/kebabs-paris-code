# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3 : isochrones a pied (4 et 10 minutes) autour des 7 grandes gares - comptages et carte
#
# Regles fixees avant le calcul : ../md/fiche_regles_isochrones.md (21/11/2026)
# Entrees (lecture seule) :
#   ../../donnee/donnee brute/isochrone_*.json (script_collecte_isochrones.R, service IGN)
#   ../../../../../Etape 1/donnee/donnee/gare/donnee traiter/gares_paris_propre.csv
#   ../../../../../Etape 1/donnee/donnee fusionner/kebabs_fusion.csv
#   ../../../../../Etape 1/donnee/donnee/arrondissements/donnee brute/arrondissements_brut.geojson
#   ../../../../../Etape 1/donnee/donnee/arrondissements/donnee traiter/arrondissements_paris_propre.csv (surface de Paris)
# Sorties :
#   ../../donnee/isochrones_par_gare.csv   -> par gare et par temps : surface, kebabs, densite
#   ../../donnee/zones_gares.csv           -> zones reunies : isochrones (4 / 10 min) et cercles (300 / 800 m)
#   ../visualisation/carte_isochrones.html -> carte interactive (double-clic, Internet pour le fond)
#   ../visualisation/figure_isochrones.png -> densite de kebabs par zone, isochrones et cercles
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_isochrones.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
dossier <- file.path(ici, "..", "..")
racine <- file.path(dossier, "..", "..", "..")
etape1 <- file.path(racine, "Etape 1", "donnee")
lire <- function(chemin) read.csv(chemin, sep = ";", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, colClasses = c(codes_uic = "character"))
g <- lire(file.path(etape1, "donnee", "gare", "donnee traiter", "gares_paris_propre.csv"))
g <- g[g$grande_gare == 1, ]
k <- read.csv(file.path(etape1, "donnee fusionner", "kebabs_fusion.csv"), sep = ";", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
arr <- read.csv(file.path(etape1, "donnee", "arrondissements", "donnee traiter", "arrondissements_paris_propre.csv"), sep = ";",
                fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
contours <- paste(readLines(file.path(etape1, "donnee", "arrondissements", "donnee brute", "arrondissements_brut.geojson"),
                            encoding = "UTF-8", warn = FALSE), collapse = "")
stopifnot(nrow(g) == 7, nrow(k) == 776)
SURFACE_PARIS <- sum(arr$surface_km2)
MINUTES <- c(4, 10)
code <- sub(";.*", "", g$codes_uic)

# ---------------------------------------------------------------- projection EPSG:3035 (pour les distances et surfaces)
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
dedans <- function(px, py, x, y) {                 # test du rayon, vectorise sur les points (px, py)
  n <- length(x); j <- c(n, seq_len(n - 1)); res <- logical(length(px))
  for (i in seq_len(n)) {
    croise <- ((y[i] > py) != (y[j[i]] > py)) & (px < (x[j[i]] - x[i]) * (py - y[i]) / (y[j[i]] - y[i]) + x[i])
    res <- xor(res, croise)
  }
  res
}
surface <- function(x, y) { j <- c(2:length(x), 1); abs(sum(x * y[j] - x[j] * y)) / 2 / 1e6 }   # km2

# ---------------------------------------------------------------- lecture des isochrones (reponses brutes de l'IGN)
iso <- list()
for (i in seq_len(nrow(g))) for (m in MINUTES) {
  txt <- paste(readLines(file.path(dossier, "donnee", "donnee brute", sprintf("isochrone_%s_%02dmin.json", code[i], m)), warn = FALSE), collapse = "")
  stopifnot(grepl('"type":"Polygon"', txt), grepl(sprintf('"costValue":%d', m * 60), txt))
  geom <- regmatches(txt, regexpr('"coordinates":\\[\\[\\[[^"]*\\]\\]\\]', txt))
  stopifnot(length(gregexpr("\\]\\],\\[\\[", geom)[[1]]) == 1 && gregexpr("\\]\\],\\[\\[", geom)[[1]][1] == -1)   # un seul anneau
  n <- as.numeric(regmatches(geom, gregexpr("-?[0-9]+\\.?[0-9]*", geom))[[1]])
  lon <- n[c(TRUE, FALSE)]; lat <- n[c(FALSE, TRUE)]; p <- vers_3035(lon, lat)
  version <- sub('.*"resourceVersion":"([^"]+)".*', "\\1", txt)
  iso[[length(iso) + 1]] <- list(gare = i, minutes = m, lon = lon, lat = lat, x = p[, "x"], y = p[, "y"], version = version)
}

pk <- vers_3035(k$lon, k$lat)
pg <- vers_3035(g$lon, g$lat)
# portee : distance a vol d'oiseau entre la gare et le point le plus eloigne de sa zone (indication de la vitesse)
par_gare <- do.call(rbind, lapply(iso, function(z) {
  dans <- dedans(pk[, "x"], pk[, "y"], z$x, z$y); s <- surface(z$x, z$y)
  data.frame(gare = g$nom[z$gare], minutes = z$minutes, surface_km2 = s, kebabs = sum(dans), kebabs_par_km2 = sum(dans) / s,
             portee_max_m = max(sqrt((z$x - pg[z$gare, "x"])^2 + (z$y - pg[z$gare, "y"])^2)))
}))
write.table(par_gare, file.path(dossier, "donnee", "isochrones_par_gare.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8")

# ---------------------------------------------------------------- zones reunies (un kebab proche de deux gares compte une fois)
dans_iso <- function(px, py, m) Reduce(`|`, lapply(Filter(function(z) z$minutes == m, iso), function(z) dedans(px, py, z$x, z$y)))
d_gare <- function(px, py) apply(sapply(seq_len(nrow(pg)), function(i) sqrt((px - pg[i, "x"])^2 + (py - pg[i, "y"])^2)), 1, min)
# grille de 10 m couvrant toutes les zones (isochrones de 10 min et cercles de 800 m)
xs <- range(c(unlist(lapply(iso, `[[`, "x")), pg[, "x"] - 800, pg[, "x"] + 800))
ys <- range(c(unlist(lapply(iso, `[[`, "y")), pg[, "y"] - 800, pg[, "y"] + 800))
grille <- expand.grid(x = seq(xs[1], xs[2], by = 10) + 5, y = seq(ys[1], ys[2], by = 10) + 5)
g4 <- dans_iso(grille$x, grille$y, 4); g10 <- dans_iso(grille$x, grille$y, 10)
dg <- d_gare(grille$x, grille$y)
k4 <- dans_iso(pk[, "x"], pk[, "y"], 4); k10 <- dans_iso(pk[, "x"], pk[, "y"], 10)
dk <- d_gare(pk[, "x"], pk[, "y"])
CASE <- 1e-4                                        # km2 d'une case de 10 m
zone <- function(methode, nom, n, s) data.frame(methode = methode, zone = nom, kebabs = n, surface_km2 = s, kebabs_par_km2 = n / s)
zones <- rbind(
  zone("Isochrones (à pied, rues)", "moins de 4 min", sum(k4), sum(g4) * CASE),
  zone("Isochrones (à pied, rues)", "4 à 10 min", sum(k10 & !k4), sum(g10 & !g4) * CASE),
  zone("Isochrones (à pied, rues)", "plus de 10 min", sum(!k10), SURFACE_PARIS - sum(g10) * CASE),
  zone("Cercles (vol d'oiseau)", "moins de 300 m", sum(dk < 300), sum(dg < 300) * CASE),
  zone("Cercles (vol d'oiseau)", "300 à 800 m", sum(dk >= 300 & dk <= 800), sum(dg >= 300 & dg <= 800) * CASE),
  zone("Cercles (vol d'oiseau)", "plus de 800 m", sum(dk > 800), SURFACE_PARIS - sum(dg <= 800) * CASE))
write.table(zones, file.path(dossier, "donnee", "zones_gares.csv"), sep = ";", dec = ".", row.names = FALSE, fileEncoding = "UTF-8")

# controle : les zones de 10 min restent dans Paris (sommets testes contre les contours des arrondissements)
morceaux <- strsplit(contours, '\\{"type":"Feature"')[[1]][-1]
polys <- lapply(morceaux, function(m) { cc <- regmatches(m, regexpr('"coordinates":\\[\\[\\[[^"]*\\]\\]\\]', m))
  n <- as.numeric(regmatches(cc, gregexpr("-?[0-9]+\\.?[0-9]*(e-?[0-9]+)?", cc))[[1]]); list(lon = n[c(TRUE, FALSE)], lat = n[c(FALSE, TRUE)]) })
sommets <- do.call(rbind, lapply(Filter(function(z) z$minutes == 10, iso), function(z) cbind(z$lon, z$lat)))
hors_paris <- sum(!Reduce(`|`, lapply(polys, function(p) dedans(sommets[, 1], sommets[, 2], p$lon, p$lat))))

# ---------------------------------------------------------------- graphique : densite par zone, isochrones et cercles
virgule <- function(x, n = 1) gsub(".", ",", formatC(x, format = "f", digits = n), fixed = TRUE)
png(file.path(ici, "..", "visualisation", "figure_isochrones.png"), width = 1600, height = 950, res = 200)
par(mar = c(6, 4.5, 3, 1), family = "sans")
mat <- rbind(zones$kebabs_par_km2[1:3], zones$kebabs_par_km2[4:6])
bp <- barplot(mat, beside = TRUE, col = c("#3b528b", "#a6bddb"), border = NA, ylim = c(0, max(mat) * 1.25),
              names.arg = c("tout près\n(< 4 min / < 300 m)", "quartier de la gare\n(4-10 min / 300-800 m)", "reste de Paris\n(> 10 min / > 800 m)"),
              cex.names = 0.75, cex.axis = 0.8, ylab = "Kebabs par km²", cex.lab = 0.85, mgp = c(3, 1.6, 0))
text(bp, mat, virgule(mat), pos = 3, cex = 0.7)
legend("topright", c("Isochrones à pied (en suivant les rues)", "Cercles à vol d'oiseau"), fill = c("#3b528b", "#a6bddb"), border = NA, bty = "n", cex = 0.7)
title("Densité de kebabs autour des 7 grandes gares", cex.main = 0.9)
mtext("Isochrones : Géoplateforme IGN (BD TOPO, piéton). Kebabs : OpenStreetMap, kebab-frites.com. Gares : SNCF.", side = 1, line = 4.5, cex = 0.55)
dev.off()

# ---------------------------------------------------------------- carte interactive
js_txt <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
iso_js <- paste(vapply(iso, function(z) {
  r <- par_gare[par_gare$gare == g$nom[z$gare] & par_gare$minutes == z$minutes, ]
  sprintf("{g:%s,m:%d,n:%d,s:%.2f,c:[%s]}", js_txt(sub("^Paris ", "", g$nom[z$gare])), z$minutes, r$kebabs, r$surface_km2,
          paste(sprintf("[%.6f,%.6f]", z$lat, z$lon), collapse = ","))
}, ""), collapse = ",")
gares_js <- paste(sprintf("[%.6f,%.6f,%s]", g$lat, g$lon, js_txt(sub("^Paris ", "", g$nom))), collapse = ",")
kebabs_js <- paste(sprintf("[%.6f,%.6f,%s]", k$lat, k$lon, js_txt(ifelse(k$nom == "", "(sans nom)", gsub("\\\\", "", k$nom)))), collapse = ",")
z <- zones
legende_chiffres <- sprintf("À moins de 4 min : <b>%d kebabs</b> (%s par km²)<br>De 4 à 10 min : <b>%d kebabs</b> (%s par km²)<br>Reste de Paris : %s par km²",
                            z$kebabs[1], virgule(z$kebabs_par_km2[1]), z$kebabs[2], virgule(z$kebabs_par_km2[2]), virgule(z$kebabs_par_km2[3]))

page <- r"---(<!doctype html>
<html lang="fr">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Isochrones des grandes gares</title>
<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css">
<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
<style>
  html, body { margin: 0; height: 100%; font-family: Arial, sans-serif; }
  #carte { position: absolute; top: 0; bottom: 0; left: 0; right: 0; }
  .panneau { background: #fff; padding: 10px 12px; border-radius: 6px; box-shadow: 0 1px 5px rgba(0,0,0,.3); font-size: 13px; max-width: 290px; }
  .panneau h1 { font-size: 15px; margin: 0 0 6px; }
  .ligne { margin: 4px 0; display: flex; align-items: center; }
  .carre { display: inline-block; width: 14px; height: 14px; border-radius: 3px; margin-right: 8px; flex: none; }
  .chiffres { background: #f0f2f6; border-radius: 5px; padding: 6px 8px; margin-top: 6px; line-height: 1.5; }
  .source { color: #555; font-size: 10px; margin-top: 6px; }
  .bouton { cursor: pointer; font-weight: bold; font-size: 13px; user-select: none; }
  .panneau.replie { padding: 6px 10px; }
  .panneau.replie #contenu { display: none; }
  .nomgare { background: none; border: none; font-weight: bold; font-size: 11px; color: #b2182b; white-space: nowrap; text-shadow: 0 0 3px #fff, 0 0 3px #fff, 0 0 3px #fff; }
</style>
</head>
<body>
<div id="carte"></div>
<script>
const ISO = [__ISO__];           // {g: gare, m: minutes, n: kebabs, s: surface km2, c: contour}
const GARES = [__GARES__];
const KEBABS = [__KEBABS__];
const CONTOURS = __CONTOURS__;

const carte = L.map("carte").setView([48.862, 2.352], 13);
L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM&FORMAT=image/png&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", {
  maxZoom: 19, opacity: 0.6,
  attribution: "Fond : Plan IGN | Isochrones : Géoplateforme IGN (BD TOPO) | Gares : SNCF | Kebabs : OpenStreetMap (ODbL), kebab-frites.com | Contours : Ville de Paris (ODbL)"
}).addTo(carte);
L.geoJSON(CONTOURS, { style: { weight: 1.2, color: "#555", fill: false }, interactive: false }).addTo(carte);

const zones = L.layerGroup().addTo(carte);
[10, 4].forEach(m => ISO.filter(z => z.m === m).forEach(z => {
  L.polygon(z.c, { weight: m === 4 ? 2 : 1.5, color: m === 4 ? "#08519c" : "#3182bd", fillColor: m === 4 ? "#08519c" : "#6baed6",
                   fillOpacity: m === 4 ? 0.35 : 0.2 })
   .bindPopup("<b>" + z.g + "</b><br>À moins de " + m + " min à pied : <b>" + z.n + " kebabs</b><br>Surface : " +
              z.s.toLocaleString("fr-FR") + " km² (" + (z.n / z.s).toLocaleString("fr-FR", { maximumFractionDigits: 1 }) + " kebabs par km²)")
   .addTo(zones);
}));
const cercles = L.layerGroup();
GARES.forEach(g => {
  L.circle([g[0], g[1]], { radius: 800, weight: 1.5, color: "#b2182b", dashArray: "5 5", fill: false, interactive: false }).addTo(cercles);
  L.circle([g[0], g[1]], { radius: 300, weight: 1.5, color: "#b2182b", dashArray: "5 5", fill: false, interactive: false }).addTo(cercles);
});
const kebabs = L.layerGroup(KEBABS.map(p => L.circleMarker([p[0], p[1]], { radius: 3, weight: 0.5, color: "#fff", fillColor: "#222", fillOpacity: 0.85 }).bindPopup(p[2]))).addTo(carte);
const gares = L.layerGroup().addTo(carte);
GARES.forEach(g => {
  L.circleMarker([g[0], g[1]], { radius: 7, weight: 2, color: "#fff", fillColor: "#b2182b", fillOpacity: 1 }).bindPopup("<b>" + g[2] + "</b>").addTo(gares);
  L.marker([g[0], g[1]], { interactive: false, icon: L.divIcon({ className: "nomgare", html: g[2], iconSize: [0, 0], iconAnchor: [-10, 6] }) }).addTo(gares);
});
L.control.layers(null, { "Zones de marche (4 et 10 min)": zones, "Kebabs": kebabs, "Cercles 300 m et 800 m (vol d'oiseau)": cercles },
                 { position: "topleft", collapsed: false }).addTo(carte);

const panneau = L.control({ position: "topright" });
panneau.onAdd = function () {
  const d = L.DomUtil.create("div", "panneau replie");
  d.innerHTML = "<div class='bouton' id='bouton'>&#9776; Légende</div><div id='contenu'>" +
    "<h1>À pied depuis les grandes gares</h1>" +
    "<div class='ligne'><span class='carre' style='background:rgba(8,81,156,.55);border:2px solid #08519c'></span>moins de 4 minutes à pied</div>" +
    "<div class='ligne'><span class='carre' style='background:rgba(107,174,214,.35);border:1px solid #3182bd'></span>moins de 10 minutes à pied</div>" +
    "<div class='ligne'><span class='carre' style='border:1.5px dashed #b2182b'></span>cercles de 300 m et 800 m (à afficher)</div>" +
    "<div class='ligne'><span class='carre' style='background:#222;border-radius:50%;width:8px;height:8px;margin:0 11px 0 3px'></span>un kebab (776)</div>" +
    "<div class='chiffres'>__CHIFFRES__</div>" +
    "<div class='source'>Zones calculées en suivant les rues (réseau piéton BD TOPO de l'IGN), depuis le point de chaque gare. " +
    "Cliquez sur une zone pour ses chiffres. Le métro n'est pas représenté. Carte produite le __DATE__.</div></div>";
  return d;
};
panneau.addTo(carte);
document.getElementById("bouton").addEventListener("click", () => {
  const p = document.querySelector(".panneau");
  p.classList.toggle("replie");
  document.getElementById("bouton").innerHTML = p.classList.contains("replie") ? "&#9776; Légende" : "&#10005; Replier la légende";
});
</script>
</body>
</html>
)---"
remplace <- function(s, cle, valeur) paste(strsplit(s, cle, fixed = TRUE)[[1]], collapse = valeur)
page <- remplace(page, "__ISO__", iso_js)
page <- remplace(page, "__GARES__", gares_js)
page <- remplace(page, "__KEBABS__", kebabs_js)
page <- remplace(page, "__CHIFFRES__", legende_chiffres)
page <- remplace(page, "__DATE__", format(Sys.Date(), "%d/%m/%Y"))
page <- sub("__CONTOURS__", contours, page, fixed = TRUE)
sortie <- file.path(ici, "..", "visualisation", "carte_isochrones.html")
con <- file(sortie, "w", encoding = "UTF-8"); writeLines(page, con); close(con)

# ---------------------------------------------------------------- affichage
cat("Version du reseau IGN :", unique(sapply(iso, `[[`, "version")), "; sommets des zones de 10 min hors de Paris :", hors_paris, "\n")
print(cbind(par_gare[1:2], round(par_gare[3], 3), par_gare[4], round(par_gare[5:6], 1)), row.names = FALSE)
print(cbind(zones[1:3], round(zones[4:5], 2)), row.names = FALSE)
cat("Vitesse indicative (portee max a 10 min) :", round(max(par_gare$portee_max_m[par_gare$minutes == 10]) / 10 * 60 / 1000, 1), "km/h\n")
