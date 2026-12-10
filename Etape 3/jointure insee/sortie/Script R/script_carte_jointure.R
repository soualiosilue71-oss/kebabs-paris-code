# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3 : carte de la jointure kebabs + Insee
#
# Entrees (lecture seule) :
#   ../../donnee/jointure_kebabs_insee.csv
#   ../../Etape 1/donnee/donnee/arrondissements/donnee brute/arrondissements_brut.geojson
# Sortie : ../visualisation/carte_jointure.html (double-clic pour l'ouvrir ;
#   connexion Internet necessaire pour le fond de carte et la bibliotheque Leaflet)
#
# Les carreaux sont colores selon une variable de l'Insee choisie dans un menu
# (5 classes de meme effectif) ; un rond noir, d'autant plus gros que le carreau
# compte de kebabs, est pose sur chaque carreau qui en a (base de 776 kebabs).
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_carte_jointure.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
racine <- normalizePath(file.path(ici, "..", "..", "..", ".."), winslash = "/")
etape1 <- file.path(racine, "Etape 1", "donnee")
if (!dir.exists(etape1)) etape1 <- file.path(racine, "donnee")

t <- read.csv(file.path(ici, "..", "..", "donnee", "jointure_kebabs_insee.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
geojson <- paste(readLines(file.path(etape1, "donnee", "arrondissements", "donnee brute", "arrondissements_brut.geojson"),
                           warn = FALSE, encoding = "UTF-8"), collapse = "")

POP_MIN_TAUX <- 20   # en dessous, les taux sont affiches en gris (trop instables)
VARIABLES <- list(ind = c("Habitants", ""), niveau_vie_moyen = c("Niveau de vie moyen (euros par an)", " €"),
                  taux_pauvrete = c("Taux de pauvreté des ménages", "%"), part_moins_25 = c("Part des moins de 25 ans", "%"),
                  part_log_soc = c("Logements sociaux par ménage", "%"))
COULEURS <- c("#fde725", "#5ec962", "#21918c", "#3b528b", "#440154")   # viridis, lisible par les daltoniens

# ---------------------------------------------------------------- projection inverse EPSG:3035
A <- 6378137; Fa <- 1 / 298.257222101; E2 <- 2 * Fa - Fa^2; E <- sqrt(E2)
PHI0 <- 52 * pi / 180; LAM0 <- 10 * pi / 180; FE <- 4321000; FN <- 3210000
q_ <- function(phi) { s <- sin(phi); (1 - E2) * (s / (1 - E2 * s^2) - (1 / (2 * E)) * log((1 - E * s) / (1 + E * s))) }
QP <- q_(pi / 2); BETA0 <- asin(q_(PHI0) / QP); RQ <- A * sqrt(QP / 2)
D <- A * (cos(PHI0) / sqrt(1 - E2 * sin(PHI0)^2)) / (RQ * cos(BETA0))
depuis_3035 <- function(x, y) {
  dx <- x - FE; dy <- y - FN
  rho <- sqrt((dx / D)^2 + (D * dy)^2); c <- 2 * asin(rho / (2 * RQ))
  beta <- asin(cos(c) * sin(BETA0) + (D * dy * sin(c) * cos(BETA0)) / rho)
  lam <- LAM0 + atan2(dx * sin(c), D * rho * cos(BETA0) * cos(c) - D^2 * dy * sin(BETA0) * sin(c))
  e4 <- E2^2; e6 <- E2^3
  phi <- beta + (E2 / 3 + 31 * e4 / 180 + 517 * e6 / 5040) * sin(2 * beta) +
    (23 * e4 / 360 + 251 * e6 / 3780) * sin(4 * beta) + (761 * e6 / 45360) * sin(6 * beta)
  cbind(lon = lam * 180 / pi, lat = phi * 180 / pi)
}

# ---------------------------------------------------------------- donnees des carreaux (texte JavaScript)
num <- function(v) ifelse(is.na(v), "null", formatC(v, format = "fg", digits = 8))
valeur <- function(var) {
  v <- t[[var]]
  if (var != "ind") v[t$ind < POP_MIN_TAUX] <- NA
  v
}
vals <- lapply(names(VARIABLES), valeur); names(vals) <- names(VARIABLES)
lignes <- character(nrow(t))
for (i in seq_len(nrow(t))) {
  x <- t$x_3035[i]; y <- t$y_3035[i]
  coins <- depuis_3035(x + c(-100, 100, 100, -100), y + c(-100, -100, 100, 100))
  poly <- paste(sprintf("[%.6f,%.6f]", coins[, "lat"], coins[, "lon"]), collapse = ",")
  v <- paste(sapply(names(VARIABLES), function(k) num(vals[[k]][i])), collapse = ",")
  lignes[i] <- sprintf('[[%s],%d,%.6f,%.6f,%s,"%s",%s]', poly, t$nb_kebabs_776[i], t$lat[i], t$lon[i],
                       num(t$ind[i]), t$lcog_geo[i], paste0("[", v, "]"))
}
carreaux_js <- paste0("[", paste(lignes, collapse = ","), "]")

# seuils des 5 classes (quintiles) pour chaque variable
seuils <- sapply(names(VARIABLES), function(k) {
  q <- quantile(vals[[k]], probs = c(0.2, 0.4, 0.6, 0.8), na.rm = TRUE, names = FALSE)
  paste0("[", paste(formatC(q, format = "fg", digits = 8), collapse = ","), "]")
})
variables_js <- paste0("[", paste(sprintf('{"cle":"%s","nom":"%s","unite":"%s","seuils":%s}',
                                          names(VARIABLES), sapply(VARIABLES, `[`, 1), sapply(VARIABLES, `[`, 2), seuils),
                                  collapse = ","), "]")

# ---------------------------------------------------------------- page HTML
page <- '<!doctype html>
<html lang="fr">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Kebabs et profil des habitants par carreau</title>
<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css">
<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
<style>
  html, body { margin: 0; height: 100%; font-family: Arial, sans-serif; }
  #carte { position: absolute; top: 0; bottom: 0; left: 0; right: 0; }
  .panneau { background: #fff; padding: 10px 12px; border-radius: 6px; box-shadow: 0 1px 5px rgba(0,0,0,.3);
             font-size: 13px; max-width: 290px; }
  .panneau h1 { font-size: 15px; margin: 0 0 6px; }
  .panneau select { width: 100%; margin: 4px 0 8px; font-size: 13px; }
  .ligne { display: flex; align-items: center; margin: 2px 0; }
  .case { width: 18px; height: 12px; margin-right: 6px; border: 1px solid #888; }
  .rond { display: inline-block; border-radius: 50%; background: #111; border: 1px solid #fff; margin-right: 6px; }
  .source { color: #555; font-size: 10px; margin-top: 6px; }
  .bouton { cursor: pointer; font-weight: bold; font-size: 13px; user-select: none; }
  .panneau.replie { padding: 6px 10px; }
  .panneau.replie #contenu { display: none; }
</style>
</head>
<body>
<div id="carte"></div>
<script>
const CARREAUX = __CARREAUX__;
const VARIABLES = __VARIABLES__;
const ARRONDISSEMENTS = __GEOJSON__;
const COULEURS = __COULEURS__;
const GRIS = "#bdbdbd";
const POP_MIN = __POP_MIN__;
let iv = 0;

function texte(v, unite) {
  if (v === null) return "–";
  if (unite === "%") return (v * 100).toFixed(1).replace(".", ",") + " %";
  return Math.round(v).toLocaleString("fr-FR") + unite;
}
function couleur(v) {
  if (v === null) return GRIS;
  const s = VARIABLES[iv].seuils; let i = 0; while (i < s.length && v > s[i]) i++; return COULEURS[i];
}
function rayon(n) { return 1.5 + 2 * Math.sqrt(n); }

const carte = L.map("carte").setView([48.857, 2.347], 12);
L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM&FORMAT=image/png&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", {
  maxZoom: 19, opacity: 0.6,
  attribution: "Fond : Plan IGN, © IGN Géoplateforme | Insee, Filosofi 2021 | Kebabs : OpenStreetMap (ODbL), kebab-frites.com | Contours : Ville de Paris (ODbL)"
}).addTo(carte);

const polys = CARREAUX.map(c => {
  const p = L.polygon(c[0], { weight: 0.3, color: "#888", fillOpacity: 0.7 });
  p.bindTooltip(() => {
    let h = "<b>" + c[1] + " kebab" + (c[1] > 1 ? "s" : "") + "</b><br>Habitants : " + texte(c[4], "") +
            "<br>Commune(s) : " + c[5] + "<hr style=\'margin:4px 0\'>";
    VARIABLES.forEach((v, k) => { if (k > 0) h += v.nom + " : " + texte(c[6][k], v.unite) + "<br>"; });
    return h;
  }, { sticky: true });
  p.addTo(carte);
  return p;
});
L.geoJSON(ARRONDISSEMENTS, { style: { weight: 1.5, color: "#222", fill: false }, interactive: false }).addTo(carte);
CARREAUX.filter(c => c[1] > 0).forEach(c =>
  L.circleMarker([c[2], c[3]], { radius: rayon(c[1]), weight: 1, color: "#fff", fillColor: "#111", fillOpacity: 0.85, interactive: false }).addTo(carte));

function dessiner() {
  CARREAUX.forEach((c, i) => polys[i].setStyle({ fillColor: couleur(c[6][iv]) }));
  const v = VARIABLES[iv], s = v.seuils; let l = "";
  for (let i = 0; i < 5; i++) {
    const t = i === 0 ? "moins de " + texte(s[0], v.unite) : (i === 4 ? "plus de " + texte(s[3], v.unite) : texte(s[i - 1], v.unite) + " à " + texte(s[i], v.unite));
    l += "<div class=\'ligne\'><span class=\'case\' style=\'background:" + COULEURS[i] + "\'></span>" + t + "</div>";
  }
  if (iv > 0) l += "<div class=\'ligne\'><span class=\'case\' style=\'background:" + GRIS + "\'></span>moins de " + POP_MIN + " habitants ou valeur absente</div>";
  document.getElementById("legende").innerHTML = l;
}

const panneau = L.control({ position: "topright" });
panneau.onAdd = function () {
  const d = L.DomUtil.create("div", "panneau replie");   // legende repliee au depart
  let o = ""; VARIABLES.forEach((v, k) => o += "<option value=\'" + k + "\'>" + v.nom + "</option>");
  d.innerHTML = "<div class=\'bouton\' id=\'bouton\'>&#9776; Légende</div><div id=\'contenu\'>" +
    "<h1>Kebabs et profil des habitants</h1>Couleur des carreaux (Insee) :<select id=\'var\'>" + o + "</select>" +
    "<div id=\'legende\'></div><div style=\'margin-top:6px\'>Ronds noirs : kebabs du carreau</div>" +
    [1, 3, 8].map(n => "<div class=\'ligne\'><span class=\'rond\' style=\'width:" + 2 * rayon(n) + "px;height:" + 2 * rayon(n) + "px\'></span>" + n + " kebab" + (n > 1 ? "s" : "") + "</div>").join("") +
    "<div class=\'source\'>Survolez un carreau pour voir ses chiffres. 2 170 carreaux habités de 200 m (Insee, Filosofi 2021) ; " +
    "776 kebabs (OpenStreetMap et kebab-frites.com fusionnés, fusion pas encore contrôlée). Couleurs : 5 groupes de même effectif. " +
    "Carte produite le __DATE__.</div></div>";
  L.DomEvent.disableClickPropagation(d);
  return d;
};
panneau.addTo(carte);
document.getElementById("var").addEventListener("change", e => { iv = +e.target.value; dessiner(); });
// un clic sur "Legende" deplie ou replie le cadre
document.getElementById("bouton").addEventListener("click", () => {
  const p = document.querySelector(".panneau");
  p.classList.toggle("replie");
  document.getElementById("bouton").innerHTML = p.classList.contains("replie") ? "&#9776; Légende" : "&#10005; Replier la légende";
});
dessiner();
</script>
</body>
</html>
'
remplace <- function(s, cle, valeur) { morceaux <- strsplit(s, cle, fixed = TRUE)[[1]]; paste(morceaux, collapse = valeur) }
page <- remplace(page, "__CARREAUX__", carreaux_js)
page <- remplace(page, "__VARIABLES__", variables_js)
page <- remplace(page, "__GEOJSON__", geojson)
page <- remplace(page, "__COULEURS__", paste0('["', paste(COULEURS, collapse = '","'), '"]'))
page <- remplace(page, "__POP_MIN__", as.character(POP_MIN_TAUX))
page <- remplace(page, "__DATE__", format(Sys.Date(), "%d/%m/%Y"))
sortie <- file.path(ici, "..", "visualisation", "carte_jointure.html")   # la carte va dans sortie/visualisation
con <- file(sortie, open = "w", encoding = "UTF-8"); writeLines(page, con); close(con)

cat("carte_jointure.html :", nrow(t), "carreaux,", sum(t$nb_kebabs_776 > 0), "carreaux avec kebab,",
    sum(t$nb_kebabs_776), "kebabs,", file.size(sortie), "octets\n")
