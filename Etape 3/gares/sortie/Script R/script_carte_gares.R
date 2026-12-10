# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 3 : carte des gares de Paris (7 grandes gares et 20 petites gares), avec les kebabs
#
# Entrees (lecture seule) :
#   ../../../../Etape 1/donnee/donnee/gare/donnee traiter/gares_paris_propre.csv
#   ../../../../Etape 1/donnee/donnee fusionner/kebabs_fusion.csv
#   ../../../../Etape 1/donnee/donnee/arrondissements/donnee brute/arrondissements_brut.geojson
# Sortie : ../visualisation/carte_gares.html (s'ouvre par double-clic, connexion Internet necessaire)
# Aucune donnee n'est modifiee. R de base, aucun package. Lancer depuis ce dossier : Rscript script_carte_gares.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
etape1 <- file.path(ici, "..", "..", "..", "..", "Etape 1", "donnee")
g <- read.csv(file.path(etape1, "donnee", "gare", "donnee traiter", "gares_paris_propre.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, colClasses = c(codes_uic = "character"))
k <- read.csv(file.path(etape1, "donnee fusionner", "kebabs_fusion.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
contours <- paste(readLines(file.path(etape1, "donnee", "arrondissements", "donnee brute", "arrondissements_brut.geojson"),
                            encoding = "UTF-8", warn = FALSE), collapse = "\n")
stopifnot(nrow(g) == 27, sum(g$grande_gare == 1) == 7, nrow(k) == 776)

js <- function(x) paste0('"', gsub('"', '\\\\"', gsub("\\\\", "\\\\\\\\", x)), '"')
gares_js <- paste0("[", paste(sprintf("[%.6f,%.6f,%s,%d,%d]", g$lat, g$lon, js(g$nom), g$arrondissement, g$grande_gare),
                              collapse = ","), "]")
kebabs_js <- paste0("[", paste(sprintf("[%.6f,%.6f]", k$lat, k$lon), collapse = ","), "]")

page <- r"---(<!doctype html>
<html lang="fr">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Les gares de Paris</title>
<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css">
<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
<style>
  html, body { margin: 0; height: 100%; font-family: Arial, sans-serif; }
  #carte { position: absolute; top: 0; bottom: 0; left: 0; right: 0; }
  .panneau { background: #fff; padding: 10px 12px; border-radius: 6px;
             box-shadow: 0 1px 5px rgba(0,0,0,.3); font-size: 13px; max-width: 280px; }
  .panneau h1 { font-size: 15px; margin: 0 0 6px; }
  .ligne { margin: 4px 0; display: flex; align-items: center; }
  .rond { display: inline-block; border-radius: 50%; border: 2px solid #fff; margin-right: 8px; flex: none; }
  .anneau { display: inline-block; width: 14px; height: 14px; border-radius: 50%; margin-right: 8px; flex: none; }
  .source { color: #555; font-size: 10px; margin-top: 6px; }
  .bouton { cursor: pointer; font-weight: bold; font-size: 13px; user-select: none; }
  .panneau.replie { padding: 6px 10px; }
  .panneau.replie #contenu { display: none; }
  .num { background: none; border: none; box-shadow: none; font-weight: bold;
         font-size: 13px; color: #222; text-shadow: 0 0 3px #fff, 0 0 3px #fff; }
  .nomgare { background: none; border: none; box-shadow: none; font-weight: bold; font-size: 11px;
             color: #b2182b; white-space: nowrap; text-shadow: 0 0 3px #fff, 0 0 3px #fff, 0 0 3px #fff; }
</style>
</head>
<body>
<div id="carte"></div>
<script>
const GARES = __GARES__;      // [lat, lon, nom, arrondissement, grande_gare]
const KEBABS = __KEBABS__;    // [lat, lon]
const CONTOURS = __CONTOURS__;

const carte = L.map("carte").setView([48.857, 2.347], 12);
L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM&FORMAT=image/png&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", {
  maxZoom: 19, opacity: 0.6,
  attribution: "Fond : Plan IGN, © IGN Géoplateforme | Gares : SNCF Open Data | Kebabs : OpenStreetMap (ODbL) et kebab-frites.com | Contours : Ville de Paris (ODbL)"
}).addTo(carte);

// limites et numeros des arrondissements
L.geoJSON(CONTOURS, { style: { weight: 1.5, color: "#333", fill: false }, interactive: false,
  onEachFeature: (f) => {
    const n = parseInt(f.properties.c_ar), c = f.properties.geom_x_y;
    L.marker([c.lat, c.lon], { interactive: false,
      icon: L.divIcon({ className: "num", html: n + (n === 1 ? "er" : "e"), iconSize: [30, 16] }) }).addTo(carte);
  } }).addTo(carte);

// zones de 300 m et 800 m autour des grandes gares (tranches de l'etude)
const zones = L.layerGroup();
GARES.filter(g => g[4] === 1).forEach(g => {
  L.circle([g[0], g[1]], { radius: 800, weight: 1, color: "#b2182b", dashArray: "4 4", fillColor: "#b2182b", fillOpacity: 0.05, interactive: false }).addTo(zones);
  L.circle([g[0], g[1]], { radius: 300, weight: 1, color: "#b2182b", fillColor: "#b2182b", fillOpacity: 0.12, interactive: false }).addTo(zones);
});
zones.addTo(carte);

// kebabs (petits points gris)
const kebabs = L.layerGroup();
KEBABS.forEach(p => L.circleMarker(p, { radius: 2.5, weight: 0, fillColor: "#555", fillOpacity: 0.6, interactive: false }).addTo(kebabs));

// gares : grandes en rouge (avec leur nom), petites en bleu
const gares = L.layerGroup();
GARES.forEach(g => {
  const grande = g[4] === 1;
  L.circleMarker([g[0], g[1]], { radius: grande ? 9 : 6, weight: 2, color: "#fff",
    fillColor: grande ? "#b2182b" : "#2166ac", fillOpacity: 0.95 })
   .bindPopup("<b>" + g[2] + "</b><br>" + g[3] + (g[3] === 1 ? "er" : "e") + " arrondissement<br>" + (grande ? "Grande gare" : "Petite gare"))
   .addTo(gares);
  if (grande) L.marker([g[0], g[1]], { interactive: false,
    icon: L.divIcon({ className: "nomgare", html: g[2], iconSize: [0, 0], iconAnchor: [-12, 6] }) }).addTo(gares);
});
gares.addTo(carte);

L.control.layers(null, { "Gares": gares, "Zones de 300 m et 800 m": zones, "Kebabs": kebabs },
                 { position: "topleft", collapsed: false }).addTo(carte);
// les gares restent au-dessus des kebabs quand on affiche ceux-ci
carte.on("overlayadd", () => gares.eachLayer(l => { if (l.bringToFront) l.bringToFront(); }));

const nbG = GARES.filter(g => g[4] === 1).length;
const panneau = L.control({ position: "topright" });
panneau.onAdd = function () {
  const d = L.DomUtil.create("div", "panneau replie");
  d.innerHTML = "<div class='bouton' id='bouton'>&#9776; Légende</div><div id='contenu'>" +
    "<h1>Les gares de Paris</h1>" +
    "<div class='ligne'><span class='rond' style='width:14px;height:14px;background:#b2182b'></span>grande gare (" + nbG + ")</div>" +
    "<div class='ligne'><span class='rond' style='width:10px;height:10px;background:#2166ac'></span>petite gare (" + (GARES.length - nbG) + ")</div>" +
    "<div class='ligne'><span class='anneau' style='background:rgba(178,24,43,.25);border:1px solid #b2182b'></span>moins de 300 m d'une grande gare</div>" +
    "<div class='ligne'><span class='anneau' style='background:rgba(178,24,43,.06);border:1px dashed #b2182b'></span>300 à 800 m d'une grande gare</div>" +
    "<div class='ligne'><span class='rond' style='width:5px;height:5px;background:#555;border:none'></span>un kebab (" + KEBABS.length + ", à afficher en haut à gauche)</div>" +
    "<div class='source'>Gares SNCF de voyageurs situées dans Paris (27). Grandes gares : les 7 gares d'intérêt national (catégorie A). " +
    "Cliquez sur une gare pour son nom. Le métro n'est pas représenté. Carte produite le __DATE__.</div></div>";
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

page <- sub("__GARES__", gares_js, page, fixed = TRUE)
page <- sub("__KEBABS__", kebabs_js, page, fixed = TRUE)
page <- sub("__CONTOURS__", contours, page, fixed = TRUE)
page <- sub("__DATE__", format(Sys.Date(), "%d/%m/%Y"), page, fixed = TRUE)
sortie <- file.path(ici, "..", "visualisation", "carte_gares.html")
con <- file(sortie, "w", encoding = "UTF-8"); writeLines(page, con, useBytes = FALSE); close(con)
cat("carte_gares.html :", nrow(g), "gares dont", sum(g$grande_gare == 1), "grandes,", nrow(k), "kebabs,",
    file.size(sortie), "octets\n")
print(g[g$grande_gare == 1, c("nom", "arrondissement")], row.names = FALSE)
