# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Etape 2 : carte brute des kebabs (un point par kebab)

Entrees : ../../Etape 1/donnee/donnee fusionner/kebabs_fusion.csv
          ../../Etape 1/donnee/donnee/arrondissements/donnee brute/arrondissements_brut.geojson
Sortie  : carte_brute_kebabs.html (dans ce dossier ; s'ouvre par double-clic,
          connexion Internet necessaire pour le fond de carte et Leaflet)

Tous les kebabs sont dessines de la meme facon, sans distinguer leur source.
Aucune donnee n'est modifiee. N'utilise que des modules fournis avec Python.
"""

import csv
import json
import os
from datetime import date

DOSSIER = os.path.dirname(os.path.abspath(__file__))
ETAPE1 = os.path.join(DOSSIER, "..", "..", "Etape 1", "donnee")
if not os.path.isdir(ETAPE1):
    # dans le depot GitHub, le contenu du dossier "Etape 1" est a la racine
    ETAPE1 = os.path.join(DOSSIER, "..", "..", "donnee")
KEBABS = os.path.join(ETAPE1, "donnee fusionner", "kebabs_fusion.csv")
CONTOURS = os.path.join(ETAPE1, "donnee", "arrondissements", "donnee brute", "arrondissements_brut.geojson")
SORTIE = os.path.join(DOSSIER, "carte_brute_kebabs.html")

# ---------------------------------------------------------------- kebabs
with open(KEBABS, encoding="utf-8-sig", newline="") as f:
    kebabs = list(csv.DictReader(f, delimiter=";"))

points = []
for k in kebabs:
    adresse = " ".join(x for x in [k["rue"], k["cp"]] if x)
    note = ""
    if k["note_kf"]:
        note = f"{float(k['note_kf']):.1f} / 5 ({int(float(k['nb_avis_kf']))} avis)"
    points.append([round(float(k["lat"]), 6), round(float(k["lon"]), 6),
                   k["nom"] or "(sans nom)", adresse, note])

# ---------------------------------------------------------------- arrondissements
with open(CONTOURS, encoding="utf-8") as f:
    contours = json.load(f)["features"]
arrondissements = []
for c in contours:
    g = c["geometry"]
    polys = [g["coordinates"]] if g["type"] == "Polygon" else g["coordinates"]
    arrondissements.append({
        "num": int(c["properties"]["c_ar"]),
        "centre": [c["properties"]["geom_x_y"]["lat"], c["properties"]["geom_x_y"]["lon"]],
        "contour": [[[round(lat, 6), round(lon, 6)] for lon, lat in anneau] for poly in polys for anneau in poly],
    })

# ---------------------------------------------------------------- page HTML
PAGE = """<!doctype html>
<html lang="fr">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Kebabs à Paris : carte brute</title>
<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css">
<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
<style>
  html, body { margin: 0; height: 100%; font-family: Arial, sans-serif; }
  #carte { position: absolute; top: 0; bottom: 0; left: 0; right: 0; }
  .panneau { background: #fff; padding: 10px 12px; border-radius: 6px;
             box-shadow: 0 1px 5px rgba(0,0,0,.3); font-size: 13px; max-width: 260px; }
  .panneau h1 { font-size: 15px; margin: 0 0 6px; }
  .point { display: inline-block; width: 10px; height: 10px; border-radius: 50%;
           background: #c0392b; border: 1px solid #fff; box-shadow: 0 0 0 1px #c0392b; margin-right: 6px; }
  .source { color: #555; font-size: 10px; margin-top: 6px; }
  .bouton { cursor: pointer; font-weight: bold; font-size: 13px; user-select: none; }
  .panneau.replie { padding: 6px 10px; }
  .panneau.replie #contenu { display: none; }
  .num { background: none; border: none; box-shadow: none; font-weight: bold;
         font-size: 13px; color: #222; text-shadow: 0 0 3px #fff, 0 0 3px #fff; }
</style>
</head>
<body>
<div id="carte"></div>
<script>
const POINTS = __POINTS__;
const ARRS = __ARRS__;

const carte = L.map("carte").setView([48.857, 2.347], 12);
// Fond "Plan IGN" de la Geoplateforme (sans cle, Licence Ouverte), qui accepte
// une page ouverte en fichier local (double-clic)
L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM&FORMAT=image/png&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", {
  maxZoom: 19, opacity: 0.6,
  attribution: "Fond : Plan IGN, © IGN Géoplateforme | Kebabs : OpenStreetMap (ODbL) et kebab-frites.com | Contours : Ville de Paris, Paris Open Data (ODbL)"
}).addTo(carte);

// limites et numeros des arrondissements
ARRS.forEach(a => {
  L.polygon(a.contour, { weight: 1.5, color: "#333", fill: false, interactive: false }).addTo(carte);
  L.marker(a.centre, { interactive: false,
    icon: L.divIcon({ className: "num", html: a.num + (a.num === 1 ? "er" : "e"), iconSize: [30, 16] }) }).addTo(carte);
});

// un point par kebab, tous identiques
POINTS.forEach(p => {
  const m = L.circleMarker([p[0], p[1]], { radius: 4, weight: 1, color: "#fff", fillColor: "#c0392b", fillOpacity: 0.85 });
  m.bindPopup("<b>" + p[2] + "</b>" + (p[3] ? "<br>" + p[3] : "") + (p[4] ? "<br>Note kebab-frites : " + p[4] : ""));
  m.addTo(carte);
});

const panneau = L.control({ position: "topright" });
panneau.onAdd = function () {
  const d = L.DomUtil.create("div", "panneau replie");
  d.innerHTML = "<h1>Les kebabs de Paris</h1>" +
    "<div><span class='point'></span>un kebab (" + POINTS.length.toLocaleString("fr-FR") + " au total)</div>" +
    "<div class='source'>Cliquez sur un point pour voir le nom et l'adresse.<br>" +
    "Sources : OpenStreetMap et kebab-frites.com, relevés des 2 et 4 novembre 2026, fusionnés (étape 1) ; " +
    "fusion par règles de distance, approximative. Carte produite le __DATE__.</div>";
  d.innerHTML = "<div class='bouton' id='bouton'>&#9776; Légende</div><div id='contenu'>" + d.innerHTML + "</div>";
  return d;
};
panneau.addTo(carte);
// un clic sur "Legende" deplie ou replie le cadre (replie au depart)
document.getElementById("bouton").addEventListener("click", () => {
  const p = document.querySelector(".panneau");
  p.classList.toggle("replie");
  document.getElementById("bouton").innerHTML = p.classList.contains("replie") ? "&#9776; Légende" : "&#10005; Replier la légende";
});
</script>
</body>
</html>
"""

page = (PAGE.replace("__POINTS__", json.dumps(points, ensure_ascii=False, separators=(",", ":")))
            .replace("__ARRS__", json.dumps(arrondissements, ensure_ascii=False, separators=(",", ":")))
            .replace("__DATE__", date.today().strftime("%d/%m/%Y")))
with open(SORTIE, "w", encoding="utf-8") as f:
    f.write(page)

hors = sum(1 for p in points if not (48.80 <= p[0] <= 48.91 and 2.22 <= p[1] <= 2.48))
print("carte_brute_kebabs.html :", len(points), "kebabs,", os.path.getsize(SORTIE), "octets")
print("Points hors du rectangle de Paris :", hors)
