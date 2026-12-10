# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Etape 2 : nombre de kebabs par carreau de 200 m et carte de densite

Entrees (lecture seule) :
  ../../Etape 1/donnee/donnee fusionner/kebabs_fusion.csv                (776 kebabs)
  ../../Etape 1/donnee/donnee/base kebab_oms/donnee traiter/kebabs_osm_propre.csv
  ../../Etape 1/donnee/donnee/base_kebab_frite/donnee traiter/kebabfrites_propre.csv
  ../../Etape 1/donnee/donnee/insee/donnee traiter/carreaux_paris_200m.csv (grille Insee)
  ../../Etape 1/donnee/donnee/arrondissements/donnee brute/arrondissements_brut.geojson
Sorties (dans ce dossier) :
  kebabs_par_carreau.csv   -> nombre de kebabs dans chacun des 2 170 carreaux
  carte_densite_200m.html  -> carte (double-clic pour l'ouvrir)

Deux comptages :
  - nb_kebabs_776 : la base fusionnee telle quelle
  - nb_kebabs_866 : le "pire cas" ou les 90 fusions incertaines sont defaites :
    chaque paire redevient 2 kebabs, le point OSM et le point kebab-frites,
    chacun a sa propre position
Un kebab est place dans le carreau qui contient sa position (projection
EPSG:3035, comme la grille de l'Insee). Les kebabs qui tombent dans un carreau
absent du fichier Insee (carreau sans habitant) sont comptes a part.

N'utilise que des modules fournis avec Python.
"""

import csv
import json
import math
import os
from datetime import date

DOSSIER = os.path.dirname(os.path.abspath(__file__))
DONNEE = os.path.join(DOSSIER, "..", "..", "Etape 1", "donnee")
if not os.path.isdir(DONNEE):
    # dans le depot GitHub, le contenu du dossier "Etape 1" est a la racine
    DONNEE = os.path.join(DOSSIER, "..", "..", "donnee")
FUSION = os.path.join(DONNEE, "donnee fusionner", "kebabs_fusion.csv")
OSM = os.path.join(DONNEE, "donnee", "base kebab_oms", "donnee traiter", "kebabs_osm_propre.csv")
KF = os.path.join(DONNEE, "donnee", "base_kebab_frite", "donnee traiter", "kebabfrites_propre.csv")
CARREAUX = os.path.join(DONNEE, "donnee", "insee", "donnee traiter", "carreaux_paris_200m.csv")
CONTOURS = os.path.join(DONNEE, "donnee", "arrondissements", "donnee brute", "arrondissements_brut.geojson")
SORTIE_CSV = os.path.join(DOSSIER, "kebabs_par_carreau.csv")
SORTIE_HTML = os.path.join(DOSSIER, "carte_densite_200m.html")
COTE = 200

# ---------------------------------------------------------------- projection LAEA (EPSG:3035)
A, F = 6378137.0, 1 / 298.257222101
E2 = 2 * F - F * F
E = math.sqrt(E2)
PHI0, LAM0 = math.radians(52), math.radians(10)
FE, FN = 4321000.0, 3210000.0


def _q(phi):
    s = math.sin(phi)
    return (1 - E2) * (s / (1 - E2 * s * s) - (1 / (2 * E)) * math.log((1 - E * s) / (1 + E * s)))


QP = _q(math.pi / 2)
BETA0 = math.asin(_q(PHI0) / QP)
RQ = A * math.sqrt(QP / 2)
D = A * (math.cos(PHI0) / math.sqrt(1 - E2 * math.sin(PHI0) ** 2)) / (RQ * math.cos(BETA0))


def vers_3035(lon, lat):
    phi, lam = math.radians(lat), math.radians(lon)
    beta = math.asin(_q(phi) / QP)
    b = RQ * math.sqrt(2 / (1 + math.sin(BETA0) * math.sin(beta)
                            + math.cos(BETA0) * math.cos(beta) * math.cos(lam - LAM0)))
    x = FE + b * D * math.cos(beta) * math.sin(lam - LAM0)
    y = FN + (b / D) * (math.cos(BETA0) * math.sin(beta)
                        - math.sin(BETA0) * math.cos(beta) * math.cos(lam - LAM0))
    return x, y


def depuis_3035(x, y):
    dx, dy = x - FE, y - FN
    rho = math.sqrt((dx / D) ** 2 + (D * dy) ** 2)
    c = 2 * math.asin(rho / (2 * RQ))
    beta = math.asin(math.cos(c) * math.sin(BETA0) + (D * dy * math.sin(c) * math.cos(BETA0)) / rho)
    lam = LAM0 + math.atan2(dx * math.sin(c),
                            D * rho * math.cos(BETA0) * math.cos(c) - D * D * dy * math.sin(BETA0) * math.sin(c))
    e4, e6 = E2 * E2, E2 ** 3
    phi = (beta + (E2 / 3 + 31 * e4 / 180 + 517 * e6 / 5040) * math.sin(2 * beta)
           + (23 * e4 / 360 + 251 * e6 / 3780) * math.sin(4 * beta)
           + (761 * e6 / 45360) * math.sin(6 * beta))
    return math.degrees(lam), math.degrees(phi)


def carreau(lon, lat):
    """Identifiant Insee du carreau de 200 m qui contient le point."""
    x, y = vers_3035(lon, lat)
    return f"CRS3035RES200mN{int(y // COTE * COTE)}E{int(x // COTE * COTE)}"


def lire(chemin):
    with open(chemin, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f, delimiter=";"))


# ---------------------------------------------------------------- les deux versions des kebabs
fusion = lire(FUSION)
osm = {o["id_osm"]: o for o in lire(OSM)}
kf = {k["id_kf"]: k for k in lire(KF)}

version_776 = [(float(k["lon"]), float(k["lat"])) for k in fusion]
version_866 = []
for k in fusion:
    if k["fusion_incertaine"] == "1":
        o, f_ = osm[k["id_osm"]], kf[k["id_kf"]]
        version_866.append((float(o["lon"]), float(o["lat"])))
        version_866.append((float(f_["lon"]), float(f_["lat"])))
    else:
        version_866.append((float(k["lon"]), float(k["lat"])))

# ---------------------------------------------------------------- comptage par carreau
grille = lire(CARREAUX)
ids = {c["idcar_200m"] for c in grille}
compte = {"776": {}, "866": {}}
hors_grille = {"776": 0, "866": 0}
for nom, points in [("776", version_776), ("866", version_866)]:
    for lon, lat in points:
        idc = carreau(lon, lat)
        if idc in ids:
            compte[nom][idc] = compte[nom].get(idc, 0) + 1
        else:
            hors_grille[nom] += 1

lignes = []
for c in grille:
    lignes.append({
        "idcar_200m": c["idcar_200m"],
        "nb_kebabs_776": compte["776"].get(c["idcar_200m"], 0),
        "nb_kebabs_866": compte["866"].get(c["idcar_200m"], 0),
        "ind": c["ind"], "lcog_geo": c["lcog_geo"],
        "a_cheval": c["a_cheval"], "valeurs_estimees": c["valeurs_estimees"],
        "x_3035": c["x_3035"], "y_3035": c["y_3035"], "lon": c["lon"], "lat": c["lat"],
    })
with open(SORTIE_CSV, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.DictWriter(f, fieldnames=list(lignes[0].keys()), delimiter=";")
    ecrivain.writeheader()
    ecrivain.writerows(lignes)

# ---------------------------------------------------------------- carte
carres = []
for l in lignes:
    x, y = float(l["x_3035"]), float(l["y_3035"])
    coins = [depuis_3035(x + dx, y + dy) for dx, dy in [(-100, -100), (100, -100), (100, 100), (-100, 100)]]
    carres.append([[[round(la, 6), round(lo, 6)] for lo, la in coins],
                   l["nb_kebabs_776"], l["nb_kebabs_866"], round(float(l["ind"])), l["lcog_geo"]])

with open(CONTOURS, encoding="utf-8") as f:
    contours = json.load(f)["features"]
arrondissements = []
for c in contours:
    g = c["geometry"]
    polys = [g["coordinates"]] if g["type"] == "Polygon" else g["coordinates"]
    arrondissements.append({
        "num": int(c["properties"]["c_ar"]),
        "centre": [c["properties"]["geom_x_y"]["lat"], c["properties"]["geom_x_y"]["lon"]],
        "contour": [[[round(la, 6), round(lo, 6)] for lo, la in anneau] for poly in polys for anneau in poly],
    })

PAGE = """<!doctype html>
<html lang="fr">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Kebabs à Paris : densité par carreau de 200 m</title>
<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css">
<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
<style>
  html, body { margin: 0; height: 100%; font-family: Arial, sans-serif; }
  #carte { position: absolute; top: 0; bottom: 0; left: 0; right: 0; }
  .panneau { background: #fff; padding: 10px 12px; border-radius: 6px;
             box-shadow: 0 1px 5px rgba(0,0,0,.3); font-size: 13px; max-width: 270px; }
  .panneau h1 { font-size: 15px; margin: 0 0 6px; }
  .ligne { display: flex; align-items: center; margin: 2px 0; }
  .case { width: 18px; height: 12px; margin-right: 6px; border: 1px solid #888; }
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
const CARRES = __CARRES__;
const ARRS = __ARRS__;
// 0 kebab en gris clair, puis du jaune au violet (palette lisible par les daltoniens)
const CLASSES = [[0, "#e0e0e0", "aucun kebab"], [1, "#fde725", "1 kebab"], [2, "#5ec962", "2 kebabs"],
                 [3, "#21918c", "3 kebabs"], [4, "#3b528b", "4 ou 5 kebabs"], [6, "#440154", "6 kebabs ou plus"]];
function couleur(n) { let c = CLASSES[0][1]; for (const k of CLASSES) if (n >= k[0]) c = k[1]; return c; }

const carte = L.map("carte").setView([48.857, 2.347], 12);
L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM&FORMAT=image/png&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", {
  maxZoom: 19, opacity: 0.6,
  attribution: "Fond : Plan IGN, © IGN Géoplateforme | Kebabs : OpenStreetMap (ODbL) et kebab-frites.com | Grille : Insee, Filosofi 2021 | Contours : Ville de Paris (ODbL)"
}).addTo(carte);

CARRES.forEach(c => {
  const p = L.polygon(c[0], { weight: 0.3, color: "#888", fillColor: couleur(c[1]), fillOpacity: c[1] > 0 ? 0.85 : 0.45 });
  p.bindTooltip("Kebabs : <b>" + c[1] + "</b>" + (c[2] !== c[1] ? " (" + c[2] + " dans le pire cas)" : "") +
                "<br>Habitants : " + c[3].toLocaleString("fr-FR") + "<br>Commune(s) : " + c[4], { sticky: true });
  p.addTo(carte);
});
ARRS.forEach(a => {
  L.polygon(a.contour, { weight: 1.5, color: "#222", fill: false, interactive: false }).addTo(carte);
  L.marker(a.centre, { interactive: false,
    icon: L.divIcon({ className: "num", html: a.num + (a.num === 1 ? "er" : "e"), iconSize: [30, 16] }) }).addTo(carte);
});

const panneau = L.control({ position: "topright" });
panneau.onAdd = function () {
  const d = L.DomUtil.create("div", "panneau replie");
  let l = "<h1>Kebabs par carreau de 200 m</h1>";
  for (const k of CLASSES) l += "<div class='ligne'><span class='case' style='background:" + k[1] + "'></span>" + k[2] + "</div>";
  l += "<div class='source'>Survolez un carreau pour voir son nombre de kebabs. Carreaux habités de la grille Insee (__NB_CARREAUX__). " +
       "Kebabs : OpenStreetMap et kebab-frites.com fusionnés (776), fusion pas encore contrôlée ; le « pire cas » défait les 90 fusions incertaines (866). " +
       "Carte produite le __DATE__.</div>";
  d.innerHTML = l;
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
page = (PAGE.replace("__CARRES__", json.dumps(carres, ensure_ascii=False, separators=(",", ":")))
            .replace("__ARRS__", json.dumps(arrondissements, ensure_ascii=False, separators=(",", ":")))
            .replace("__NB_CARREAUX__", f"{len(lignes):,}".replace(",", " "))
            .replace("__DATE__", date.today().strftime("%d/%m/%Y")))
with open(SORTIE_HTML, "w", encoding="utf-8") as f:
    f.write(page)

# ---------------------------------------------------------------- controles
for nom, points in [("776", version_776), ("866", version_866)]:
    dans = sum(compte[nom].values())
    print(f"Version {nom} : {len(points)} kebabs | dans un carreau de la grille : {dans} | "
          f"hors grille (carreau sans habitant) : {hors_grille[nom]} | total verifie : {dans + hors_grille[nom]}")
print("Carreaux de la grille :", len(lignes))
print("Fichiers :", os.path.basename(SORTIE_CSV), "et", os.path.basename(SORTIE_HTML),
      f"({os.path.getsize(SORTIE_HTML)} octets)")
