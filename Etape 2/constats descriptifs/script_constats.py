# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Etape 2 : premiers constats descriptifs (sans interpretation causale)

Entrees (lecture seule) :
  ../../Etape 1/donnee/donnee fusionner/kebabs_fusion.csv              (776 kebabs)
  ../../Etape 1/donnee/donnee/base kebab_oms/donnee traiter/kebabs_osm_propre.csv
  ../../Etape 1/donnee/donnee/base_kebab_frite/donnee traiter/kebabfrites_propre.csv
  ../../Etape 1/donnee/donnee/arrondissements/donnee brute/arrondissements_brut.geojson
  ../../Etape 1/donnee/donnee/arrondissements/donnee traiter/arrondissements_paris_propre.csv
  ../carte densite 200m/kebabs_par_carreau.csv
Sorties (dans ce dossier) :
  kebabs_par_arrondissement.csv  -> les 20 arrondissements
  constats_etape2.md             -> les 4 constats, en chiffres

Les 4 constats (demandes par le sujet) :
  1. vue d'ensemble par carreau de 200 m
  2. rive droite / rive gauche
  3. arrondissements extremes
  4. axes de concentration (rues qui comptent le plus de kebabs)
Chaque chiffre est donne pour la base actuelle (776 kebabs) et pour le
"pire cas" ou les 90 fusions incertaines sont defaites (866 kebabs).

N'utilise que des modules fournis avec Python.
"""

import csv
import json
import math
import os
import re
import unicodedata
from collections import Counter
from datetime import date

DOSSIER = os.path.dirname(os.path.abspath(__file__))
DONNEE = os.path.join(DOSSIER, "..", "..", "Etape 1", "donnee")
if not os.path.isdir(DONNEE):
    # dans le depot GitHub, le contenu du dossier "Etape 1" est a la racine
    DONNEE = os.path.join(DOSSIER, "..", "..", "donnee")
FUSION = os.path.join(DONNEE, "donnee fusionner", "kebabs_fusion.csv")
OSM = os.path.join(DONNEE, "donnee", "base kebab_oms", "donnee traiter", "kebabs_osm_propre.csv")
KF = os.path.join(DONNEE, "donnee", "base_kebab_frite", "donnee traiter", "kebabfrites_propre.csv")
CONTOURS = os.path.join(DONNEE, "donnee", "arrondissements", "donnee brute", "arrondissements_brut.geojson")
TABLEAU_ARR = os.path.join(DONNEE, "donnee", "arrondissements", "donnee traiter", "arrondissements_paris_propre.csv")
CARREAUX = os.path.join(DOSSIER, "..", "carte densite 200m", "kebabs_par_carreau.csv")
SORTIE_CSV = os.path.join(DOSSIER, "kebabs_par_arrondissement.csv")
SORTIE_MD = os.path.join(DOSSIER, "constats_etape2.md")

RIVE_GAUCHE = {5, 6, 7, 13, 14, 15}   # les 14 autres arrondissements forment la rive droite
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


def dedans(x, y, anneau):
    """Vrai si le point (x, y) est dans l'anneau (methode du rayon)."""
    r = False
    n = len(anneau)
    for i in range(n):
        x1, y1 = anneau[i]
        x2, y2 = anneau[(i + 1) % n]
        if (y1 > y) != (y2 > y) and x < x1 + (y - y1) * (x2 - x1) / (y2 - y1):
            r = not r
    return r


def lire(chemin):
    with open(chemin, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f, delimiter=";"))


# ---------------------------------------------------------------- noms de rue
TYPES = {"bd": "boulevard", "boulevard": "boulevard", "av": "avenue", "avenue": "avenue",
         "r": "rue", "rue": "rue", "pl": "place", "place": "place", "fg": "faubourg",
         "faubourg": "faubourg", "faubourd": "faubourg", "quai": "quai", "passage": "passage",
         "cours": "cours", "impasse": "impasse", "allee": "allee", "chaussee": "chaussee"}


def rue_normalisee(texte):
    """Nom de la voie sans numero, sans accents, en minuscules (ex. 'boulevard de belleville')."""
    t = unicodedata.normalize("NFKD", texte.lower())
    t = "".join(c for c in t if not unicodedata.combining(c))
    t = re.sub(r"[^a-z0-9' ]+", " ", t)
    t = re.sub(r"^\s*\d+\s*(bis|ter|b|t)?\s+", "", t).strip()      # numero de rue
    mots = t.split()
    if mots and mots[0] in TYPES:
        mots[0] = TYPES[mots[0]]
    t = " ".join(mots).replace("'", " ")
    return re.sub(r"\s+", " ", t).strip()


# ---------------------------------------------------------------- les deux versions
fusion = lire(FUSION)
osm = {o["id_osm"]: o for o in lire(OSM)}
kf = {k["id_kf"]: k for k in lire(KF)}


def adresse_osm(o):
    return " ".join(x for x in [o["numero"], o["rue"]] if x)


version = {"776": [], "866": []}
for k in fusion:
    point = (float(k["lon"]), float(k["lat"]), k["rue"])
    version["776"].append(point)
    if k["fusion_incertaine"] == "1":
        o, f_ = osm[k["id_osm"]], kf[k["id_kf"]]
        version["866"].append((float(o["lon"]), float(o["lat"]), adresse_osm(o)))
        version["866"].append((float(f_["lon"]), float(f_["lat"]), f_["rue"]))
    else:
        version["866"].append(point)

# ---------------------------------------------------------------- arrondissements
with open(CONTOURS, encoding="utf-8") as f:
    contours = json.load(f)["features"]
arr_poly = {}
for c in contours:
    g = c["geometry"]
    polys = [g["coordinates"]] if g["type"] == "Polygon" else g["coordinates"]
    arr_poly[int(c["properties"]["c_ar"])] = [[vers_3035(lon, lat) for lon, lat in poly[0]] for poly in polys]
tableau = {int(t["arrondissement"]): t for t in lire(TABLEAU_ARR)}


def arrondissement(lon, lat):
    x, y = vers_3035(lon, lat)
    for num, polys in arr_poly.items():
        if any(dedans(x, y, p) for p in polys):
            return num
    return None


par_arr = {v: Counter() for v in version}
hors_paris = {v: 0 for v in version}
for v, points in version.items():
    for lon, lat, _ in points:
        a = arrondissement(lon, lat)
        if a is None:
            hors_paris[v] += 1
        else:
            par_arr[v][a] += 1

lignes_arr = []
for num in sorted(tableau):
    t = tableau[num]
    surf, pop = float(t["surface_km2"]), float(t["population"])
    l = {"arrondissement": num, "nom": t["nom"], "rive": "gauche" if num in RIVE_GAUCHE else "droite",
         "surface_km2": surf, "population": int(pop)}
    for v in version:
        n = par_arr[v][num]
        l[f"kebabs_{v}"] = n
        l[f"kebabs_km2_{v}"] = round(n / surf, 2)
        l[f"kebabs_10000hab_{v}"] = round(n / pop * 10000, 2)
    lignes_arr.append(l)
with open(SORTIE_CSV, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.DictWriter(f, fieldnames=list(lignes_arr[0].keys()), delimiter=";")
    ecrivain.writeheader()
    ecrivain.writerows(lignes_arr)

# ---------------------------------------------------------------- 1. carreaux
carreaux = lire(CARREAUX)


def vue_carreaux(v):
    nb = sorted((int(c[f"nb_kebabs_{v}"]) for c in carreaux), reverse=True)
    total = sum(nb)
    classes = Counter(min(n, 3) for n in nb)
    top = len(nb) // 10
    return {"carreaux": len(nb), "total": total, "classes": classes, "max": nb[0],
            "top10": top, "part_top10": sum(nb[:top]) / total}


vc = {v: vue_carreaux(v) for v in version}
# carreau(x) le plus fourni (version 776), avec sa rue la plus frequente
maxi = max(int(c["nb_kebabs_776"]) for c in carreaux)
plus_fournis = [c for c in carreaux if int(c["nb_kebabs_776"]) == maxi]


def id_carreau(lon, lat):
    x, y = vers_3035(lon, lat)
    return f"CRS3035RES200mN{int(y // COTE * COTE)}E{int(x // COTE * COTE)}"


rues_par_carreau = {}
for lon, lat, rue in version["776"]:
    if rue:
        rues_par_carreau.setdefault(id_carreau(lon, lat), Counter())[rue_normalisee(rue)] += 1

# ---------------------------------------------------------------- 2. rives
rives = {}
for v in version:
    for rive in ["droite", "gauche"]:
        ls = [l for l in lignes_arr if l["rive"] == rive]
        n = sum(l[f"kebabs_{v}"] for l in ls)
        s = sum(l["surface_km2"] for l in ls)
        p = sum(l["population"] for l in ls)
        rives[(v, rive)] = (n, s, p, n / s, n / p * 10000)

# ---------------------------------------------------------------- 4. axes
axes = {}
avec_adresse = {}
for v, points in version.items():
    c = Counter(rue_normalisee(r) for _, _, r in points if r and rue_normalisee(r))
    axes[v] = c
    avec_adresse[v] = sum(1 for _, _, r in points if r and rue_normalisee(r))

# ---------------------------------------------------------------- ecriture du constat
def fr(x, d=0):
    """Nombre au format francais."""
    s = f"{x:,.{d}f}".replace(",", " ").replace(".", ",")
    return s


def pc(x):
    return fr(100 * x, 1) + " %"


def suffixe(n):
    return "er" if n == 1 else "e"


L = []
L.append("# Étape 2 : premiers constats descriptifs\n")
L.append(f"*Produit par `script_constats.py` le {date.today():%d/%m/%Y}, à partir de la base fusionnée (776 kebabs, "
         "fusion pas encore contrôlée à la main) et des fichiers de l'étape 1, non modifiés. Chaque chiffre est donné "
         "pour la base actuelle (776) et pour le « pire cas » où les 90 fusions incertaines sont défaites (866). "
         "Ces constats décrivent **où** sont les kebabs ; ils ne disent pas **pourquoi** (étape 3).*\n")

# 1
L.append("## 1. Vue d'ensemble par carreau de 200 m\n")
L.append(f"Grille : les {fr(vc['776']['carreaux'])} carreaux habités de l'Insee touchant Paris. "
         f"{fr(vc['776']['total'])} kebabs sur 776 (et {fr(vc['866']['total'])} sur 866) y tombent ; "
         "les 2 autres sont dans un carreau sans habitant.\n")
L.append("| Kebabs dans le carreau | Carreaux (776) | Carreaux (866) |")
L.append("|---|---|---|")
for k, lib in [(0, "0"), (1, "1"), (2, "2"), (3, "3 ou plus")]:
    L.append(f"| {lib} | {fr(vc['776']['classes'][k])} ({pc(vc['776']['classes'][k] / vc['776']['carreaux'])}) | "
             f"{fr(vc['866']['classes'][k])} ({pc(vc['866']['classes'][k] / vc['866']['carreaux'])}) |")
L.append("")
L.append(f"- **Concentration** : les 10 % de carreaux les plus fournis ({vc['776']['top10']} carreaux) regroupent "
         f"**{pc(vc['776']['part_top10'])}** des kebabs (pire cas : {pc(vc['866']['part_top10'])}).")
lieux = []
for c in plus_fournis:
    rue = rues_par_carreau.get(c["idcar_200m"], Counter()).most_common(1)
    lieux.append(f"`{c['idcar_200m']}` (commune(s) {c['lcog_geo']}" + (f", surtout {rue[0][0]}" if rue else "") + ")")
L.append(f"- **Carreau(x) le(s) plus fourni(s)** : {maxi} kebabs dans " + " ; ".join(lieux) +
         f". Maximum dans le pire cas : {vc['866']['max']}.\n")

# 2
L.append("## 2. Rive droite / rive gauche\n")
L.append("Rive gauche : 5e, 6e, 7e, 13e, 14e et 15e ; rive droite : les 14 autres arrondissements "
         "(les îles de la Cité et Saint-Louis comptent rive droite, car elles font partie des 1er et 4e).\n")
L.append("| Rive | Kebabs (776) | Surface | Habitants | Kebabs par km² | Kebabs pour 10 000 hab. | Kebabs (866) | par km² (866) | pour 10 000 hab. (866) |")
L.append("|---|---|---|---|---|---|---|---|---|")
for rive in ["droite", "gauche"]:
    n, s, p, dk, dh = rives[("776", rive)]
    n2, _, _, dk2, dh2 = rives[("866", rive)]
    L.append(f"| {rive} | {n} | {fr(s, 1)} km² | {fr(p)} | {fr(dk, 1)} | {fr(dh, 2)} | {n2} | {fr(dk2, 1)} | {fr(dh2, 2)} |")
nd, ng = rives[("776", "droite")][0], rives[("776", "gauche")][0]
L.append("")
L.append(f"La rive droite compte {pc(nd / (nd + ng))} des kebabs rangés dans un arrondissement, "
         f"pour {pc(rives[('776', 'droite')][1] / (rives[('776', 'droite')][1] + rives[('776', 'gauche')][1]))} de la surface "
         f"et {pc(rives[('776', 'droite')][2] / (rives[('776', 'droite')][2] + rives[('776', 'gauche')][2]))} des habitants.\n")

# 3
L.append("## 3. Arrondissements extrêmes\n")
L.append("Chaque kebab est rangé dans l'arrondissement qui contient son point (contours de la Ville de Paris). "
         f"Kebabs hors des contours : {hors_paris['776']} (776) et {hors_paris['866']} (866). Les surfaces et les habitants "
         "viennent du tableau des arrondissements (habitants Insee répartis au prorata, environ 6 % de moins que la population légale).\n")
L.append("| Arr. | Kebabs | par km² | pour 10 000 hab. | Kebabs (866) | par km² (866) | pour 10 000 hab. (866) |")
L.append("|---|---|---|---|---|---|---|")
for l in lignes_arr:
    L.append(f"| {l['arrondissement']}{suffixe(l['arrondissement'])} | {l['kebabs_776']} | {fr(l['kebabs_km2_776'], 1)} | "
             f"{fr(l['kebabs_10000hab_776'], 2)} | {l['kebabs_866']} | {fr(l['kebabs_km2_866'], 1)} | {fr(l['kebabs_10000hab_866'], 2)} |")
L.append("")
for cle, lib in [("kebabs", "nombre de kebabs"), ("kebabs_km2", "kebabs par km²"), ("kebabs_10000hab", "kebabs pour 10 000 habitants")]:
    for v in ["776", "866"]:
        tri = sorted(lignes_arr, key=lambda l: -l[f"{cle}_{v}"])
        haut = ", ".join(f"{l['arrondissement']}{suffixe(l['arrondissement'])}" for l in tri[:3])
        bas = ", ".join(f"{l['arrondissement']}{suffixe(l['arrondissement'])}" for l in tri[-3:][::-1])
        L.append(f"- **{lib.capitalize()}** ({v}) : le plus : {haut} ; le moins : {bas}.")
L.append("")

# 4
L.append("## 4. Axes de concentration\n")
L.append(f"Voies qui comptent le plus de kebabs, d'après leur adresse (numéro retiré, abréviations harmonisées). "
         f"Seuls les kebabs qui ont une adresse sont comptés : {avec_adresse['776']} sur 776 "
         f"({avec_adresse['866']} sur 866) ; les kebabs présents seulement dans OpenStreetMap n'en ont souvent pas.\n")
L.append("| Voie | Kebabs (776) | Kebabs (866) |")
L.append("|---|---|---|")
for rue, n in axes["776"].most_common(15):
    L.append(f"| {rue} | {n} | {axes['866'][rue]} |")
L.append("")

# limites
L.append("## Limites\n")
L.append("- **Fusion non contrôlée** : la base de 776 kebabs dépend de 90 fusions incertaines, pas encore vérifiées à la main ; "
         "les chiffres du « pire cas » (866) encadrent l'effet de ce contrôle.")
L.append("- **Kebabs fermés ou absents** : les sources peuvent contenir des établissements fermés, et oublier des kebabs non répertoriés.")
L.append("- **Rives** : elles sont définies par arrondissement, ce qui range les îles de la Cité et Saint-Louis rive droite.")
L.append("- **Habitants** : ceux de l'Insee (2021, ménages fiscaux, répartis au prorata), environ 6 % sous la population légale ; "
         "les kebabs pour 10 000 habitants sont donc un peu surestimés, surtout dans le 5e et le 6e.")
L.append("- **Surfaces** : celles du 12e et du 16e incluent les bois de Vincennes et de Boulogne, ce qui abaisse leurs kebabs par km².")
L.append("- **Axes** : le comptage par voie dépend de l'écriture des adresses ; une même voie mal orthographiée peut être comptée deux fois, "
         "et un long boulevard compte plus de kebabs qu'une petite rue simplement parce qu'il est plus long.")
L.append("- **Description seulement** : ces constats ne testent aucune hypothèse et n'expliquent rien ; les liens avec la population, "
         "les revenus et les gares sont l'objet de l'étape 3.")

with open(SORTIE_MD, "w", encoding="utf-8") as f:
    f.write("\n".join(L) + "\n")

print("constats_etape2.md et kebabs_par_arrondissement.csv ecrits")
print("Kebabs ranges dans un arrondissement :", {v: sum(par_arr[v].values()) for v in version},
      "| hors contours :", hors_paris)
