# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Tableau des 20 arrondissements : surface, population et profil des habitants

Entrees : ../donnee brute/arrondissements_brut.geojson        (contours, jamais modifie)
          ../donnee brute/populations_officielles_brut.json   (controle, jamais modifie)
          ../../insee/donnee traiter/carreaux_paris_200m.csv  (carreaux Insee de 200 m)
Sortie  : arrondissements_paris_propre.csv (dans ce dossier, 20 lignes)

Etapes :
  1. surface de chaque arrondissement calculee depuis son contour, en
     projection EPSG:3035 (LAEA, projection a surfaces exactes), et comparee
     a la surface fournie par la Ville de Paris
  2. chaque carreau Insee est partage entre les arrondissements AU PRORATA
     DE SA SURFACE : on calcule quelle part du carre de 200 m tombe dans
     chaque arrondissement (decoupage du contour par le carre, algorithme de
     Sutherland-Hodgman) et on lui attribue la meme part de ses habitants,
     menages, revenus, etc. La part hors de Paris n'est comptee nulle part.
     Hypothese : les habitants sont repartis uniformement dans le carreau.
  3. par arrondissement : somme ponderee des habitants, densite, niveau de vie moyen,
     taux de pauvrete, part des moins de 25 ans, part de logements sociaux,
     rang de densite
  4. controles : part de chaque carreau comptee au plus une fois, population
     comptee hors de Paris, comparaison a la population officielle (ecart
     signale, non corrige)

N'utilise que des modules fournis avec Python.
"""

import csv
import json
import math
import os

DOSSIER = os.path.dirname(os.path.abspath(__file__))
CONTOURS = os.path.join(DOSSIER, "..", "donnee brute", "arrondissements_brut.geojson")
POP_OFF = os.path.join(DOSSIER, "..", "donnee brute", "populations_officielles_brut.json")
CARREAUX = os.path.join(DOSSIER, "..", "..", "insee", "donnee traiter", "carreaux_paris_200m.csv")
SORTIE = os.path.join(DOSSIER, "arrondissements_paris_propre.csv")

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


# ---------------------------------------------------------------- geometrie
def anneaux(geometrie):
    """Liste des anneaux exterieurs (avec leurs trous) d'un Polygon ou MultiPolygon."""
    if geometrie["type"] == "Polygon":
        return [geometrie["coordinates"]]
    return geometrie["coordinates"]


def aire(anneau_xy):
    """Aire d'un anneau (formule du lacet), en unites du plan au carre."""
    s = 0.0
    for (x1, y1), (x2, y2) in zip(anneau_xy, anneau_xy[1:] + anneau_xy[:1]):
        s += x1 * y2 - x2 * y1
    return abs(s) / 2


def dedans(x, y, anneau_xy):
    """Vrai si le point (x, y) est dans l'anneau (methode du rayon)."""
    resultat = False
    n = len(anneau_xy)
    for i in range(n):
        x1, y1 = anneau_xy[i]
        x2, y2 = anneau_xy[(i + 1) % n]
        if (y1 > y) != (y2 > y) and x < x1 + (y - y1) * (x2 - x1) / (y2 - y1):
            resultat = not resultat
    return resultat


def decoupe(sujet, xmin, ymin, xmax, ymax):
    """Partie du polygone 'sujet' situee dans le carre (Sutherland-Hodgman :
    le carre, convexe, decoupe le polygone, qui peut etre concave)."""
    def couper(points, dedans_, inter):
        sortie = []
        for i, cour in enumerate(points):
            prec = points[i - 1]
            if dedans_(cour):
                if not dedans_(prec):
                    sortie.append(inter(prec, cour))
                sortie.append(cour)
            elif dedans_(prec):
                sortie.append(inter(prec, cour))
        return sortie

    def sur_x(a, b, x):
        return (x, a[1] + (b[1] - a[1]) * (x - a[0]) / (b[0] - a[0]))

    def sur_y(a, b, y):
        return (a[0] + (b[0] - a[0]) * (y - a[1]) / (b[1] - a[1]), y)

    pts = list(sujet)
    for dedans_, inter in [
        (lambda q: q[0] >= xmin, lambda a, b: sur_x(a, b, xmin)),
        (lambda q: q[0] <= xmax, lambda a, b: sur_x(a, b, xmax)),
        (lambda q: q[1] >= ymin, lambda a, b: sur_y(a, b, ymin)),
        (lambda q: q[1] <= ymax, lambda a, b: sur_y(a, b, ymax)),
    ]:
        if not pts:
            break
        pts = couper(pts, dedans_, inter)
    return pts


def part_dans(poly_xy, x, y, demi=100.0):
    """Part (0 a 1) du carre de 200 m centre en (x, y) situee dans le polygone (avec ses trous)."""
    xmin, ymin, xmax, ymax = x - demi, y - demi, x + demi, y + demi
    a = aire(decoupe(poly_xy[0], xmin, ymin, xmax, ymax) or [(0, 0)])
    for trou in poly_xy[1:]:
        a -= aire(decoupe(trou, xmin, ymin, xmax, ymax) or [(0, 0)])
    return a / ((2 * demi) ** 2)


def nombre(t):
    return float(t) if t not in ("", None) else 0.0


def division(a, b):
    return round(a / b, 4) if b > 0 else ""


# ---------------------------------------------------------------- 1. contours et surfaces
with open(CONTOURS, encoding="utf-8") as f:
    contours = json.load(f)["features"]

arrondissements = []
for c in contours:
    p = c["properties"]
    polygones = []
    surface_m2 = 0.0
    for poly in anneaux(c["geometry"]):
        poly_xy = [[vers_3035(lon, lat) for lon, lat in anneau] for anneau in poly]
        polygones.append(poly_xy)
        surface_m2 += aire(poly_xy[0]) - sum(aire(trou) for trou in poly_xy[1:])
    arrondissements.append({"num": int(p["c_ar"]), "code": str(p["c_arinsee"]),
                            "nom": p["l_aroff"], "polygones": polygones,
                            "surface_km2": surface_m2 / 1e6,
                            "surface_officielle_km2": p["surface"] / 1e6,
                            "carreaux": []})
arrondissements.sort(key=lambda a: a["num"])

# ---------------------------------------------------------------- 2. affectation des carreaux
with open(CARREAUX, encoding="utf-8-sig", newline="") as f:
    carreaux = list(csv.DictReader(f, delimiter=";"))

# rectangle englobant de chaque arrondissement, pour ne tester que les carreaux proches
for a in arrondissements:
    xs = [px for poly in a["polygones"] for px, _ in poly[0]]
    ys = [py for poly in a["polygones"] for _, py in poly[0]]
    a["boite"] = (min(xs) - 100, min(ys) - 100, max(xs) + 100, max(ys) + 100)

part_totale = {}      # part de chaque carreau comptee dans Paris (somme sur les arrondissements)
for car in carreaux:
    x, y = float(car["x_3035"]), float(car["y_3035"])
    total = 0.0
    for a in arrondissements:
        bx0, by0, bx1, by1 = a["boite"]
        if not (bx0 <= x <= bx1 and by0 <= y <= by1):
            continue
        part = sum(part_dans(poly, x, y) for poly in a["polygones"])
        if part > 1e-9:
            a["carreaux"].append((car, part))
            total += part
    part_totale[car["idcar_200m"]] = total
non_affectes = [c for c in carreaux if part_totale[c["idcar_200m"]] <= 1e-9]

# ---------------------------------------------------------------- 3. indicateurs
with open(POP_OFF, encoding="utf-8") as f:
    pop_officielle = {d["code"]: d["population"] for d in json.load(f)}

lignes = []
for a in arrondissements:
    cs = a["carreaux"]
    s = lambda k: sum(nombre(c[k]) * part for c, part in cs)     # somme ponderee par la part de surface
    ind, men = s("ind"), s("men")
    moins_25 = sum(s(k) for k in ["ind_0_3", "ind_4_5", "ind_6_10", "ind_11_17", "ind_18_24"])
    lignes.append({
        "arrondissement": a["num"], "code_insee": a["code"], "nom": a["nom"],
        "surface_km2": round(a["surface_km2"], 3),
        "nb_carreaux": len(cs),                       # carreaux dont une partie est dans l'arrondissement
        "population": round(ind),
        "densite_hab_km2": round(ind / a["surface_km2"]),
        "niveau_vie_moyen": division(s("ind_snv"), ind),
        "taux_pauvrete": division(s("men_pauv"), men),
        "part_moins_25": division(moins_25, ind),
        "part_log_soc": division(s("log_soc"), men),
        "population_officielle": pop_officielle.get(a["code"], ""),
    })
for rang, l in enumerate(sorted(lignes, key=lambda l: -l["densite_hab_km2"]), start=1):
    l["rang_densite"] = rang

with open(SORTIE, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.DictWriter(f, fieldnames=list(lignes[0].keys()), delimiter=";")
    ecrivain.writeheader()
    ecrivain.writerows(lignes)

# ---------------------------------------------------------------- 4. controles
print("arrondissements_paris_propre.csv :", len(lignes), "arrondissements")
pop_tous = sum(nombre(c["ind"]) for c in carreaux)
pop_paris = sum(nombre(c["ind"]) * part_totale[c["idcar_200m"]] for c in carreaux)
print("Carreaux :", len(carreaux), "| entierement dans Paris :",
      sum(1 for v in part_totale.values() if v > 0.999),
      "| en partie :", sum(1 for v in part_totale.values() if 1e-9 < v <= 0.999),
      "| aucune partie dans Paris :", len(non_affectes))
print("Part maximale d'un carreau comptee dans Paris :", round(max(part_totale.values()), 6), "(doit etre <= 1)")
print("Habitants des carreaux :", round(pop_tous), "| comptes dans Paris :", round(pop_paris),
      "| comptes hors de Paris :", round(pop_tous - pop_paris))
print("Population des 20 arrondissements :", sum(l["population"] for l in lignes),
      "| population officielle :", sum(pop_officielle.values()))
print("num | surface calculee / officielle (km2) | population / officielle (ecart) | densite | niveau de vie")
for l, a in zip(lignes, arrondissements):
    po = l["population_officielle"]
    ecart = f"{(l['population'] - po) / po * 100:+.1f} %" if po else "-"
    print(f"{l['arrondissement']:>2} | {l['surface_km2']:.3f} / {a['surface_officielle_km2']:.3f} | "
          f"{l['population']} / {po} ({ecart}) | {l['densite_hab_km2']} (rang {l['rang_densite']}) | {l['niveau_vie_moyen']}")
