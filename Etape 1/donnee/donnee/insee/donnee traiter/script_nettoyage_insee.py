# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Nettoyage des donnees carroyees de l'Insee : carreaux de 200 m de Paris

Entree  : ../donnee brute/Filosofi2021_carreaux_200m_csv.zip  (jamais modifie,
          lu directement dans le zip, sans le decompresser)
Sortie  : carreaux_paris_200m.csv (dans ce dossier)

Etapes :
  1. on garde les carreaux dont lcog_geo contient au moins une commune de
     Paris (codes Insee 75101 a 75120)
  2. a_cheval = 1 si le carreau touche aussi une commune hors de Paris ; ces
     carreaux sont gardes en entier (population non reduite)
  3. on calcule le centre du carreau a partir de son identifiant
     (CRS3035RES200mN<nord>E<est>, coin sud-ouest en EPSG:3035) : x, y en
     metres (EPSG:3035) et lon, lat (WGS84 / ETRS89), avec la projection
     azimutale equivalente de Lambert (LAEA) ecrite en Python
  4. on garde les colonnes utiles aux hypotheses
  5. on ajoute 5 taux (formules dans limites_nettoyage_insee.md) ; une
     division par zero donne une case vide, jamais 0

N'utilise que des modules fournis avec Python.
"""

import csv
import io
import math
import os
import re
import zipfile

DOSSIER = os.path.dirname(os.path.abspath(__file__))
ZIP = os.path.join(DOSSIER, "..", "donnee brute", "Filosofi2021_carreaux_200m_csv.zip")
CSV_METROPOLE = "carreaux_200m_met.csv"
SORTIE = os.path.join(DOSSIER, "carreaux_paris_200m.csv")

COMMUNES_PARIS = {f"751{n:02d}" for n in range(1, 21)}
COTE = 200  # metres

# ---------------------------------------------------------------- projection LAEA
# EPSG:3035 (ETRS89-extended / LAEA Europe), ellipsoide GRS80
# Formules : IOGP, Guidance Note 7-2, methode EPSG 9820
A = 6378137.0
F = 1 / 298.257222101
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
    """lon, lat en degres -> x (est), y (nord) en metres EPSG:3035."""
    phi, lam = math.radians(lat), math.radians(lon)
    beta = math.asin(_q(phi) / QP)
    b = RQ * math.sqrt(2 / (1 + math.sin(BETA0) * math.sin(beta)
                            + math.cos(BETA0) * math.cos(beta) * math.cos(lam - LAM0)))
    x = FE + b * D * math.cos(beta) * math.sin(lam - LAM0)
    y = FN + (b / D) * (math.cos(BETA0) * math.sin(beta)
                        - math.sin(BETA0) * math.cos(beta) * math.cos(lam - LAM0))
    return x, y


def depuis_3035(x, y):
    """x (est), y (nord) en metres EPSG:3035 -> lon, lat en degres."""
    dx, dy = x - FE, y - FN
    rho = math.sqrt((dx / D) ** 2 + (D * dy) ** 2)
    c = 2 * math.asin(rho / (2 * RQ))
    beta = math.asin(math.cos(c) * math.sin(BETA0) + (D * dy * math.sin(c) * math.cos(BETA0)) / rho)
    lam = LAM0 + math.atan2(dx * math.sin(c),
                            D * rho * math.cos(BETA0) * math.cos(c) - D * D * dy * math.sin(BETA0) * math.sin(c))
    e4, e6 = E2 * E2, E2 * E2 * E2
    phi = (beta + (E2 / 3 + 31 * e4 / 180 + 517 * e6 / 5040) * math.sin(2 * beta)
           + (23 * e4 / 360 + 251 * e6 / 3780) * math.sin(4 * beta)
           + (761 * e6 / 45360) * math.sin(6 * beta))
    return math.degrees(lam), math.degrees(phi)


# Validation sur l'exemple officiel de l'IOGP (50 N, 5 E -> 3962799.45 E, 2999718.85 N)
_x, _y = vers_3035(5, 50)
assert abs(_x - 3962799.45) < 0.01 and abs(_y - 2999718.85) < 0.01, (_x, _y)
_lon, _lat = depuis_3035(3962799.45, 2999718.85)
# tolerance 1e-6 degre (environ 10 cm) : l'exemple officiel est arrondi au centimetre
assert abs(_lon - 5) < 1e-6 and abs(_lat - 50) < 1e-6, (_lon, _lat)


# ---------------------------------------------------------------- fonctions
def nombre(texte):
    return float(texte) if texte != "" else 0.0


def division(a, b):
    """a / b arrondi, ou case vide si b vaut 0."""
    return round(a / b, 4) if b > 0 else ""


# ---------------------------------------------------------------- lecture et filtre
lignes = []
with zipfile.ZipFile(ZIP) as z:
    with z.open(CSV_METROPOLE) as brut:
        lecteur = csv.DictReader(io.TextIOWrapper(brut, encoding="utf-8-sig", newline=""))
        nb_france = 0
        for c in lecteur:
            nb_france += 1
            communes = c["lcog_geo"].split(",")
            if not COMMUNES_PARIS.intersection(communes):
                continue
            m = re.fullmatch(r"CRS3035RES200mN(\d+)E(\d+)", c["idcar_200m"])
            y = int(m.group(1)) + COTE / 2      # centre du carreau
            x = int(m.group(2)) + COTE / 2
            lon, lat = depuis_3035(x, y)
            ind, men = nombre(c["ind"]), nombre(c["men"])
            moins_25 = sum(nombre(c[k]) for k in ["ind_0_3", "ind_4_5", "ind_6_10", "ind_11_17", "ind_18_24"])
            ligne = {
                "idcar_200m": c["idcar_200m"],
                "x_3035": x, "y_3035": y,
                "lon": round(lon, 6), "lat": round(lat, 6),
                "lcog_geo": c["lcog_geo"],
                "a_cheval": 0 if set(communes) <= COMMUNES_PARIS else 1,
                "valeurs_estimees": c["i_est_200"],
            }
            for k in ["ind", "men", "men_pauv", "ind_snv", "log_soc", "men_coll", "men_prop",
                      "ind_0_3", "ind_4_5", "ind_6_10", "ind_11_17", "ind_18_24", "ind_25_39",
                      "ind_40_54", "ind_55_64", "ind_65_79", "ind_80p", "ind_inc"]:
                ligne[k] = c[k]
            ligne.update({
                "part_18_24": division(nombre(c["ind_18_24"]), ind),
                "part_moins_25": division(moins_25, ind),
                "part_log_soc": division(nombre(c["log_soc"]), men),
                "taux_pauvrete": division(nombre(c["men_pauv"]), men),
                "niveau_vie_moyen": division(nombre(c["ind_snv"]), ind),
            })
            lignes.append(ligne)

lignes.sort(key=lambda l: l["idcar_200m"])

# ---------------------------------------------------------------- ecriture
with open(SORTIE, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.DictWriter(f, fieldnames=list(lignes[0].keys()), delimiter=";")
    ecrivain.writeheader()
    ecrivain.writerows(lignes)

# ---------------------------------------------------------------- controles
pop = sum(nombre(l["ind"]) for l in lignes)
pop_entiers = sum(nombre(l["ind"]) for l in lignes if l["a_cheval"] == 0)
print("Carreaux en France metropolitaine :", nb_france)
print("carreaux_paris_200m.csv :", len(lignes), "carreaux")
print("  a cheval sur une autre commune :", sum(l["a_cheval"] for l in lignes))
print("  valeurs estimees (i_est_200 = 1) :", sum(1 for l in lignes if l["valeurs_estimees"] == "1"))
print("  population nulle :", sum(1 for l in lignes if nombre(l["ind"]) == 0))
print("  population totale (somme de ind) :", round(pop))
print("  dont carreaux entierement parisiens :", round(pop_entiers))
print("  centres hors du rectangle de Paris :",
      sum(1 for l in lignes if not (48.80 <= l["lat"] <= 48.91 and 2.22 <= l["lon"] <= 2.48)))
