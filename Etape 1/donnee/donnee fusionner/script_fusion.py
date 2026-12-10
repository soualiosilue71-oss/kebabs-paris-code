# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Fusion des kebabs OpenStreetMap et kebab-frites.com

Entrees : ../donnee/base kebab_oms/donnee traiter/kebabs_osm_propre.csv
          ../donnee/base_kebab_frite/donnee traiter/kebabfrites_propre.csv
Sortie  : kebabs_fusion.csv (dans ce dossier)

Regles (celles de l'ancienne fusion, fixees avant de regarder les resultats) :
  1. "nom"          : noms ressemblants et distance < 50 m -> fusion sure
  2. "distance_15m" : noms differents mais distance < 15 m -> fusion incertaine
  3. "nom_rue"      : noms ressemblants, meme rue (le lieu OSM doit avoir une
                      rue) et distance < 200 m -> fusion incertaine
  4. une fiche kebab-frites sans position precise (precis = 0) ne fusionne
     que par le nom (regles 1 et 3), jamais par la seule distance (regle 2)
  5. appariement 1 a 1 : chaque lieu n'est utilise qu'une fois ; les regles
     sont appliquees dans l'ordre 1, 2, 3 et, dans chaque regle, les paires
     les plus proches passent d'abord
  6. aucun doublon n'est retire : ils restent signales (doublon_possible)

Distances : formule de haversine (sphere de rayon 6 371 km), en metres.
Position d'un kebab fusionne : celle de kebab-frites si precis = 1, sinon
celle d'OSM (colonne source_position).

N'utilise que des modules fournis avec Python.
"""

import csv
import math
import os
import re
import unicodedata
from difflib import SequenceMatcher

DOSSIER = os.path.dirname(os.path.abspath(__file__))
OSM = os.path.join(DOSSIER, "..", "donnee", "base kebab_oms", "donnee traiter", "kebabs_osm_propre.csv")
KF = os.path.join(DOSSIER, "..", "donnee", "base_kebab_frite", "donnee traiter", "kebabfrites_propre.csv")
SORTIE = os.path.join(DOSSIER, "kebabs_fusion.csv")

# ---------------------------------------------------------------- constantes
SEUIL_NOM = 0.8          # similarite minimale de deux noms (difflib, de 0 a 1)
SEUIL_RUE = 0.9          # similarite minimale de deux noms de rue
DIST_NOM = 50            # metres, regle 1
DIST_PROCHE = 15         # metres, regle 2
DIST_NOM_RUE = 200       # metres, regle 3
# mots trop generaux, retires des noms avant de les comparer
MOTS_GENERIQUES = {"kebab", "kebap", "doner", "restaurant", "resto", "snack",
                   "grill", "le", "la", "les", "l", "chez", "au", "aux", "de",
                   "du", "des", "et", "food", "fast", "paris"}
# Limites de Paris (rectangle large) pour verifier les positions
LAT_MIN, LAT_MAX, LON_MIN, LON_MAX = 48.80, 48.91, 2.22, 2.48


# ---------------------------------------------------------------- fonctions
def sans_accents(texte):
    """Minuscules, sans accents, sans ponctuation."""
    texte = unicodedata.normalize("NFKD", texte.lower())
    texte = "".join(c for c in texte if not unicodedata.combining(c))
    return re.sub(r"[^a-z0-9]+", " ", texte).strip()


def nom_normalise(nom):
    """Nom sans accents, sans ponctuation et sans mots generiques."""
    mots = [m for m in sans_accents(nom).split() if m not in MOTS_GENERIQUES]
    return " ".join(mots)


def noms_ressemblants(a, b):
    """Vrai si deux noms (deja normalises) se ressemblent assez."""
    if not a or not b:
        return False
    return SequenceMatcher(None, a, b).ratio() >= SEUIL_NOM


def rue_normalisee(rue):
    """Nom de rue sans numero, sans accents ni ponctuation."""
    rue = sans_accents(rue)
    return re.sub(r"^\d+\s*(bis|ter)?\s*", "", rue).strip()


def distance_m(lat1, lon1, lat2, lon2):
    """Distance en metres (formule de haversine)."""
    p1, p2 = math.radians(lat1), math.radians(lat2)
    dp, dl = p2 - p1, math.radians(lon2 - lon1)
    a = math.sin(dp / 2) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2) ** 2
    return 2 * 6371000 * math.asin(math.sqrt(a))


def lire(chemin):
    with open(chemin, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f, delimiter=";"))


# ---------------------------------------------------------------- lecture
osm = lire(OSM)
kf = lire(KF)
print("Lieux OSM :", len(osm), "| fiches kebab-frites :", len(kf))
for o in osm:
    o["_nom"] = nom_normalise(o["nom"])
    o["_rue"] = rue_normalisee(o["rue"])
    o["_lat"], o["_lon"] = float(o["lat"]), float(o["lon"])
for k in kf:
    k["_nom"] = nom_normalise(k["nom"])
    k["_rue"] = rue_normalisee(k["rue"])
    k["_lat"], k["_lon"] = float(k["lat"]), float(k["lon"])

# ---------------------------------------------------------------- paires candidates
paires = {"nom": [], "distance_15m": [], "nom_rue": []}
for o in osm:
    for k in kf:
        d = distance_m(o["_lat"], o["_lon"], k["_lat"], k["_lon"])
        if d >= DIST_NOM_RUE:
            continue
        ressemblent = noms_ressemblants(o["_nom"], k["_nom"])
        if ressemblent and d < DIST_NOM:
            paires["nom"].append((d, o["id_osm"], k["id_kf"]))
        if not ressemblent and d < DIST_PROCHE and k["precis"] == "1":
            paires["distance_15m"].append((d, o["id_osm"], k["id_kf"]))
        if (ressemblent and o["_rue"] and k["_rue"]
                and SequenceMatcher(None, o["_rue"], k["_rue"]).ratio() >= SEUIL_RUE):
            paires["nom_rue"].append((d, o["id_osm"], k["id_kf"]))

# ---------------------------------------------------------------- appariement 1 a 1
apparies_osm, apparies_kf, fusions = {}, {}, []
egalites = 0
for regle in ["nom", "distance_15m", "nom_rue"]:
    liste = sorted(paires[regle])
    for i, (d, id_o, id_k) in enumerate(liste):
        if id_o in apparies_osm or id_k in apparies_kf:
            continue
        # egalite : une autre paire libre avec le meme lieu a la meme distance
        if any(abs(d2 - d) < 0.05 and (o2 == id_o or k2 == id_k)
               and o2 not in apparies_osm and k2 not in apparies_kf
               for d2, o2, k2 in liste[i + 1:]):
            egalites += 1
        apparies_osm[id_o] = id_k
        apparies_kf[id_k] = id_o
        fusions.append((id_o, id_k, regle, d))

# ---------------------------------------------------------------- construction
osm_par_id = {o["id_osm"]: o for o in osm}
kf_par_id = {k["id_kf"]: k for k in kf}
lignes = []


def ligne_vide():
    return {c: "" for c in COLONNES}


COLONNES = ["id_fusion", "nom", "nom_osm", "nom_kf", "rue", "cp", "lon", "lat",
            "source_position", "source", "regle_fusion", "fusion_incertaine",
            "distance_m", "id_osm", "id_kf", "cuisine_osm", "note_kf", "nb_avis_kf",
            "precis", "sans_nom", "doublon_possible"]

for id_o, id_k, regle, d in fusions:
    o, k = osm_par_id[id_o], kf_par_id[id_k]
    position_kf = k["precis"] == "1"
    l = ligne_vide()
    l.update({
        "nom": k["nom"] or o["nom"], "nom_osm": o["nom"], "nom_kf": k["nom"],
        "rue": k["rue"], "cp": k["cp_ban"] or k["cp"],
        "lon": k["lon"] if position_kf else o["lon"],
        "lat": k["lat"] if position_kf else o["lat"],
        "source_position": "kebabfrites" if position_kf else "osm",
        "source": "les_deux", "regle_fusion": regle,
        "fusion_incertaine": 0 if regle == "nom" else 1,
        "distance_m": round(d, 1), "id_osm": id_o, "id_kf": id_k,
        "cuisine_osm": o["cuisine"], "note_kf": k["note"], "nb_avis_kf": k["nb_avis"],
        "precis": 1, "sans_nom": o["sans_nom"] if not k["nom"] else 0,
        "doublon_possible": 1 if (o["doublon_possible"] == "1" or k["adresse_partagee"] == "1") else 0,
    })
    lignes.append(l)

for o in osm:
    if o["id_osm"] in apparies_osm:
        continue
    l = ligne_vide()
    rue = " ".join(x for x in [o["numero"], o["rue"]] if x)
    l.update({
        "nom": o["nom"], "nom_osm": o["nom"], "rue": rue, "cp": o["cp"],
        "lon": o["lon"], "lat": o["lat"], "source_position": "osm",
        "source": "osm", "fusion_incertaine": 0, "id_osm": o["id_osm"],
        "cuisine_osm": o["cuisine"], "precis": 1, "sans_nom": o["sans_nom"],
        "doublon_possible": o["doublon_possible"],
    })
    lignes.append(l)

for k in kf:
    if k["id_kf"] in apparies_kf:
        continue
    l = ligne_vide()
    l.update({
        "nom": k["nom"], "nom_kf": k["nom"], "rue": k["rue"], "cp": k["cp_ban"] or k["cp"],
        "lon": k["lon"], "lat": k["lat"], "source_position": "kebabfrites",
        "source": "kebabfrites", "fusion_incertaine": 0, "id_kf": k["id_kf"],
        "note_kf": k["note"], "nb_avis_kf": k["nb_avis"], "precis": k["precis"],
        "sans_nom": 0, "doublon_possible": k["adresse_partagee"],
    })
    lignes.append(l)

# ordre stable : par nom puis par identifiants, et numero de ligne
lignes.sort(key=lambda l: (sans_accents(l["nom"]), l["id_kf"], l["id_osm"]))
for i, l in enumerate(lignes, start=1):
    l["id_fusion"] = i

# ---------------------------------------------------------------- controles
hors_paris = [l for l in lignes
              if not (LAT_MIN <= float(l["lat"]) <= LAT_MAX and LON_MIN <= float(l["lon"]) <= LON_MAX)]
if hors_paris:
    print("Attention, positions hors de Paris :", [l["nom"] for l in hors_paris])

with open(SORTIE, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.DictWriter(f, fieldnames=COLONNES, delimiter=";")
    ecrivain.writeheader()
    ecrivain.writerows(lignes)

# ---------------------------------------------------------------- bilan
compte = lambda cle, val: sum(1 for l in lignes if l[cle] == val)
print()
print("kebabs_fusion.csv :", len(lignes), "kebabs")
print("  les_deux    :", compte("source", "les_deux"))
print("  osm seul    :", compte("source", "osm"))
print("  kf seul     :", compte("source", "kebabfrites"))
for regle in ["nom", "distance_15m", "nom_rue"]:
    print("  regle", regle, ":", compte("regle_fusion", regle))
print("  fusions incertaines :", compte("fusion_incertaine", 1))
print("  egalites de distance signalees :", egalites)
print("  doublons possibles  :", compte("doublon_possible", 1) + compte("doublon_possible", "1"))
print("  sans nom            :", compte("sans_nom", "1") + compte("sans_nom", 1))
print("  position non precise (kf, milieu de rue) :", compte("precis", "0"))
print("  positions hors de Paris :", len(hors_paris))
