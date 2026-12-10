# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Nettoyage des gares de voyageurs SNCF : on garde les gares de Paris

Entree  : ../donnee brute/gares_france_brut.csv   (jamais modifie)
Sortie  : gares_paris_propre.csv                  (dans ce dossier)

Etapes :
  1. on garde les gares dont le code Insee est celui d'un arrondissement de
     Paris (75101 a 75120)
  2. on separe la position geographique ("lat, lon") en deux colonnes
  3. on deduit l'arrondissement du code Insee (75113 -> 13)
  4. grande_gare = 1 pour les 7 grandes gares parisiennes, liste fixee a
     l'avance (avant d'analyser les kebabs) et reperee par le nom exact
     de la gare dans le fichier SNCF
  5. on verifie qu'il n'y a qu'une ligne par gare et que les 7 grandes
     gares sont toutes trouvees

N'utilise que des modules fournis avec Python.
"""

import csv
import os

DOSSIER = os.path.dirname(os.path.abspath(__file__))
ENTREE = os.path.join(DOSSIER, "..", "donnee brute", "gares_france_brut.csv")
SORTIE = os.path.join(DOSSIER, "gares_paris_propre.csv")

# Les 7 grandes gares, avec leur nom exact dans le fichier SNCF
GRANDES_GARES = {
    "Paris Gare du Nord",                         # Gare du Nord
    "Paris Est",                                  # Gare de l'Est
    "Paris Gare de Lyon",                         # Gare de Lyon
    "Paris Austerlitz",                           # Gare d'Austerlitz
    "Paris Montparnasse",                         # Gare Montparnasse
    "Paris Saint-Lazare",                         # Gare Saint-Lazare
    "Paris Bercy Bourgogne - Pays d'Auvergne",    # Gare de Bercy
}

# ---------------------------------------------------------------- lecture
with open(ENTREE, encoding="utf-8-sig", newline="") as f:
    gares = list(csv.DictReader(f, delimiter=";"))
print("Gares en France :", len(gares))

# ---------------------------------------------------------------- 1 a 4
lignes = []
for g in gares:
    insee = g["codeinsee"].strip()
    if not (insee.startswith("751") and 1 <= int(insee[3:]) <= 20):
        continue
    lat, lon = [float(x) for x in g["position_geographique"].split(",")]
    lignes.append({
        "id_gare": g["id"],
        "codes_uic": g["codes_uic"],
        "nom": g["nom"].strip(),
        "lon": lon,
        "lat": lat,
        "code_insee": insee,
        "arrondissement": int(insee[3:]),
        "segment_drg": g["segment_drg"],
        "grande_gare": 1 if g["nom"].strip() in GRANDES_GARES else 0,
    })
lignes.sort(key=lambda l: l["nom"])

# ---------------------------------------------------------------- 5. controles
noms = [l["nom"] for l in lignes]
doublons = sorted({n for n in noms if noms.count(n) > 1})
manquantes = sorted(GRANDES_GARES - set(noms))
if doublons:
    print("Attention, gares presentes plusieurs fois :", doublons)
if manquantes:
    print("Attention, grandes gares introuvables :", manquantes)

# ---------------------------------------------------------------- ecriture
colonnes = ["id_gare", "codes_uic", "nom", "lon", "lat", "code_insee",
            "arrondissement", "segment_drg", "grande_gare"]
with open(SORTIE, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.DictWriter(f, fieldnames=colonnes, delimiter=";")
    ecrivain.writeheader()
    ecrivain.writerows(lignes)

# ---------------------------------------------------------------- bilan
print()
print("gares_paris_propre.csv :", len(lignes), "gares")
print("  grandes gares        :", sum(l["grande_gare"] for l in lignes))
print("  segment A (national) :", sum(1 for l in lignes if "A" in l["segment_drg"]))
print("  arrondissements      :", len({l["arrondissement"] for l in lignes}))
print("  gares en double      :", len(doublons))
print("  grandes gares manquantes :", len(manquantes))
