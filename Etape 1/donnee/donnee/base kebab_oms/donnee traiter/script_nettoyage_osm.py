# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Nettoyage des kebabs OpenStreetMap

Entree  : ../donnee brute/osmap_kebabs_brut.json   (jamais modifie)
Sortie  : kebabs_osm_propre.csv                    (dans ce dossier)

Etapes :
  1. on lit chaque lieu du JSON renvoye par Overpass ; pour un polygone
     (way), on prend son centre
  2. on garde : identifiant OSM, nom, cuisine, type de lieu, adresse
     (numero, rue, code postal : etiquettes addr:*, sinon contact:*),
     coordonnees, date de verification sur OSM, numero SIRET
  3. on corrige les espaces en trop (noms, rues) et les rues ecrites tout en
     minuscules ; on n'invente aucune information et on ne geocode pas
  4. sans_nom = 1 si le lieu n'a pas de nom
  5. doublon_possible = 1 si un autre lieu porte le meme nom a moins de
     50 m (le premier rencontre n'est pas marque)
  6. on retire les 13 lieux exclus (liste et motifs ci-dessous, detailles
     dans README.md) : decision de l'utilisateur du 8 novembre 2026

N'utilise que des modules fournis avec Python.
"""

import csv
import json
import math
import os
import re

DOSSIER = os.path.dirname(os.path.abspath(__file__))
ENTREE = os.path.join(DOSSIER, "..", "donnee brute", "osmap_kebabs_brut.json")
SORTIE = os.path.join(DOSSIER, "kebabs_osm_propre.csv")

# Les 13 lieux exclus, avec leur motif (voir README.md)
A_EXCLURE = {
    "node2917495127": "doublon de Baba Bey (meme nom, a 9 m)",
    "node9695226052": "doublon de Les delices d'amour (meme nom, a 10 m)",
    "node9833263598": "doublon de Baran (meme nom, a 4 m)",
    "node7028008453": "salon de coiffure (shop=hairdresser), pas un restaurant",
    "node3685624329": "creperie : le kebab n'est pas la cuisine principale",
    "node9434732111": "restaurant italien : le kebab n'est pas la cuisine principale",
    "node702534426": "restaurant libanais (shawarma), pas un kebab",
    "node13910783778": "restaurant libanais (shawarma), pas un kebab",
    "node14073432370": "restaurant libanais (shawarma), pas un kebab",
    "node13048241365": "shawarma et falafel, pas un kebab",
    "node5183064775": "motif non documente dans l'ancien nettoyage ; exclu sur decision de l'utilisateur (a revoir)",
    "node5619872223": "motif non documente dans l'ancien nettoyage ; exclu sur decision de l'utilisateur (a revoir)",
    "node12118282237": "motif non documente dans l'ancien nettoyage ; exclu sur decision de l'utilisateur (a revoir)",
}


def propre(texte):
    """Retire les espaces en trop ; renvoie '' si l'information manque."""
    return re.sub(r"\s+", " ", texte or "").strip()


def rue_propre(rue):
    """Met une majuscule au debut si la rue est ecrite tout en minuscules."""
    rue = propre(rue)
    if rue and rue == rue.lower():
        rue = rue[:1].upper() + rue[1:]
    return rue


def distance_m(a, b):
    """Distance approximative en metres entre deux points (lat, lon)."""
    x = math.radians(b[1] - a[1]) * math.cos(math.radians((a[0] + b[0]) / 2))
    y = math.radians(b[0] - a[0])
    return 6371000 * math.hypot(x, y)


# ---------------------------------------------------------------- 1. lecture
with open(ENTREE, encoding="utf-8") as f:
    brut = json.load(f)
elements = brut["elements"]
print("Lieux dans le JSON :", len(elements))
print("Date de la base OSM :", brut["osm3s"]["timestamp_osm_base"])

# ---------------------------------------------------------------- 2 a 4
lignes = []
for e in elements:
    t = e.get("tags", {})
    lat = e.get("lat") or e.get("center", {}).get("lat")
    lon = e.get("lon") or e.get("center", {}).get("lon")
    nom = propre(t.get("name"))
    lignes.append({
        "id_osm": e["type"] + str(e["id"]),
        "nom": nom,
        "sans_nom": 0 if nom else 1,
        "cuisine": propre(t.get("cuisine")).replace(";", " / "),
        "type_lieu": t.get("amenity") or t.get("shop") or "",
        "numero": propre(t.get("addr:housenumber") or t.get("contact:housenumber")),
        "rue": rue_propre(t.get("addr:street") or t.get("contact:street")),
        "cp": propre(t.get("addr:postcode") or t.get("contact:postcode")),
        "lon": lon,
        "lat": lat,
        "date_verif_osm": t.get("check_date") or t.get("survey:date") or "",
        "siret": propre(t.get("ref:FR:SIRET")),
    })

# ---------------------------------------------------------------- 5. doublons
for i, ligne in enumerate(lignes):
    ligne["doublon_possible"] = 0
    if not ligne["nom"]:
        continue
    for autre in lignes[:i]:
        if (autre["nom"].lower() == ligne["nom"].lower()
                and distance_m((ligne["lat"], ligne["lon"]), (autre["lat"], autre["lon"])) < 50):
            ligne["doublon_possible"] = 1
            break

# ---------------------------------------------------------------- 6. exclusions
exclus = [l for l in lignes if l["id_osm"] in A_EXCLURE]
for l in exclus:
    print("Exclu :", l["nom"], "-", A_EXCLURE[l["id_osm"]])
lignes = [l for l in lignes if l["id_osm"] not in A_EXCLURE]

# ---------------------------------------------------------------- ecriture
colonnes = ["id_osm", "nom", "sans_nom", "cuisine", "type_lieu", "numero", "rue",
            "cp", "lon", "lat", "date_verif_osm", "siret", "doublon_possible"]
with open(SORTIE, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.DictWriter(f, fieldnames=colonnes, delimiter=";")
    ecrivain.writeheader()
    ecrivain.writerows(lignes)

# ---------------------------------------------------------------- bilan
print()
print("kebabs_osm_propre.csv :", len(lignes), "lieux")
print("  polygones (centre)   :", sum(1 for e in elements if e["type"] != "node"))
print("  sans nom             :", sum(l["sans_nom"] for l in lignes))
print("  sans rue             :", sum(1 for l in lignes if not l["rue"]))
print("  avec numero et rue   :", sum(1 for l in lignes if l["rue"] and l["numero"]))
print("  avec code postal     :", sum(1 for l in lignes if l["cp"]))
print("  sans type de lieu    :", sum(1 for l in lignes if not l["type_lieu"]))
print("  date de verification :", sum(1 for l in lignes if l["date_verif_osm"]))
print("  doublons possibles   :", sum(l["doublon_possible"] for l in lignes))
print("  lieux exclus         :", len(exclus))
manquants = set(A_EXCLURE) - {l["id_osm"] for l in exclus}
if manquants:
    print("Attention, identifiants a exclure absents du JSON :", manquants)
