# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Tirage d'un echantillon de fusions incertaines a controler a la main

Entree  : ../donnee fusionner/kebabs_fusion.csv   (jamais modifie)
Sortie  : echantillon_fusions.csv                 (dans ce dossier)

On tire au hasard 30 des fusions de la regle "distance_15m" (noms
differents, a moins de 15 m). La graine du hasard est fixee : relancer le
script redonne exactement le meme echantillon. Les colonnes verdict et
commentaire sont laissees vides, a remplir a la main (voir README.md).

N'utilise que des modules fournis avec Python.
"""

import csv
import os
import random

DOSSIER = os.path.dirname(os.path.abspath(__file__))
ENTREE = os.path.join(DOSSIER, "..", "donnee fusionner", "kebabs_fusion.csv")
SORTIE = os.path.join(DOSSIER, "echantillon_fusions.csv")

GRAINE = 2026        # graine fixe du tirage au sort
TAILLE = 30          # nombre de fusions a controler

with open(ENTREE, encoding="utf-8-sig", newline="") as f:
    fusions = list(csv.DictReader(f, delimiter=";"))

incertaines = [l for l in fusions
               if l["regle_fusion"] == "distance_15m" and l["fusion_incertaine"] == "1"]
# on trie avant de tirer, pour que le tirage ne depende pas de l'ordre du fichier
incertaines.sort(key=lambda l: int(l["id_fusion"]))
print("Fusions incertaines (distance_15m) :", len(incertaines))

echantillon = random.Random(GRAINE).sample(incertaines, TAILLE)
echantillon.sort(key=lambda l: int(l["id_fusion"]))

colonnes = ["id_fusion", "nom_osm", "nom_kf", "rue", "cp", "distance_m", "lon", "lat",
            "lien_carte", "verdict", "commentaire"]
with open(SORTIE, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.writer(f, delimiter=";")
    ecrivain.writerow(colonnes)
    for l in echantillon:
        lien = f"https://www.google.com/maps/search/?api=1&query={l['lat']},{l['lon']}"
        ecrivain.writerow([l["id_fusion"], l["nom_osm"], l["nom_kf"], l["rue"], l["cp"],
                           l["distance_m"], l["lon"], l["lat"], lien, "", ""])

print("echantillon_fusions.csv :", len(echantillon), "fusions a controler")
