# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Collecte des contours des 20 arrondissements de Paris

Source : Paris Open Data, jeu "Arrondissements" (Direction de l'Urbanisme,
         Ville de Paris), licence ODbL
Sorties (dans ce dossier) :
  arrondissements_brut.geojson -> le fichier tel que recu
  source.txt                   -> URL, date, version, taille, empreinte SHA-256
"""

import hashlib
import json
import os
import urllib.request
from datetime import datetime, timezone

try:
    import truststore
    truststore.inject_into_ssl()
except ImportError:
    pass

DOSSIER = os.path.dirname(os.path.abspath(__file__))
JEU = "https://opendata.paris.fr/api/explore/v2.1/catalog/datasets/arrondissements"
URL = JEU + "/exports/geojson"
ENTETES = {"User-Agent": "SAE-IUT-Perpignan (projet etudiant)"}


def telecharger(url):
    demande = urllib.request.Request(url, headers=ENTETES)
    with urllib.request.urlopen(demande, timeout=120) as reponse:
        return reponse.read()


contenu = telecharger(URL)
with open(os.path.join(DOSSIER, "arrondissements_brut.geojson"), "wb") as f:
    f.write(contenu)

metas = json.loads(telecharger(JEU).decode("utf-8"))["metas"]["default"]
nb = len(json.loads(contenu.decode("utf-8"))["features"])
with open(os.path.join(DOSSIER, "source.txt"), "w", encoding="utf-8") as f:
    f.write(f"Jeu de donnees  : {metas.get('title')} (arrondissements)\n")
    f.write(f"Producteur      : {metas.get('publisher')}\n")
    f.write(f"Licence         : {metas.get('license')}\n")
    f.write(f"Mis a jour le   : {metas.get('modified')}\n")
    f.write(f"URL             : {URL}\n")
    f.write(f"Telecharge le   : {datetime.now(timezone.utc):%Y-%m-%d %H:%M} UTC\n")
    f.write(f"Taille          : {len(contenu)} octets\n")
    f.write(f"SHA-256         : {hashlib.sha256(contenu).hexdigest()}\n")
    f.write(f"Arrondissements : {nb}\n")

print("arrondissements_brut.geojson :", nb, "arrondissements,", len(contenu), "octets")

# Populations officielles des arrondissements (pour controler les totaux) :
# API officielle des communes (geo.api.gouv.fr), derniere population legale publiee
URL_POP = ("https://geo.api.gouv.fr/communes?type=arrondissement-municipal"
           "&codeDepartement=75&fields=nom,code,population")
pop = telecharger(URL_POP)
with open(os.path.join(DOSSIER, "populations_officielles_brut.json"), "wb") as f:
    f.write(pop)
with open(os.path.join(DOSSIER, "source.txt"), "a", encoding="utf-8") as f:
    f.write("\nPopulations officielles des arrondissements\n")
    f.write("Source          : API officielle des communes (geo.api.gouv.fr), derniere population legale publiee\n")
    f.write(f"URL             : {URL_POP}\n")
    f.write(f"SHA-256         : {hashlib.sha256(pop).hexdigest()}\n")
print("populations_officielles_brut.json :", len(json.loads(pop.decode("utf-8"))), "arrondissements")
