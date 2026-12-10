# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Collecte des gares de voyageurs (SNCF Open Data)

Source : jeu de donnees "Gares de voyageurs" (identifiant gares-de-voyageurs),
         publie par SNCF Gares & Connexions sur ressources.data.sncf.com,
         licence ODbL
Sorties (dans ce dossier) :
  gares_france_brut.csv  -> le fichier tel que recu, France entiere
  source.txt             -> date, URL et version du jeu telecharge

Le fichier brut n'est jamais modifie ensuite : le nettoyage se fait dans
../donnee traiter/script_nettoyage_gares.py
"""

import json
import os
import urllib.request
from datetime import datetime, timezone

# Si le certificat SSL pose probleme sous Windows, truststore utilise
# les certificats du systeme
try:
    import truststore
    truststore.inject_into_ssl()
except ImportError:
    pass

DOSSIER = os.path.dirname(os.path.abspath(__file__))
JEU = "https://ressources.data.sncf.com/api/explore/v2.1/catalog/datasets/gares-de-voyageurs"
URL_CSV = JEU + "/exports/csv?delimiter=%3B"   # separateur ";"
ENTETES = {"User-Agent": "SAE-IUT-Perpignan (projet etudiant)"}


def telecharger(url):
    """Telecharge une adresse et renvoie le contenu brut (octets)."""
    demande = urllib.request.Request(url, headers=ENTETES)
    with urllib.request.urlopen(demande, timeout=120) as reponse:
        return reponse.read()


# 1. le fichier CSV, enregistre tel quel, sans rien modifier
contenu = telecharger(URL_CSV)
with open(os.path.join(DOSSIER, "gares_france_brut.csv"), "wb") as f:
    f.write(contenu)

# 2. les informations sur le jeu (date de mise a jour, licence)
metas = json.loads(telecharger(JEU).decode("utf-8"))["metas"]["default"]

# 3. on note d'ou vient le fichier et quand on l'a telecharge
nb_lignes = contenu.decode("utf-8-sig").strip().count("\n")  # sans l'en-tete
with open(os.path.join(DOSSIER, "source.txt"), "w", encoding="utf-8") as f:
    f.write(f"Jeu de donnees   : {metas.get('title')} (gares-de-voyageurs)\n")
    f.write(f"Producteur       : {metas.get('publisher')}\n")
    f.write(f"Licence          : {metas.get('license')}\n")
    f.write(f"Mis a jour le    : {metas.get('modified')}\n")
    f.write(f"URL              : {URL_CSV}\n")
    f.write(f"Telecharge le    : {datetime.now(timezone.utc):%Y-%m-%d %H:%M} UTC\n")
    f.write(f"Nombre de gares  : {nb_lignes}\n")

print("gares_france_brut.csv :", nb_lignes, "gares")
