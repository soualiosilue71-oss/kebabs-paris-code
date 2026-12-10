# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Collecte des donnees carroyees de l'Insee (carreaux de 200 m)

Source : Insee, "Revenus, pauvrete et niveau de vie en 2021 - donnees au
         carreau de 200 m (y compris donnees imputees)" (Filosofi 2021),
         page https://www.insee.fr/fr/statistiques/8735162,
         Licence Ouverte (Etalab)
Sorties (dans ce dossier) :
  Filosofi2021_carreaux_200m_csv.zip -> le fichier tel que recu (France
                                        metropolitaine, Martinique, Reunion)
  source.txt                         -> URL, date, taille et empreinte SHA-256

Le fichier brut n'est jamais modifie ni decompresse ici : le nettoyage se
fait dans ../donnee traiter/script_nettoyage_insee.py
"""

import hashlib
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
PAGE = "https://www.insee.fr/fr/statistiques/8735162"
URL = "https://www.insee.fr/fr/statistiques/fichier/8735162/Filosofi2021_carreaux_200m_csv.zip"
FICHIER = os.path.join(DOSSIER, "Filosofi2021_carreaux_200m_csv.zip")
ENTETES = {"User-Agent": "SAE-IUT-Perpignan (projet etudiant)"}

# 1. telechargement, enregistre tel quel
demande = urllib.request.Request(URL, headers=ENTETES)
with urllib.request.urlopen(demande, timeout=600) as reponse:
    contenu = reponse.read()
with open(FICHIER, "wb") as f:
    f.write(contenu)

# 2. on note d'ou vient le fichier, quand, sa taille et son empreinte
empreinte = hashlib.sha256(contenu).hexdigest()
with open(os.path.join(DOSSIER, "source.txt"), "w", encoding="utf-8") as f:
    f.write("Jeu de donnees : Revenus, pauvrete et niveau de vie en 2021 - donnees au carreau de 200 m (Filosofi 2021)\n")
    f.write("Producteur     : Insee (publication du 12/02/2026)\n")
    f.write("Licence        : Licence Ouverte (Etalab)\n")
    f.write(f"Page           : {PAGE}\n")
    f.write(f"URL            : {URL}\n")
    f.write(f"Telecharge le  : {datetime.now(timezone.utc):%Y-%m-%d %H:%M} UTC\n")
    f.write(f"Taille         : {len(contenu)} octets\n")
    f.write(f"SHA-256        : {empreinte}\n")

print("Telecharge :", len(contenu), "octets, SHA-256", empreinte)
