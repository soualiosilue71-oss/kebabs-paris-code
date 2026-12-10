# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Script 1 : telechargement des pages brutes du site kebab-frites.com

Etapes :
  1. on lit le robots.txt (on ne touche jamais a /lib/ qui est interdit,
     donc on n'utilise PAS le bouton "Voir les N suivants" qui passe par /lib/)
  2. on telecharge le sitemap officiel des fiches (/sitemap/places.xml.gz)
     et on garde les fiches de Paris intra-muros (URL en -paris-NN.html
     ou -paris-NN-1.html, avec NN de 01 a 20)
  3. on telecharge les 20 pages d'arrondissement et on verifie que toutes
     les fiches parisiennes visibles dessus sont bien dans le sitemap
  4. on telecharge le HTML brut de chaque fiche (on saute les fichiers deja
     presents, donc le script peut etre relance sans tout refaire)

Les fichiers sont ranges dans le dossier "page html" a cote du script.
"""

import gzip
import os
import re
import time

import requests

# Si le certificat SSL pose probleme sous Windows, truststore utilise
# les certificats du systeme
try:
    import truststore
    truststore.inject_into_ssl()
except ImportError:
    pass

# ---------------------------------------------------------------- parametres
SITE = "https://www.kebab-frites.com"
ENTETES = {"User-Agent": "SAE-IUT-Perpignan (projet etudiant)"}
PAUSE = 1.5  # secondes entre deux requetes, pour ne pas surcharger le site

# chemins relatifs au dossier du script
DOSSIER = os.path.dirname(os.path.abspath(__file__))
DOSSIER_HTML = os.path.join(DOSSIER, "page html")
DOSSIER_KEBAB = os.path.join(DOSSIER_HTML, "kebab")
DOSSIER_ARR = os.path.join(DOSSIER_HTML, "arrondissement")
FICHIER_LISTE = os.path.join(DOSSIER_HTML, "liste_fiches.txt")

# une fiche parisienne : .../nom-paris-NN.html ou .../nom-paris-NN-1.html
MOTIF_FICHE = re.compile(r"/kebab/[^/\"]+-paris-(0[1-9]|1[0-9]|20)(-\d+)?\.html$")


def telecharger(url):
    """Telecharge une page et renvoie la reponse (avec la pause)."""
    reponse = requests.get(url, headers=ENTETES, timeout=60)
    time.sleep(PAUSE)
    reponse.raise_for_status()
    return reponse


def url_arrondissement(nn):
    """Construit l'URL de la page de l'arrondissement nn (1 a 20)."""
    if nn == 1:
        identifiant = 18004
    else:
        identifiant = 45898 + nn
    return f"{SITE}/kebab/paris-{nn:02d}-v{identifiant}.html"


# on cree les dossiers s'ils n'existent pas
os.makedirs(DOSSIER_KEBAB, exist_ok=True)
os.makedirs(DOSSIER_ARR, exist_ok=True)

# ---------------------------------------------------------------- 1. robots.txt
print("Lecture du robots.txt")
robots = telecharger(SITE + "/robots.txt").text
print(robots)
if "/lib/" not in robots:
    print("Attention : le robots.txt a change, a verifier a la main")

# ---------------------------------------------------------------- 2. sitemap
print("Telechargement du sitemap des fiches")
contenu = telecharger(SITE + "/sitemap/places.xml.gz").content
try:
    contenu = gzip.decompress(contenu)
except OSError:
    pass  # le serveur l'a parfois deja decompresse
texte_sitemap = contenu.decode("utf-8")

toutes_les_urls = re.findall(r"<loc>(.*?)</loc>", texte_sitemap)
fiches_paris = sorted(set(u.strip() for u in toutes_les_urls if MOTIF_FICHE.search(u.strip())))
print(len(toutes_les_urls), "fiches dans le sitemap, dont", len(fiches_paris), "a Paris")

# ---------------------------------------------------------------- 3. arrondissements
print("Verification avec les 20 pages d'arrondissement")
manquantes = set()
for nn in range(1, 21):
    url = url_arrondissement(nn)
    fichier = os.path.join(DOSSIER_ARR, f"paris-{nn:02d}.html")
    if os.path.exists(fichier):
        with open(fichier, encoding="utf-8") as f:
            html = f.read()
    else:
        html = telecharger(url).text
        with open(fichier, "w", encoding="utf-8") as f:
            f.write(html)
    # liens vers des fiches parisiennes visibles sur la page
    liens = re.findall(r'href="([^"]+)"', html)
    for lien in liens:
        if lien.startswith("/"):
            lien = SITE + lien
        if MOTIF_FICHE.search(lien) and lien not in fiches_paris:
            manquantes.add(lien)

if manquantes:
    print("Fiches visibles mais absentes du sitemap (ajoutees) :")
    for m in sorted(manquantes):
        print("  ", m)
    fiches_paris = sorted(set(fiches_paris) | manquantes)
else:
    print("OK : aucune fiche visible ne manque dans le sitemap")

# on garde la liste des fiches dans un fichier texte
with open(FICHIER_LISTE, "w", encoding="utf-8") as f:
    f.write("\n".join(fiches_paris) + "\n")

# ---------------------------------------------------------------- 4. fiches
print("Telechargement des", len(fiches_paris), "fiches")
nb_nouvelles = 0
nb_erreurs = 0
for i, url in enumerate(fiches_paris, start=1):
    nom_fichier = url.rsplit("/", 1)[-1]
    chemin = os.path.join(DOSSIER_KEBAB, nom_fichier)
    if os.path.exists(chemin):
        continue  # deja telechargee lors d'un lancement precedent
    try:
        html = telecharger(url).text
    except requests.RequestException as erreur:
        print("Erreur sur", url, ":", erreur)
        nb_erreurs += 1
        continue
    with open(chemin, "w", encoding="utf-8") as f:
        f.write(html)
    nb_nouvelles += 1
    if nb_nouvelles % 50 == 0:
        print(" ", i, "/", len(fiches_paris))

print("Termine :", nb_nouvelles, "nouvelles fiches,", nb_erreurs, "erreurs")
print("Fiches presentes dans le dossier :", len(os.listdir(DOSSIER_KEBAB)))
