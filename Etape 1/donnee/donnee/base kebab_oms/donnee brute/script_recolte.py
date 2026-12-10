# On importe l'outil qui envoie des demandes à un site internet
import requests
# On importe l'outil qui manipule des tableaux de données
import pandas as pd

import os

os.chdir(r"E:\KEBAB_ORGANISER\Etape 1\base kebab_oms")

# La demande est écrite dans le langage d'Overpass, entre triples guillemets :
#   ligne 1 : réponse en JSON, 120 secondes d'attente maximum
#   ligne 2 : on cherche la zone de code Insee 75056 (Paris) et on la nomme "paris"
#   ligne 3 : on cherche, dans Paris, les objets dont la cuisine contient un de ces mots
#             (~ veut dire "contient" ; nwr = points, lignes et surfaces)
#   ligne 4 : on renvoie le centre de chaque objet et toutes ses étiquettes
requete = """
[out:json][timeout:120];
area["ref:INSEE"="75056"]["boundary"="administrative"]->.paris;
nwr["cuisine"~"kebab|kebap|doner|döner|shawarma|gyros"](area.paris);
out center tags;
"""

# On donne un nom à notre demande : Overpass refuse les demandes anonymes (erreur 406)
entete = {"User-Agent": "SAE-kebabs-Paris-IUT-Perpignan"}
# On envoie la demande au serveur Overpass, avec ce nom
rep = requests.post("https://overpass-api.de/api/interpreter", data={"data": requete}, headers=entete, timeout=180)

# On arrête avec une erreur claire si le serveur a mal répondu
rep.raise_for_status()

# On enregistre la réponse brute du serveur, sans rien modifier, pour pouvoir la relire plus tard
open("osm_kebabs_brut.json", "w", encoding="utf-8").write(rep.text)


# On récupère la liste des établissements trouvés
elements = rep.json()["elements"]

# On crée une liste vide qui contiendra une ligne par établissement
lignes = []
# On passe sur chaque établissement
for e in elements:
    # Latitude : un point l'a directement, une surface l'a dans son centre
    lat = e.get("lat") or e.get("center", {}).get("lat")
    # Longitude : même logique
    lon = e.get("lon") or e.get("center", {}).get("lon")
    # Toutes les étiquettes de l'établissement (nom, adresse, cuisine...)
    t = e["tags"]
    # On ajoute une ligne à la liste ; .get() renvoie None si l'information n'existe pas
    lignes.append({"osm_id": e["type"] + str(e["id"]),
                   "nom": t.get("name"),
                   "cuisine": t.get("cuisine"),
                   "rue": t.get("addr:street"),
                   "numero": t.get("addr:housenumber"),
                   "lat": lat, "lon": lon})

# La liste devient un tableau
df = pd.DataFrame(lignes)

# On remplace le ";" d'OpenStreetMap par " / " dans la cuisine, pour qu'Excel ne coupe pas la case en deux
df["cuisine"] = df["cuisine"].str.replace(";", " / ")

# On enregistre le tableau dans un fichier CSV, sans la colonne des numéros de ligne

df.to_csv("osmap_kebabs_brut.csv", index=False, encoding="utf-8-sig")
# On affiche le nombre d'établissements
print(len(df), "établissements")
# On affiche combien n'ont pas de nom
print(df["nom"].isna().sum(), "sans nom")