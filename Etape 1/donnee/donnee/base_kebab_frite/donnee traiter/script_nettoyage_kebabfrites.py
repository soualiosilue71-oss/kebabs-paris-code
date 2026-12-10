# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Nettoyage et geocodage des fiches kebab-frites.com

Entree  : ../donnee brute/kebabfrites_brut.csv   (jamais modifie)
Sortie  : kebabfrites_propre.csv                 (dans ce dossier)

Etapes :
  1. la colonne "fichier" devient un identifiant "id_kf" (nom de la fiche
     sans ".html") : c'est la seule colonne unique, elle sert a relier les
     kebabs aux autres bases
  2. on retire les fiches hors Paris (code postal qui ne commence pas par 75)
  3. (75116 est garde : c'est un vrai code postal du 16e arrondissement)
  4. on supprime la colonne "ville", qui repete le code postal
  5. on nettoie les adresses : espaces en trop, virgules, code postal colle
     dans l'adresse, faute de frappe "faubourd", majuscules harmonisees
  6. nb_avis vide devient 0 ; la note vide reste vide (pas 0, sinon les
     moyennes seraient faussees)
  7. on signale les adresses partagees par plusieurs fiches (sans les retirer),
     en comparant l'adresse trouvee par la BAN
  8. on geocode chaque adresse avec la Base Adresse Nationale (BAN) :
     longitude, latitude, adresse trouvee, code postal trouve, score, type
     "precis" = 1 si l'adresse est trouvee au numero avec un score d'au moins
     0,7 (ou d'au moins 0,5 avec le meme numero et le meme code postal)
  9. on retire les fiches non localisees par la BAN ou dont le score ne
     passe pas cette regle (au moins 0,7, ou au moins 0,5 avec le meme
     numero et le meme code postal), quel que soit le type de resultat ;
     la liste est detaillee dans README.md

N'utilise que des modules fournis avec Python (pas besoin de pandas).
"""

import csv
import json
import os
import re
import time
import urllib.parse
import urllib.request

# Si le certificat SSL pose probleme sous Windows, truststore utilise
# les certificats du systeme
try:
    import truststore
    truststore.inject_into_ssl()
except ImportError:
    pass

# ---------------------------------------------------------------- parametres
DOSSIER = os.path.dirname(os.path.abspath(__file__))
ENTREE = os.path.join(DOSSIER, "..", "donnee brute", "kebabfrites_brut.csv")
SORTIE = os.path.join(DOSSIER, "kebabfrites_propre.csv")
URL_BAN = "https://api-adresse.data.gouv.fr/search/"
ENTETES = {"User-Agent": "SAE-IUT-Perpignan (projet etudiant)"}
PAUSE = 0.1  # secondes entre deux demandes a la BAN

# petits mots qui restent en minuscules dans une adresse
PETITS_MOTS = {"de", "du", "des", "la", "le", "les", "et", "sur", "aux", "au",
               "a", "à", "en", "bis", "ter"}


# ---------------------------------------------------------------- fonctions
def majuscules(adresse):
    """Met une majuscule au debut de chaque mot, sauf les petits mots."""
    mots = []
    for i, mot in enumerate(adresse.lower().split(" ")):
        # on traite chaque morceau d'un mot compose (Saint-Martin)
        morceaux = []
        for morceau in mot.split("-"):
            # l'Odeon, d'Alesia : on garde l' ou d' en minuscules
            prefixe = re.match(r"^([ld]')(.+)$", morceau)
            if prefixe:
                morceau = prefixe.group(1) + prefixe.group(2)[:1].upper() + prefixe.group(2)[1:]
            elif morceau in PETITS_MOTS and i > 0:
                pass
            else:
                morceau = morceau[:1].upper() + morceau[1:]
            morceaux.append(morceau)
        mots.append("-".join(morceaux))
    return " ".join(mots)


def nettoyer_adresse(rue):
    """Nettoie une adresse saisie a la main sur le site."""
    rue = re.sub(r"\s+", " ", rue).strip()                        # espaces en trop
    rue = re.sub(r",?\s*750\d\d\s*Paris\s*$", "", rue, flags=re.I)  # ", 75004 Paris" a la fin
    rue = re.sub(r"^(\d+\s*(bis|ter)?)\s*,\s*", r"\1 ", rue, flags=re.I)  # "141, avenue"
    rue = rue.replace(",", " ")                                  # autres virgules
    rue = re.sub(r"\bfaubourd\b", "faubourg", rue, flags=re.I)   # faute de frappe
    rue = re.sub(r"\s+", " ", rue).strip()
    return majuscules(rue)


def geocoder(rue, cp):
    """Demande a la BAN la position d'une adresse. Renvoie un dictionnaire."""
    parametres = urllib.parse.urlencode({"q": f"{rue} {cp} Paris", "limit": 1})
    demande = urllib.request.Request(URL_BAN + "?" + parametres, headers=ENTETES)
    # Si la BAN ne repond pas (coupure, trop de demandes), on reessaie en
    # attendant de plus en plus longtemps ; apres 6 echecs on arrete le script
    # plutot que d'ecrire une adresse "non trouvee" qui serait fausse
    for essai in range(6):
        try:
            with urllib.request.urlopen(demande, timeout=30) as reponse:
                resultat = json.loads(reponse.read().decode("utf-8"))
            break
        except OSError as erreur:
            print("  BAN indisponible (", erreur, "), nouvel essai...")
            time.sleep(2 ** essai)
    else:
        raise SystemExit("La BAN ne repond pas : relancez le script plus tard.")
    time.sleep(PAUSE)
    if not resultat["features"]:
        return None
    trouve = resultat["features"][0]
    return {"lon": trouve["geometry"]["coordinates"][0],
            "lat": trouve["geometry"]["coordinates"][1],
            **trouve["properties"]}


# ---------------------------------------------------------------- lecture
with open(ENTREE, encoding="utf-8-sig", newline="") as f:
    fiches = list(csv.DictReader(f, delimiter=";"))
print("Fiches au depart :", len(fiches))

# ---------------------------------------------------------------- 1 a 6
lignes = []
for fiche in fiches:
    cp = fiche["cp"].strip()
    if not cp.startswith("75"):
        print("Retiree (hors Paris) :", fiche["nom"], "-", cp, fiche["ville"])
        continue
    lignes.append({"id_kf": fiche["fichier"].strip().removesuffix(".html"),
                   "nom": re.sub(r"\s+", " ", fiche["nom"]).strip(),
                   "rue": nettoyer_adresse(fiche["rue"]),
                   "cp": cp,
                   "note": fiche["note"].strip(),
                   "nb_avis": fiche["nb_avis"].strip() or "0"})

# ---------------------------------------------------------------- 8. geocodage
print("Geocodage de", len(lignes), "adresses avec la BAN...")
for i, ligne in enumerate(lignes, start=1):
    ban = geocoder(ligne["rue"], ligne["cp"])
    # on ne garde que les resultats situes dans Paris (codes Insee 75101 a 75120)
    if ban and str(ban.get("citycode", "")).startswith("751"):
        numero = re.match(r"\s*(\d+)", ligne["rue"])
        # on compare seulement les chiffres du numero ("1 bis" -> "1")
        numero_ban = re.match(r"\s*(\d+)", str(ban.get("housenumber", "")))
        meme_numero = bool(numero and numero_ban) and numero.group(1) == numero_ban.group(1)
        # 75116 est un vrai code postal du 16e : on le compare comme 75016
        meme_cp = ban.get("postcode", "").replace("75116", "75016") == ligne["cp"].replace("75116", "75016")
        # regle de score : au moins 0,7, ou au moins 0,5 avec le meme numero
        # et le meme code postal que le site
        regle_score = ban["score"] >= 0.7 or (ban["score"] >= 0.5 and meme_numero and meme_cp)
        precis = ban.get("type") == "housenumber" and regle_score
        ligne["regle_score"] = regle_score
        ligne.update({"adresse_ban": ban.get("label", ""),
                      "cp_ban": ban.get("postcode", ""),
                      "lon": round(ban["lon"], 6), "lat": round(ban["lat"], 6),
                      "score_ban": round(ban["score"], 3),
                      "type_ban": ban.get("type", ""),
                      "precis": 1 if precis else 0,
                      "cp_different": 0 if meme_cp else 1})
    else:
        ligne["regle_score"] = False
        ligne.update({"adresse_ban": "", "cp_ban": "", "lon": "", "lat": "",
                      "score_ban": "", "type_ban": "", "precis": 0, "cp_different": ""})
    if i % 100 == 0:
        print(" ", i, "/", len(lignes))

# ---------------------------------------------------------------- 9. regle de score
# On retire les fiches non localisees ou dont le score ne passe pas la regle
# (liste detaillee dans README.md)
retirees = [l for l in lignes if not l["regle_score"]]
for l in retirees:
    print("Retiree (score) :", l["id_kf"], "|", l["rue"], "| score", l["score_ban"] or "non trouvee")
lignes = [l for l in lignes if l["regle_score"]]

# ---------------------------------------------------------------- 7. doublons
# On compare l'adresse trouvee par la BAN (seulement pour les adresses
# localisees au numero : deux kebabs dans la meme rue ne sont pas des doublons)
compte = {}
for ligne in lignes:
    if ligne["precis"]:
        compte[ligne["adresse_ban"]] = compte.get(ligne["adresse_ban"], 0) + 1
for ligne in lignes:
    ligne["adresse_partagee"] = 1 if ligne["precis"] and compte[ligne["adresse_ban"]] > 1 else 0

# ---------------------------------------------------------------- ecriture
colonnes = ["id_kf", "nom", "rue", "cp", "note", "nb_avis", "adresse_partagee",
            "adresse_ban", "cp_ban", "lon", "lat", "score_ban", "type_ban",
            "precis", "cp_different"]
with open(SORTIE, "w", encoding="utf-8-sig", newline="") as f:
    ecrivain = csv.DictWriter(f, fieldnames=colonnes, delimiter=";", extrasaction="ignore")
    ecrivain.writeheader()
    ecrivain.writerows(lignes)

# ---------------------------------------------------------------- bilan
print()
print("Fiches retirees par la regle de score :", len(retirees))
print("kebabfrites_propre.csv :", len(lignes), "fiches")
print("  localisees a la rue seulement :", sum(1 for l in lignes if not l["precis"]))
print("  avec au moins 1 avis :", sum(1 for l in lignes if l["nb_avis"] != "0"))
print("  adresses partagees   :", sum(l["adresse_partagee"] for l in lignes), "fiches")
print("  non trouvees par BAN :", sum(1 for l in lignes if l["lon"] == ""))
print("  localisees au numero :", sum(l["precis"] for l in lignes))
print("  code postal different de la BAN :", sum(1 for l in lignes if l["cp_different"] == 1))
