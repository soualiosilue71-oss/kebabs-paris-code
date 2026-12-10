# Étude de l'implantation des kebabs à Paris : code source

Scripts de la SAE5.EMS.01 « Mener une étude statistique dans un domaine d'application » (BUT Science des données, IUT de Perpignan, 2026-2027).
Auteurs : SILUE Soualio et PAMPA Emmanuel.

Questions : comment expliquer la répartition des kebabs à Paris ? Sont-ils moins bien notés près des grandes gares ?

## Données absentes

Ce dépôt contient **uniquement les scripts et le texte du rapport**. Les données, les cartes et les résultats n'y sont pas, car les conditions de kebab-frites.com interdisent de rediffuser ses données. Sans elles, les scripts se lisent, mais toute la chaîne ne peut pas être relancée telle quelle.

Les autres sources sont ouvertes et se téléchargent avec les scripts de collecte :

| Source | Contenu | Licence |
|---|---|---|
| OpenStreetMap (API Overpass) | kebabs | ODbL |
| SNCF Open Data | gares de voyageurs | ODbL |
| Insee, Filosofi 2021 | carreaux de 200 m | Licence Ouverte |
| Paris Open Data | arrondissements | ODbL |
| IGN Géoplateforme | isochrones à pied, fond de carte | Licence Ouverte |

## Ordre des scripts

Les dossiers gardent la même organisation que le projet complet : les chemins dans les scripts sont relatifs à cette arborescence.

**Étape 1 : données (Python)**
1. Collecte (dossiers `donnee brute`) : `script_recolte.py` (OpenStreetMap), `script_kebab_brute.py` (kebab-frites), `script_collecte_gares.py`, `script_collecte_insee.py`, `script_collecte_arrondissements.py`
2. Nettoyage (dossiers `donnee traiter`) : `script_nettoyage_osm.py`, `script_nettoyage_kebabfrites.py`, `script_nettoyage_gares.py`, `script_nettoyage_insee.py`, `script_nettoyage_arrondissements.py`
3. Fusion et contrôle : `script_fusion.py`, `script_echantillon.py`
4. Carte et planning : `script_carte_insee.py`, `script_gantt.py`

**Étape 2 : exploration spatiale (Python)** : `script_carte_brute.py`, `script_densite.py`, `script_constats.py`

**Étape 3 : facteurs explicatifs (R)**
1. `script_jointure_en_csv.R`, `script_carte_jointure.R`
2. `script_correlation.R`, `script_verifications.R`
3. `script_gares.R`, `script_carte_gares.R`
4. `script_collecte_isochrones.R`, `script_isochrones.R`
5. `script_est_ouest.R`
6. `script_notes_gares.R`

**Étape 4 : modèle (R)** : `script_modele.R` (régression logistique et forêt aléatoire), `script_interface.R` (carte des prédictions et simulateur)

**Présentation (Python)** : `script_pptx.py` (première version du PowerPoint), `build_presentation_interactive.py` (diaporama HTML avec les cartes interactives)

**Rapport (Quarto)** : `rapport/SILUE_PAMPA_rapport_SAE303EMS01.qmd`. Les images ne sont pas fournies, donc le PDF ne peut pas être régénéré à partir de ce dépôt.

## Bibliothèques

- Python : `requests`, `pandas`, `matplotlib`, `python-pptx`, `Pillow` (et `truststore`, facultatif) ; le reste vient de la bibliothèque standard.
- R : `randomForest` ; le reste est en R de base.
