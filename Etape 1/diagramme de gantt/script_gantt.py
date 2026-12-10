# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Diagramme de Gantt previsionnel (etabli le 4 novembre 2026), version mise en forme.
Le contenu (taches, semaines, responsables, heures) est celui du Gantt d'origine
(diagramme_gantt.xlsx) : seule l'apparence change.
Sortie : diagramme_gantt.png (dans le dossier donne en argument, sinon ce dossier).
"""
import os
import sys
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, Patch
from matplotlib.lines import Line2D

SORTIE = os.path.join(sys.argv[1] if len(sys.argv) > 1 else os.path.dirname(os.path.abspath(__file__)), "diagramme_gantt.png")

SEMAINES = ["14/09", "21/09", "28/09", "05/10", "12/10", "19/10", "26/10",
            "02/11", "09/11", "16/11", "23/11", "30/11", "07/12"]
S, P, D = "Silue", "Pampa", "Les deux"
COUL = {S: "#4C78A8", P: "#E8A33D", D: "#8E6CC9"}
COUL_ETAPE = ["#2F4B7C", "#2F7C6E", "#7C5A2F", "#6B2F7C", "#7C2F45"]

# (etape, tache, responsable, semaine de debut, semaine de fin, heures, jalon)
TACHES = [
    ("Étape 1 : cadrage et collecte", [
        ("Gantt, rôles, espace de travail", P, 1, 1, 2, False),
        ("Bibliographie, présentation de l'article", P, 3, 5, 4, False),
        ("Périmètre et plan de collecte", S, 1, 3, 4, False),
        ("Collecte OSM et kebab-frites", S, 5, 8, 2, False),
        ("Nettoyage, géocodage, fusion", S, 8, 8, 2, False),
        ("Contrôle manuel, mini rapport", P, 8, 8, 4, True)]),
    ("Étape 2 : exploration spatiale", [
        ("Carte brute des points (folium)", S, 8, 8, 2, False),
        ("Grille 200 m, densité, premiers constats", S, 9, 9, 2, False)]),
    ("Étape 3 : croisement socio-démographique", [
        ("Import Insee, jointure spatiale", S, 9, 9, 2, False),
        ("Logement social (RPLS), gares", P, 9, 10, 4, False),
        ("Corrélations et tests", S, 10, 10, 4, False),
        ("Fractures Est-Ouest, grilles 400 m à 1 km", S, 11, 11, 2, False)]),
    ("Étape 4 : modélisation", [
        ("Modèle explicatif, validation croisée", S, 11, 12, 4, False)]),
    ("Étape 5 : restitution", [
        ("Cartes thématiques, carte isochrone", S, 12, 12, 2, False),
        ("Dashboard, test de la rumeur", S, 13, 13, 2, False),
        ("Rédaction du rapport, support oral", P, 12, 13, 4, True),
        ("Soutenance", D, 13, 13, 2, True)]),
]
heures = {S: 0, P: 0}
for _, t in TACHES:
    for (_, r, _, _, h, _) in t:
        if r == D:
            heures[S] += h; heures[P] += h
        else:
            heures[r] += h
assert heures == {S: 30, P: 20}

plt.rcParams["font.family"] = "DejaVu Sans"
lignes = sum(1 + len(t) for _, t in TACHES)
fig, ax = plt.subplots(figsize=(12, 0.34 * lignes + 1.6))
n = len(SEMAINES)
y = 0
for k, (etape, taches) in enumerate(TACHES):
    haut = y; y += 1
    bas = y + len(taches)
    ax.axhspan(haut - 0.5, bas - 0.5, color="#F6F7FA" if k % 2 == 0 else "white", zorder=0)
    ax.text(-0.15, haut, etape, ha="right", va="center", fontsize=9.5, fontweight="bold", color=COUL_ETAPE[k])
    for (nom, resp, d, f, h, jalon) in taches:
        ax.text(-0.15, y, nom, ha="right", va="center", fontsize=8.5, color="#333333")
        x0, larg = d - 1 + 0.06, f - d + 1 - 0.12
        ax.add_patch(FancyBboxPatch((x0, y - 0.28), larg, 0.56, boxstyle="round,pad=0,rounding_size=0.18",
                                    facecolor=COUL[resp], edgecolor="none", zorder=3))
        ax.text(x0 + larg / 2, y, f"{h} h", ha="center", va="center", fontsize=7.5, color="white",
                fontweight="bold", zorder=4)
        if jalon:
            ax.plot(f - 0.06, y, marker="D", markersize=6.5, color="#C0392B", markeredgecolor="white",
                    markeredgewidth=1, zorder=5)
        y += 1
for s in range(n + 1):
    ax.axvline(s, color="#E3E6EC", lw=0.8, zorder=1)
ax.set_xlim(0, n)
ax.set_ylim(y - 0.5, -0.5)
ax.set_yticks([])
ax.set_xticks([s + 0.5 for s in range(n)])
ax.set_xticklabels([f"S{s + 1}\n{d}" for s, d in enumerate(SEMAINES)], fontsize=8, color="#555555")
ax.xaxis.tick_top()
ax.tick_params(axis="x", length=0, pad=4)
for c in ax.spines.values():
    c.set_visible(False)
ax.set_title("Diagramme de Gantt prévisionnel (établi le 4 novembre 2026) : 30 h en tranches de 2 h",
             fontsize=11, fontweight="bold", color="#1F3864", loc="left", pad=30, x=-0.42)
leg = [Patch(color=COUL[S], label=f"Silue ({heures[S]} h)"), Patch(color=COUL[P], label=f"Pampa ({heures[P]} h)"),
       Patch(color=COUL[D], label="Les deux"),
       Line2D([], [], marker="D", color="#C0392B", lw=0, markeredgecolor="white", markersize=7,
              label="Jalon : mini rapport, dépôt, soutenance")]
ax.legend(handles=leg, loc="upper center", bbox_to_anchor=(0.5, -0.02), ncol=4, frameon=False, fontsize=8.5)
plt.subplots_adjust(left=0.30, right=0.99, top=0.90, bottom=0.07)
fig.savefig(SORTIE, dpi=200)
print(SORTIE)
