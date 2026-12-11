# -*- coding: utf-8 -*-
"""
SAE - Mener une etude (kebabs a Paris)
Version PowerPoint MODIFIABLE de la presentation (meme contenu que presentation.html / le PDF),
dans le style des presentations de l'auteur : fond blanc, Times New Roman, titres en gras centres,
logos IUT et UPVD sur la page de garde. Chaque texte est une zone de texte modifiable.
Sortie : SILUE_PAMBA_presentation_SAE303EMS01.pptx (dans le dossier presentation, un niveau au-dessus)
Necessite python-pptx.
"""
import os
from pptx import Presentation
from pptx.util import Inches, Pt, Emu
from pptx.dml.color import RGBColor
from pptx.enum.text import PP_ALIGN, MSO_ANCHOR
from PIL import Image

ICI = os.path.dirname(os.path.abspath(__file__))
IMG_RAPPORT = os.path.join(ICI, "..", "..", "rapport", "images")
IMG = os.path.join(ICI, "images")
SORTIE = os.path.join(ICI, "..", "SILUE_PAMBA_presentation_SAE303EMS01.pptx")

NOIR, GRIS, ROUGE = RGBColor(0x11, 0x11, 0x11), RGBColor(0x44, 0x44, 0x44), RGBColor(0xC8, 0x10, 0x2E)
VERT, BLEU, BRUN = RGBColor(0x2E, 0x7D, 0x4F), RGBColor(0x1F, 0x4E, 0x79), RGBColor(0x8A, 0x6D, 0x3B)
POLICE = "Times New Roman"

prs = Presentation()
prs.slide_width, prs.slide_height = Inches(13.333), Inches(7.5)
VIDE = prs.slide_layouts[6]
W = prs.slide_width


def texte(slide, x, y, w, h, lignes, taille=20, gras=False, couleur=NOIR, align=PP_ALIGN.LEFT, ancre=MSO_ANCHOR.TOP):
    """lignes : liste de paragraphes ; chaque paragraphe = texte, ou liste de (texte, gras, couleur)."""
    tb = slide.shapes.add_textbox(x, y, w, h)
    tf = tb.text_frame
    tf.word_wrap = True
    tf.vertical_anchor = ancre
    for i, lg in enumerate(lignes):
        p = tf.paragraphs[0] if i == 0 else tf.add_paragraph()
        p.alignment = align
        morceaux = lg if isinstance(lg, list) else [(lg, gras, couleur)]
        for (t, g, c) in morceaux:
            r = p.add_run()
            r.text = t
            r.font.name, r.font.size, r.font.bold = POLICE, Pt(taille), g
            r.font.color.rgb = c
    return tb


def titre(slide, t):
    texte(slide, Inches(0.6), Inches(0.35), W - Inches(1.2), Inches(1.0), [t], taille=36, gras=True, align=PP_ALIGN.CENTER)


def pied(slide, t, n):
    texte(slide, Inches(0.6), Inches(6.95), Inches(8), Inches(0.4), [t], taille=12, couleur=GRIS)
    texte(slide, W - Inches(1.6), Inches(6.95), Inches(1.0), Inches(0.4), [str(n)], taille=12, couleur=GRIS, align=PP_ALIGN.RIGHT)


def image(slide, chemin, x, y, w_max, h_max):
    with Image.open(chemin) as im:
        rw, rh = im.size
    w = w_max
    h = int(w * rh / rw)
    if h > h_max:
        h = h_max
        w = int(h * rw / rh)
    slide.shapes.add_picture(chemin, x + (w_max - w) // 2, y + (h_max - h) // 2, w, h)


def etiquette(slide, x, y, t, couleur):
    from pptx.enum.shapes import MSO_SHAPE
    s = slide.shapes.add_shape(MSO_SHAPE.RECTANGLE, x, y, Inches(3.6), Inches(0.5))
    s.fill.solid(); s.fill.fore_color.rgb = couleur; s.line.fill.background()
    tf = s.text_frame
    tf.paragraphs[0].alignment = PP_ALIGN.CENTER
    r = tf.paragraphs[0].add_run(); r.text = t
    r.font.name, r.font.size, r.font.bold = POLICE, Pt(16), True
    r.font.color.rgb = RGBColor(0xFF, 0xFF, 0xFF)


def diapo_figure(n, t, img, chiffre, chiffre_l, textes, etiq=None, pied_t=""):
    s = prs.slides.add_slide(VIDE)
    titre(s, t)
    image(s, img, Inches(0.6), Inches(1.45), Inches(7.6), Inches(5.3))
    y = Inches(1.7)
    if chiffre:
        texte(s, Inches(8.5), y, Inches(4.3), Inches(1.1), [chiffre], taille=60, gras=True, couleur=ROUGE); y += Inches(1.05)
        texte(s, Inches(8.5), y, Inches(4.3), Inches(0.9), [chiffre_l], taille=18, couleur=GRIS); y += Inches(1.0)
    for lg in textes:
        texte(s, Inches(8.5), y, Inches(4.3), Inches(1.2), [lg], taille=19); y += Inches(1.25)
    if etiq:
        etiquette(s, Inches(8.5), y, *etiq)
    pied(s, pied_t, n)
    return s


# ---------------------------------------------------------------- 1. page de garde
s = prs.slides.add_slide(VIDE)
image(s, os.path.join(IMG, "logo_iut_perpignan.png"), Inches(0.4), Inches(0.3), Inches(2.4), Inches(1.4))
image(s, os.path.join(IMG, "logo_upvd.jpeg"), W - Inches(3.0), Inches(0.3), Inches(2.6), Inches(1.4))
texte(s, Inches(1.2), Inches(2.0), W - Inches(2.4), Inches(1.9), ["Étude statistique de l’implantation des kebabs à Paris"],
      taille=48, gras=True, align=PP_ALIGN.CENTER, ancre=MSO_ANCHOR.MIDDLE)
texte(s, Inches(1.2), Inches(3.9), W - Inches(2.4), Inches(0.5),
      ["SAE5.EMS.01 – Mener une étude statistique dans un domaine d’application"], taille=18, align=PP_ALIGN.CENTER)
texte(s, Inches(1.6), Inches(4.7), Inches(4.5), Inches(1.3), ["Réalisé par :", "SILUE Soualio", "PAMBA Emmanuel"], taille=20)
texte(s, Inches(8.2), Inches(4.7), Inches(4.0), Inches(1.0), ["Sous la direction de :", "M. PINEL Sébastien"], taille=20)
texte(s, Inches(1.2), Inches(6.6), W - Inches(2.4), Inches(0.5), ["Année universitaire : 2026–2027"],
      taille=20, gras=True, align=PP_ALIGN.CENTER)

# ---------------------------------------------------------------- 2. sommaire
s = prs.slides.add_slide(VIDE)
titre(s, "Sommaire")
texte(s, Inches(3.2), Inches(1.5), Inches(7.5), Inches(5.0),
      ["1. Introduction et hypothèses", "2. Études existantes sur la rumeur", "3. Données et méthode",
       "4. Répartition spatiale (H1)", "5. Facteurs explicatifs (H2, H3, H4)", "6. Modèle et dashboard",
       "7. La rumeur (H5)", "8. Conclusion"], taille=26)
pied(s, "Sommaire", 2)

# ---------------------------------------------------------------- 3. la question
s = prs.slides.add_slide(VIDE)
titre(s, "Comment expliquer la répartition des kebabs à Paris ?")
texte(s, Inches(0.6), Inches(1.6), Inches(5.8), Inches(4.5),
      [[("Une carte de vulgarisation et un dicton : ", False, NOIR), ("« plus c’est près de la gare, moins le kebab est bon ».", True, NOIR)],
       "", [("Problématique : la répartition des kebabs révèle-t-elle d’autres fractures socio-spatiales de la ville ?", False, GRIS)]],
      taille=22)
hyp = [("H1", "Les kebabs sont regroupés dans quelques quartiers."), ("H2", "Plus nombreux dans les quartiers denses, jeunes, modestes."),
       ("H3", "Plus nombreux près des gares."), ("H4", "L’est et le centre en comptent plus."), ("H5", "Près des gares, ils sont moins bien notés.")]
texte(s, Inches(6.8), Inches(1.6), Inches(6.0), Inches(4.8),
      [[(h + "   ", True, ROUGE), (t, False, NOIR)] for h, t in hyp], taille=21)
pied(s, "Introduction", 3)

# ---------------------------------------------------------------- 4. etudes existantes
s = prs.slides.add_slide(VIDE)
titre(s, "Deux analyses de la rumeur, sans conclusion")
for k, (t, l1, l2) in enumerate([
        ("Pae (2025)", "400 kebabs Google, distance à pied à la station la plus proche, métro compris.",
         "Corrélation de 0,09 : trop faible pour conclure."),
        ("osm3000 (2025)", "10 villes, gares SNCF, distance à vol d’oiseau, forêt aléatoire.",
         "Rien de significatif à Paris ; seule Strasbourg ressort, sans correction des tests multiples.")]):
    x = Inches(0.6 + 6.2 * k)
    bx = s.shapes.add_shape(1, x, Inches(1.6), Inches(5.9), Inches(3.2))
    bx.fill.background(); bx.line.color.rgb = NOIR; bx.line.width = Pt(2)
    texte(s, x + Inches(0.25), Inches(1.75), Inches(5.4), Inches(3.0), [[(t, True, NOIR)], l1, [(l2, False, GRIS)]], taille=20)
texte(s, Inches(0.6), Inches(5.2), W - Inches(1.2), Inches(1.2),
      [[("Notre réponse : ", True, NOIR), ("7 grandes gares fixées avant, distance à pied et à vol d’oiseau, seuil d’avis, règles écrites avant chaque calcul.", False, NOIR)]],
      taille=20)
pied(s, "Études existantes", 4)

# ---------------------------------------------------------------- 5. donnees
s = prs.slides.add_slide(VIDE)
titre(s, "Aucune base officielle : deux sources croisées")
for k, (t, l) in enumerate([("Collecte", ["OpenStreetMap : 351 lieux", "kebab-frites : 638 fiches"]),
                            ("Nettoyage", ["338 lieux OSM", "632 fiches géocodées (BAN)"]),
                            ("Fusion", ["194 couples réunis", "776 kebabs"])]):
    x = Inches(0.6 + 4.2 * k)
    bx = s.shapes.add_shape(1, x, Inches(1.6), Inches(3.6), Inches(1.7))
    bx.fill.background(); bx.line.color.rgb = NOIR; bx.line.width = Pt(2)
    texte(s, x + Inches(0.2), Inches(1.7), Inches(3.2), Inches(1.5), [[(t, True, NOIR)]] + l, taille=19)
    if k < 2:
        texte(s, x + Inches(3.65), Inches(2.1), Inches(0.5), Inches(0.6), ["→"], taille=28)
texte(s, Inches(0.6), Inches(3.8), Inches(5.9), Inches(2.0),
      ["+ Insee Filosofi 2021 : 2 170 carreaux de 200 m", "+ 27 gares SNCF, dont 7 grandes", "+ contours des 20 arrondissements"], taille=20)
texte(s, Inches(6.8), Inches(3.8), Inches(6.0), Inches(2.0),
      [[("Principe : chaque règle (seuils, tests, tranches) est fixée avant de voir les résultats. Limite : la fusion peut réunir à tort deux commerces voisins.", False, GRIS)]],
      taille=20)
pied(s, "Données et méthode", 5)

# ---------------------------------------------------------------- 6 a 9, 11, 12 : diapositives a figure
diapo_figure(6, "Une répartition très inégale, en croissant nord-est", os.path.join(IMG_RAPPORT, "carte_densite_kebabs.png"),
             "78 %", "des carreaux habités n’ont aucun kebab", ["67 % des kebabs se trouvent dans 10 % des carreaux."],
             ("H1 confirmée", VERT), "Répartition spatiale")
diapo_figure(7, "Des quartiers denses et jeunes", os.path.join(IMG_RAPPORT, "figure_correlations_gares.png"),
             None, None, ["Densité : +0,28 · Âge médian : −0,22 · Pauvreté : +0,11",
                          "Spearman, correction de Holm. Les liens gardent leur sens avec des carreaux de 400 m à 1 km."],
             ("H2 : densité et âge", BLEU), "Facteurs explicatifs")
diapo_figure(8, "Cinq fois plus de kebabs à moins de 4 minutes à pied", os.path.join(IMG_RAPPORT, "carte_isochrones.png"),
             "37,9", "kebabs par km² à moins de 4 min d’une grande gare, contre 6,9 ailleurs",
             ["Gare de l’Est : 34 kebabs à 10 min · Bercy : 3. Les petites gares n’ont aucun effet."],
             ("H3 confirmée (grandes gares)", VERT), "Isochrones IGN (réseau piéton BD TOPO)")
diapo_figure(9, "La vraie fracture : le centre contre la périphérie", os.path.join(IMG_RAPPORT, "figure_est_ouest.png"),
             None, None, ["Est-ouest : 10,9 contre 7,3 kebabs/km², un écart qui s’explique par le profil des quartiers.",
                          "Au-delà de 4 km de Notre-Dame : 2,5 fois moins de kebabs, même à profil égal."],
             ("H4 confirmée", VERT), "Fractures socio-spatiales")
diapo_figure(10, "Prévoir la présence d’un kebab dans un carreau", os.path.join(IMG_RAPPORT, "figure_rapports_chances.png"),
             "0,76", "de fiabilité (AUC), contre 0,5 pour le hasard",
             ["Densité n°1, grande gare n°2. Validation croisée par arrondissement.",
              "Il repère les quartiers favorables, pas l’emplacement exact : 1 « oui » juste sur 3."],
             None, "Régression logistique (et forêt aléatoire en comparaison)")
diapo_figure(11, "Le dashboard : carte des prédictions et simulateur", os.path.join(IMG, "interface_modele.png"),
             None, None, ["1. La carte : ce que prédit le modèle, puis face à la réalité.",
                          "2. Clic sur un carreau près de la gare du Nord : sa fiche.",
                          "3. Le simulateur : « et si on s’éloigne de la gare ? »"],
             None, "Démonstration en direct : Etape 4/modele/sortie/visualisation/interface_modele.html")
diapo_figure(12, "« Près de la gare, moins bon » : pas confirmé", os.path.join(IMG_RAPPORT, "figure_notes_gares.png"),
             "3,08", "de note moyenne à moins de 300 m, contre 3,41 au-delà de 800 m",
             ["Aucun lien entre distance et note (corrélation 0,03 ; p corrigé = 0,62).", "Seulement 22 kebabs tout près des gares."],
             ("H5 non confirmée", BRUN), "Notes kebab-frites, 345 kebabs")

# ---------------------------------------------------------------- 13. conclusion
s = prs.slides.add_slide(VIDE)
titre(s, "La densité et les grandes gares dessinent la carte")
lignes = [("Hyp.", "Réponse", "Verdict"),
          ("H1", "Concentrés : 10 % des carreaux, deux tiers des kebabs", "Confirmée"),
          ("H2", "Quartiers denses et jeunes ; pauvreté faible", "En partie"),
          ("H3", "Grandes gares : ×5 à moins de 4 min à pied", "Confirmée"),
          ("H4", "Centre-périphérie net ; est-ouest expliqué par le profil", "Confirmée"),
          ("H5", "Note un peu plus basse près des gares, non significative", "Non confirmée")]
tab = s.shapes.add_table(len(lignes), 3, Inches(0.6), Inches(1.5), W - Inches(1.2), Inches(3.6)).table
tab.columns[0].width, tab.columns[1].width, tab.columns[2].width = Inches(1.3), Inches(8.6), W - Inches(1.2) - Inches(9.9)
for i, lg in enumerate(lignes):
    for j, v in enumerate(lg):
        c = tab.cell(i, j)
        c.fill.solid(); c.fill.fore_color.rgb = RGBColor(0xEE, 0xEE, 0xEE) if i == 0 else RGBColor(0xFF, 0xFF, 0xFF)
        p = c.text_frame.paragraphs[0]; r = p.add_run(); r.text = v
        r.font.name, r.font.size, r.font.bold = POLICE, Pt(19), (i == 0 or j == 0)
        r.font.color.rgb = NOIR
texte(s, Inches(0.6), Inches(5.5), W - Inches(1.2), Inches(1.0),
      [[("Limites : des liens, pas des causes ; sources incomplètes ; Insee 2021. Pistes : commerces, métro, relevé de terrain.", False, GRIS)]],
      taille=19)
pied(s, "Merci de votre attention", 13)

prs.save(SORTIE)
print(SORTIE, len(prs.slides), "diapositives")
