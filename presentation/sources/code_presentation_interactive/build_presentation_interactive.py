# -*- coding: utf-8 -*-
"""
Construit presentation/presentation_interactive.html (un seul fichier) a partir de
presentation/sources/presentation.html : memes 13 diapositives, meme texte, meme style,
affichees une a une en plein ecran, avec les cartes interactives a la place des images de cartes.

Usage :  python build_presentation_interactive.py ["E:\\PROJET-UNIVERSITAIRE\\KEBAB_ORGANISER"]

- Les cartes (Etape 2, 3, 4) sont integrees en base64 et ouvertes dans des iframes creees
  au moment d'afficher la diapositive ; Leaflet (dossier leaflet/) est integre : pas de CDN.
- Les figures statiques et les logos sont integres en base64.
- Pour changer un texte : modifier presentation/sources/presentation.html puis relancer ce script.
Le fichier contient des donnees kebab-frites : a garder en local.
"""
import base64, json, pathlib, re, sys

ICI = pathlib.Path(__file__).resolve().parent
SOURCES = ICI.parent                      # presentation/sources
ROOT = pathlib.Path(sys.argv[1]) if len(sys.argv) > 1 else ICI.parents[2]
SORTIE = SOURCES.parent / "presentation_interactive.html"
LF = ICI / "leaflet"

# ------------------------------------------------------------------ Leaflet integre
css = (LF / "leaflet.css").read_text(encoding="utf-8")
def _img(m):
    f = LF / "images" / m.group(1).split("/")[-1]
    return "url(data:image/png;base64,%s)" % base64.b64encode(f.read_bytes()).decode()
LCSS = re.sub(r"url\((?:\./)?images/([^)]+)\)", _img, css)
LJS = (LF / "leaflet.js").read_text(encoding="utf-8").replace("//# sourceMappingURL=leaflet.js.map", "")

def carte(rel):
    t = (ROOT / rel).read_text(encoding="utf-8")
    t = re.sub(r'<link[^>]*unpkg\.com/leaflet[^>]*>', lambda m: "<style>" + LCSS + "</style>", t)
    t = re.sub(r'<script[^>]*unpkg\.com/leaflet[^>]*></script>', lambda m: "<script>" + LJS + "</script>", t)
    return base64.b64encode(t.encode("utf-8")).decode()

def data_uri(path):
    mt = "image/jpeg" if path.suffix.lower() in (".jpg", ".jpeg") else "image/png"
    return "data:%s;base64,%s" % (mt, base64.b64encode(path.read_bytes()).decode())

MAPS = {
    "points":  carte("Etape 2/carte points bruts/carte_brute_kebabs.html"),
    "densite": carte("Etape 2/carte densite 200m/carte_densite_200m.html"),
    "iso":     carte("Etape 3/gares/isochrones/sortie/visualisation/carte_isochrones.html"),
    "modele":  carte("Etape 4/modele/sortie/visualisation/interface_modele.html"),
}

# ------------------------------------------------------------------ diapositives
html = (SOURCES / "presentation.html").read_text(encoding="utf-8")

def rep(old, new):
    global html
    n = html.count(old)
    assert n == 1, "motif introuvable ou multiple (%d) : %s" % (n, old[:70])
    html = html.replace(old, new)

# logos de la couverture
rep('src="images/logo_iut_perpignan.png"', 'src="%s"' % data_uri(SOURCES / "images" / "logo_iut_perpignan.png"))
rep('src="images/logo_upvd.jpeg"', 'src="%s"' % data_uri(SOURCES / "images" / "logo_upvd.jpeg"))

# H1 : carte des 776 kebabs et carte de densite cote a cote, chiffres en dessous
rep('''  <div class="image-texte">
    <img class="fig" src="../../rapport/images/carte_densite_kebabs.png" alt="Nombre de kebabs par carreau de 200 m">
    <div class="pile">
      <div><div class="chiffre">78 %</div><div class="chiffre-l">des carreaux habités n’ont aucun kebab</div></div>
      <div><div class="chiffre">67 %</div><div class="chiffre-l">des kebabs dans 10 % des carreaux</div></div>
      <p><span class="etiquette oui">H1 confirmée</span></p>
    </div>
  </div>''', '''  <div class="cartes2">
    <figure><div class="carte-i" data-map="points"></div><figcaption>Les 776 kebabs</figcaption></figure>
    <figure><div class="carte-i" data-map="densite"></div><figcaption>Nombre de kebabs par carreau de 200 m</figcaption></figure>
  </div>
  <div class="ligne-chiffres">
    <div><span class="chiffre">78 %</span><span class="chiffre-l">des carreaux habités n’ont aucun kebab</span></div>
    <div><span class="chiffre">67 %</span><span class="chiffre-l">des kebabs dans 10 % des carreaux</span></div>
    <p><span class="etiquette oui">H1 confirmée</span></p>
  </div>''')

# H3 : zones a pied autour des grandes gares
rep('<img class="fig" src="../../rapport/images/carte_isochrones.png" alt="Zones à 4 et 10 minutes à pied des grandes gares">',
    '<div class="carte-i" data-map="iso" style="height:740px"></div>')

# Demonstration : l'interface de predictions en direct, en grand
rep('''  <div class="image-texte">
    <img class="fig" src="images/interface_modele.png" alt="Interface de prédiction : carte et simulateur">
    <div class="pile">
      <p>1. La carte : ce que prédit le modèle, puis face à la réalité.</p>
      <p>2. Clic sur un carreau près de la gare du Nord : sa fiche.</p>
      <p>3. Le simulateur : « et si on s’éloigne de la gare ? »</p>
      <p class="doux" style="font-size:26px">Fichier : Etape 4/modele/sortie/visualisation/interface_modele.html</p>
    </div>
  </div>''', '''  <div class="carte-i demo" data-map="modele"></div>
  <p class="etapes">1. La carte : ce que prédit le modèle, puis face à la réalité · 2. Clic sur un carreau près de la gare du Nord : sa fiche · 3. Le simulateur : « et si on s’éloigne de la gare ? »</p>''')
rep('<h2>Le dashboard : carte des prédictions et simulateur</h2>',
    '<h2 class="serre">Le dashboard : carte des prédictions et simulateur</h2>')
rep('<h2>Une répartition très inégale, en croissant nord-est</h2>',
    '<h2 class="serre">Une répartition très inégale, en croissant nord-est</h2>')

# figures statiques restantes -> base64
def _fig(m):
    return 'src="%s"' % data_uri((SOURCES / m.group(1)).resolve())
html = re.sub(r'src="(\.\./\.\./rapport/images/[^"]+)"', _fig, html)
assert "../../rapport" not in html and 'src="images/' not in html

# numero de page : calcule en JS (les compteurs CSS ignorent les diapos cachees)
rep(".num::after { content: counter(page); }", "")

STYLE = """
  /* ---- mode diaporama ---- */
  html, body { background: #111; height: 100%; overflow: hidden; }
  #scene { position: fixed; left: 50%; top: 50%; width: 1920px; height: 1080px; transform-origin: 0 0; }
  #scene > section { position: absolute; inset: 0; margin: 0; display: none; }
  #scene > section.on { display: block; }
  h2.serre { margin-bottom: 26px; }
  .carte-i { width: 100%; height: 720px; border: 3px solid var(--encre); background: #e9e9e9; position: relative; }
  .carte-i iframe { width: 100%; height: 100%; border: 0; display: block; }
  .carte-i.demo { height: 690px; overflow: hidden; }
  /* interface agrandie de 25 % pour rester lisible pendant l'oral */
  .carte-i.demo iframe { width: 80%; height: 80%; transform: scale(1.25); transform-origin: 0 0; }
  .cartes2 { display: grid; grid-template-columns: 1fr 1fr; gap: 40px; }
  .cartes2 figure { margin: 0; }
  .cartes2 .carte-i { height: 560px; }
  .cartes2 figcaption { font-size: 28px; color: var(--doux); text-align: center; margin-top: 6px; }
  .ligne-chiffres { display: flex; align-items: center; justify-content: space-between; gap: 40px; margin-top: 18px; }
  .ligne-chiffres > div { display: flex; align-items: baseline; gap: 18px; }
  .ligne-chiffres .chiffre { font-size: 84px; }
  .ligne-chiffres .chiffre-l { margin-top: 0; max-width: 430px; }
  .etapes { font-size: 26px; color: var(--doux); margin-top: 10px; text-align: center; line-height: 1.3; }
  /* barre de navigation, discrete */
  #nav { position: fixed; left: 0; right: 0; bottom: 0; display: flex; align-items: center; justify-content: center; gap: 14px;
         padding: 6px 12px; font: 14px Arial, sans-serif; color: #ddd; background: rgba(0,0,0,.55); opacity: .25; transition: opacity .2s; z-index: 10; }
  #nav:hover, #nav:focus-within { opacity: 1; }
  #nav button { font: inherit; color: #fff; background: #333; border: 1px solid #666; border-radius: 4px; padding: 3px 10px; cursor: pointer; }
  #points { display: flex; gap: 6px; }
  #points button { width: 12px; height: 12px; padding: 0; border-radius: 50%; background: #777; border: 0; }
  #points button.on { background: #C8102E; }
  #note-ign { position: absolute; right: 12px; font-size: 12px; color: #aaa; }
  @media print { #nav { display: none; } }
"""
rep("</style>", STYLE + "</style>")

rep("<body>", '<body>\n<div id="scene">')
SCRIPT = """</div>
<div id="nav">
  <button id="prec" title="Diapositive précédente (←)">←</button>
  <div id="points"></div>
  <span id="compteur"></span>
  <button id="suiv" title="Diapositive suivante (→ ou espace)">→</button>
  <button id="plein" title="Plein écran (F)">⛶ Plein écran</button>
  <span id="note-ign">Fond de carte IGN : connexion Internet nécessaire (sinon fond gris).</span>
</div>
<script>
const MAPS = __MAPS__;
const urls = {};
function url(k){ if(!urls[k]){ const b = Uint8Array.from(atob(MAPS[k]), c => c.charCodeAt(0));
  urls[k] = URL.createObjectURL(new Blob([b], {type: "text/html"})); } return urls[k]; }
const scene = document.getElementById("scene");
const S = [...scene.querySelectorAll(":scope > section")];
const points = document.getElementById("points"), compteur = document.getElementById("compteur");
S.forEach((s, i) => {
  const n = s.querySelector(".num"); if (n) n.textContent = i + 1;
  const b = document.createElement("button"); b.title = "Diapositive " + (i + 1); b.onclick = () => go(i); points.append(b);
});
function ajuster(){ const k = Math.min(innerWidth / 1920, innerHeight / 1080);
  scene.style.transform = `scale(${k}) translate(-50%, -50%)`; }
addEventListener("resize", ajuster); ajuster();
let cur = 0;
function charger(s){
  s.querySelectorAll(".carte-i[data-map]").forEach(d => {
    if (d.querySelector("iframe")) return;
    const f = document.createElement("iframe"); f.src = url(d.dataset.map); f.title = d.dataset.map;
    f.addEventListener("load", () => { try { f.contentWindow.addEventListener("keydown", touche, true); } catch(e){} });
    d.append(f);
  });
}
function go(i){
  cur = Math.max(0, Math.min(S.length - 1, i));
  S.forEach((s, j) => s.classList.toggle("on", j === cur));
  [...points.children].forEach((b, j) => b.classList.toggle("on", j === cur));
  compteur.textContent = (cur + 1) + " / " + S.length;
  charger(S[cur]);
  try { history.replaceState(null, "", "#" + (cur + 1)); } catch(e){}
}
function plein(){ if (document.fullscreenElement) document.exitFullscreen(); else document.documentElement.requestFullscreen(); }
function touche(e){
  const t = e.target, tag = t && t.tagName;
  if (tag === "INPUT" || tag === "SELECT" || tag === "TEXTAREA" || (t && t.isContentEditable)) return;
  const k = e.key; let fait = true;
  if (k === "ArrowRight" || k === "PageDown" || k === " ") go(cur + 1);
  else if (k === "ArrowLeft" || k === "PageUp") go(cur - 1);
  else if (k === "Home") go(0);
  else if (k === "End") go(S.length - 1);
  else if (k === "f" || k === "F") plein();
  else fait = false;
  if (fait) { e.preventDefault(); e.stopPropagation(); }
}
document.addEventListener("keydown", touche, true);
document.getElementById("prec").onclick = () => go(cur - 1);
document.getElementById("suiv").onclick = () => go(cur + 1);
document.getElementById("plein").onclick = plein;
go((parseInt(location.hash.slice(1), 10) || 1) - 1);
</script>
</body>"""
rep("</body>", SCRIPT)
html = html.replace("__MAPS__", json.dumps(MAPS))
rep("<title>SILUE PAMBA – Soutenance SAE303EMS01</title>",
    "<title>SILUE PAMBA – Soutenance SAE303EMS01 (interactive)</title>")

SORTIE.write_text(html, encoding="utf-8")
print("ecrit :", SORTIE, round(len(html) / 1e6, 1), "Mo,", html.count("<section"), "diapositives")
