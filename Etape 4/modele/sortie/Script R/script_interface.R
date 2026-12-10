# -*- coding: utf-8 -*-
# SAE - Mener une etude (kebabs a Paris)
# Etape 4 : interface interactive du modele (page HTML), version 2 (simplifiee, 21/11/2026)
#   - un seul modele : la regression logistique ; seuil fixe a 22 % (regle de la fiche)
#   - scores en francais simple (kebabs trouves, alertes justes, fiabilite = AUC)
#   - carte a 2 vues : « ce que predit le modele » / « le modele face a la realite »,
#     vrais kebabs en points (nom, adresse, note), clic = fiche claire du carreau
#   - simulateur : verdict OUI / NON, 5 curseurs, phrase « ce qui aide / ce qui freine »
#   - resume par arrondissement : kebabs reels, carreaux avec kebab reels et attendus
#
# Entrees (lecture seule) :
#   ../../donnee/donnees_modele.csv, ../../donnee/predictions_modele.csv, ../../donnee/coefficients_logistique.csv
#   ../../../../Etape 3/gares/donnee/jointure_avec_gares.csv (position et nombre de kebabs des carreaux)
#   ../../../../Etape 1/donnee/donnee fusionner/kebabs_fusion.csv (les 776 kebabs)
#   ../../../../Etape 1/donnee/donnee/gare/donnee traiter/gares_paris_propre.csv
#   ../../../../Etape 1/donnee/donnee/arrondissements/donnee brute/arrondissements_brut.geojson
# Sortie : ../visualisation/interface_modele.html (s'ouvre par double-clic, connexion Internet pour le fond de carte)
# Les predictions de la carte ne sont pas recalculees : elles viennent de script_modele.R (validation croisee par
# arrondissement). Pour le simulateur, la regression logistique sur tous les carreaux est reajustee (calcul
# identique, verifie avec coefficients_logistique.csv).
# R de base, aucun package. Lancer depuis ce dossier : Rscript script_interface.R

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
ici <- if (length(f)) dirname(normalizePath(f)) else getwd()
dossier <- file.path(ici, "..", "..")
racine <- file.path(dossier, "..", "..")
lire <- function(...) read.csv(file.path(...), sep = ";", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
d <- lire(dossier, "donnee", "donnees_modele.csv")
pr <- lire(dossier, "donnee", "predictions_modele.csv")
co <- lire(dossier, "donnee", "coefficients_logistique.csv")
j <- lire(racine, "Etape 3", "gares", "donnee", "jointure_avec_gares.csv")
k <- lire(racine, "Etape 1", "donnee", "donnee fusionner", "kebabs_fusion.csv")
g <- read.csv(file.path(racine, "Etape 1", "donnee", "donnee", "gare", "donnee traiter", "gares_paris_propre.csv"), sep = ";",
              fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, colClasses = c(codes_uic = "character"))
contours <- paste(readLines(file.path(racine, "Etape 1", "donnee", "donnee", "arrondissements", "donnee brute",
                                      "arrondissements_brut.geojson"), encoding = "UTF-8", warn = FALSE), collapse = "")
stopifnot(identical(d$idcar_200m, pr$idcar_200m), nrow(d) == 2170, nrow(k) == 776)
j <- j[match(d$idcar_200m, j$idcar_200m), ]
stopifnot(!anyNA(j$x_3035))
SEUIL <- 0.22
gg <- g[g$grande_gare == 1, ]

# ---------------------------------------------------------------- regression logistique sur tous les carreaux (simulateur)
brut <- data.frame(log_densite_population = log(d$densite_population), age_median = d$age_median,
                   taux_pauvrete = d$taux_pauvrete, taux_logement_social = d$taux_logement_social,
                   log_dist_grande_gare = log(d$dist_grande_gare))
moy <- colMeans(brut); et <- apply(brut, 2, sd)
X <- as.data.frame(scale(brut))
m <- glm(d$kebab ~ ., data = X, family = binomial)
stopifnot(max(abs(exp(coef(m)[-1]) - co$rapport_chances[co$version == "776 kebabs"])) < 1e-6)
b <- coef(m)[-1] / et; b0 <- coef(m)[1] - sum(coef(m)[-1] * moy / et)   # coefficients sur les variables brutes

# ---------------------------------------------------------------- projections EPSG:3035 (aller et retour)
A <- 6378137; Fa <- 1 / 298.257222101; E2 <- 2 * Fa - Fa^2; E <- sqrt(E2)
PHI0 <- 52 * pi / 180; LAM0 <- 10 * pi / 180; FE <- 4321000; FN <- 3210000
q_ <- function(phi) { s <- sin(phi); (1 - E2) * (s / (1 - E2 * s^2) - (1 / (2 * E)) * log((1 - E * s) / (1 + E * s))) }
QP <- q_(pi / 2); BETA0 <- asin(q_(PHI0) / QP); RQ <- A * sqrt(QP / 2)
D <- A * (cos(PHI0) / sqrt(1 - E2 * sin(PHI0)^2)) / (RQ * cos(BETA0))
vers_3035 <- function(lon, lat) {
  beta <- asin(q_(lat * pi / 180) / QP); lam <- lon * pi / 180
  B <- RQ * sqrt(2 / (1 + sin(BETA0) * sin(beta) + cos(BETA0) * cos(beta) * cos(lam - LAM0)))
  cbind(x = FE + B * D * cos(beta) * sin(lam - LAM0),
        y = FN + (B / D) * (cos(BETA0) * sin(beta) - sin(BETA0) * cos(beta) * cos(lam - LAM0)))
}
depuis_3035 <- function(x, y) {
  dx <- x - FE; dy <- y - FN
  rho <- sqrt((dx / D)^2 + (D * dy)^2); c <- 2 * asin(rho / (2 * RQ))
  beta <- asin(cos(c) * sin(BETA0) + (D * dy * sin(c) * cos(BETA0)) / rho)
  lam <- LAM0 + atan2(dx * sin(c), D * rho * cos(BETA0) * cos(c) - D^2 * dy * sin(BETA0) * sin(c))
  e4 <- E2^2; e6 <- E2^3
  phi <- beta + (E2 / 3 + 31 * e4 / 180 + 517 * e6 / 5040) * sin(2 * beta) +
    (23 * e4 / 360 + 251 * e6 / 3780) * sin(4 * beta) + (761 * e6 / 45360) * sin(6 * beta)
  cbind(lon = lam * 180 / pi, lat = phi * 180 / pi)
}

# ---------------------------------------------------------------- kebabs : carreau de chaque kebab (controle avec la jointure)
pk <- vers_3035(k$lon, k$lat)
k$idcar <- sprintf("CRS3035RES200mN%.0fE%.0f", floor(pk[, "y"] / 200) * 200, floor(pk[, "x"] / 200) * 200)
k$i <- match(k$idcar, d$idcar_200m)                    # NA = carreau sans habitant (2 kebabs)
compte <- tabulate(k$i[!is.na(k$i)], nbins = nrow(d))
ecarts <- sum(compte != j$nb_kebabs_776)
stopifnot(ecarts == 0)

# grande gare la plus proche de chaque carreau (nom)
pg <- vers_3035(gg$lon, gg$lat)
gare_proche <- apply(cbind(j$x_3035, j$y_3035), 1, function(c) which.min((pg[, "x"] - c[1])^2 + (pg[, "y"] - c[2])^2))

# ---------------------------------------------------------------- resume par arrondissement
arr <- do.call(rbind, lapply(1:20, function(a) {
  s <- d$arrondissement == a
  data.frame(a = a, carreaux = sum(s), kebabs = sum(j$nb_kebabs_776[s]), avec = sum(d$kebab[s]),
             attendus = sum(pr$p_logistique[s]))
}))

# ---------------------------------------------------------------- donnees pour la page (texte JavaScript)
num <- function(v, n = 4) ifelse(is.na(v), "null", formatC(v, format = "fg", digits = n))
js_txt <- function(x) paste0('"', gsub('"', '\\\\"', gsub("\\\\", "", x)), '"')
carreaux <- vapply(seq_len(nrow(d)), function(i) {
  c4 <- depuis_3035(j$x_3035[i] + c(-100, 100, 100, -100), j$y_3035[i] + c(-100, -100, 100, 100))
  sprintf("[[%s],%d,%d,%s,%d,%s,%s,%s,%d,%d]",
          paste(sprintf("[%.5f,%.5f]", c4[, "lat"], c4[, "lon"]), collapse = ","),
          d$arrondissement[i], j$nb_kebabs_776[i], num(pr$p_logistique[i], 6), round(j$ind[i]),
          num(d$age_median[i], 3), num(d$taux_pauvrete[i], 3), num(d$taux_logement_social[i], 3),
          d$dist_grande_gare[i], gare_proche[i] - 1)
}, "")
adresse <- trimws(paste(k$rue, ifelse(is.na(k$cp), "", k$cp)))
note <- ifelse(is.na(k$note_kf), "", sprintf("%.1f / 5 (%d avis)", k$note_kf, as.integer(k$nb_avis_kf)))
kebabs <- sprintf("[%.6f,%.6f,%s,%s,%s,%d]", k$lat, k$lon, js_txt(ifelse(k$nom == "", "(sans nom)", k$nom)),
                  js_txt(adresse), js_txt(note), ifelse(is.na(k$i), -1L, k$i - 1L))
gares <- sprintf("[%.6f,%.6f,%s]", gg$lat, gg$lon, js_txt(sub("^Paris ", "", gg$nom)))
arr_js <- sprintf("[%d,%d,%d,%d,%.1f]", arr$a, arr$carreaux, arr$kebabs, arr$avec, arr$attendus)
modele <- sprintf('{"b0":%s,"densite":%s,"age":%s,"pauvrete":%s,"logsoc":%s,"distance":%s}',
                  num(b0, 10), num(b[1], 10), num(b[2], 10), num(b[3], 10), num(b[4], 10), num(b[5], 10))
mediane <- sprintf('{"densite":%d,"age":%.1f,"pauvrete":%.1f,"logsoc":%.1f,"distance":%d}',
                   round(median(d$densite_population)), median(d$age_median), 100 * median(d$taux_pauvrete),
                   100 * median(d$taux_logement_social), round(median(d$dist_grande_gare)))
auc <- function(y, p) { r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
AUC <- auc(d$kebab, pr$p_logistique)

page <- r"---(<!doctype html>
<html lang="fr">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Modèle kebabs Paris</title>
<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css">
<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
<style>
  * { box-sizing: border-box; }
  html, body { margin: 0; height: 100%; font-family: Arial, sans-serif; font-size: 13px; color: #1d2433; background: #fff; }
  #app { display: flex; flex-direction: column; height: 100%; }
  header { display: flex; flex-wrap: wrap; align-items: center; gap: 10px 18px; padding: 10px 14px; background: #1f3864; color: #fff; }
  header h1 { font-size: 16px; margin: 0; flex: 1 1 260px; }
  header h1 small { display: block; font-weight: normal; font-size: 12px; opacity: .8; margin-top: 2px; }
  .score { display: flex; align-items: baseline; gap: 6px; }
  .score b { font-size: 20px; }
  .score span { font-size: 12px; opacity: .9; max-width: 120px; line-height: 1.2; }
  #corps { flex: 1; display: flex; min-height: 0; }
  #carte { flex: 1; min-width: 0; }
  #panneau { width: 340px; display: flex; flex-direction: column; border-left: 1px solid #dde2ea; }
  @media (max-width: 820px) { #corps { flex-direction: column; } #carte { height: 55vh; flex: none; } #panneau { width: 100%; border-left: none; } }
  .onglets { display: flex; border-bottom: 1px solid #dde2ea; background: #f4f6fa; }
  .onglet { flex: 1; text-align: center; padding: 10px 4px; cursor: pointer; font-weight: bold; color: #6b7385; border-bottom: 3px solid transparent; }
  .onglet.actif { color: #1f3864; border-bottom-color: #1f3864; background: #fff; }
  .page { display: none; padding: 14px; overflow-y: auto; flex: 1; }
  .page.actif { display: block; }
  .vide { color: #6b7385; text-align: center; padding: 30px 10px; line-height: 1.5; }
  .titre-fiche { font-size: 15px; font-weight: bold; margin-bottom: 8px; }
  .resultat { border-radius: 8px; padding: 10px 12px; color: #fff; margin-bottom: 12px; }
  .resultat b { font-size: 17px; display: block; }
  table.infos { width: 100%; border-collapse: collapse; }
  table.infos td { padding: 5px 0; border-bottom: 1px solid #eef0f4; vertical-align: top; }
  table.infos td:last-child { text-align: right; font-weight: bold; }
  .liste { margin: 6px 0 0; padding-left: 18px; color: #333; }
  .bouton { display: block; width: 100%; margin-top: 12px; background: #1f3864; color: #fff; border: none; border-radius: 6px; padding: 9px; cursor: pointer; font-size: 13px; }
  .verdict { border-radius: 10px; padding: 12px; text-align: center; color: #fff; margin-bottom: 6px; }
  .verdict b { display: block; font-size: 26px; }
  .phrase { font-size: 12px; line-height: 1.5; background: #f4f6fa; border-radius: 6px; padding: 8px 10px; margin-bottom: 6px; }
  .curseur { margin-top: 10px; }
  .curseur .haut { display: flex; justify-content: space-between; font-size: 12px; }
  .curseur .haut b { color: #1f3864; }
  .curseur input { width: 100%; margin: 3px 0 0; }
  .petits { display: flex; gap: 6px; margin-top: 12px; }
  .petits button { flex: 1; border: 1px solid #c9d2e3; background: #f4f6fa; color: #1f3864; border-radius: 6px; padding: 6px 2px; cursor: pointer; font-size: 12px; }
  table.arr { width: 100%; border-collapse: collapse; font-size: 12px; }
  table.arr th { text-align: right; font-weight: normal; color: #6b7385; padding: 4px; border-bottom: 1px solid #dde2ea; }
  table.arr th:first-child, table.arr td:first-child { text-align: left; }
  table.arr td { text-align: right; padding: 5px 4px; border-bottom: 1px solid #eef0f4; }
  table.arr tr.ligne { cursor: pointer; }
  table.arr tr.ligne:hover, table.arr tr.choisi { background: #eef3ff; }
  .plus { color: #1a9850; font-weight: bold; } .moins { color: #c0392b; font-weight: bold; }
  .note { color: #6b7385; font-size: 11px; line-height: 1.4; margin-top: 10px; }
  .vues { background: #fff; border-radius: 8px; box-shadow: 0 1px 5px rgba(0,0,0,.25); padding: 5px; display: flex; flex-direction: column; gap: 4px; }
  .vues button { border: 1px solid #dde2ea; background: #fff; border-radius: 6px; padding: 7px 10px; cursor: pointer; font-size: 12px; text-align: left; }
  .vues button.actif { background: #1f3864; color: #fff; border-color: #1f3864; }
  .vues label { font-size: 12px; padding: 4px 4px 2px; cursor: pointer; display: flex; gap: 6px; align-items: center; }
  .legende { background: #fff; border-radius: 8px; box-shadow: 0 1px 5px rgba(0,0,0,.25); padding: 7px 9px; font-size: 11px; line-height: 1.6; max-width: 230px; }
  .legende i { display: inline-block; width: 11px; height: 11px; border-radius: 2px; margin-right: 6px; vertical-align: -1px; }
  .barre { display: flex; height: 10px; width: 200px; margin: 3px 0 1px; } .barre div { flex: 1; }
  .graduation { display: flex; justify-content: space-between; width: 200px; color: #555; }
  .gare { background: none; border: none; font-weight: bold; font-size: 11px; color: #b2182b; white-space: nowrap; text-shadow: 0 0 3px #fff, 0 0 3px #fff, 0 0 3px #fff; }
  @media (max-width: 820px) { .legende { display: none; } }
</style>
</head>
<body>
<div id="app">
  <header>
    <h1>Où le modèle attend-il des kebabs ?<small>Paris découpé en 2 170 carreaux de 200 m · le modèle dit OUI au-dessus de 22 % de chances</small></h1>
    <div class="score"><b id="s-trouve"></b><span>des carreaux à kebab sont trouvés</span></div>
    <div class="score"><b id="s-juste"></b><span>des « OUI » ont vraiment un kebab</span></div>
    <div class="score"><b id="s-fiab"></b><span>fiabilité sur 1 (0,5 = hasard)</span></div>
  </header>
  <div id="corps">
    <div id="carte"></div>
    <div id="panneau">
      <div class="onglets">
        <div class="onglet actif" data-p="p-carreau">Carreau</div>
        <div class="onglet" data-p="p-simu">Simulateur</div>
        <div class="onglet" data-p="p-arr">Arrondissements</div>
      </div>
      <div class="page actif" id="p-carreau"><div class="vide">Cliquez sur un carreau de la carte<br>pour voir sa fiche.</div></div>
      <div class="page" id="p-simu">
        <div class="verdict" id="verdict"><b id="oui-non"></b><span id="chances"></span></div>
        <div class="phrase" id="phrase"></div>
        <div id="curseurs"></div>
        <div class="petits"><button id="b-med">Carreau moyen</button><button id="b-fav">Très favorable</button><button id="b-def">Peu favorable</button></div>
        <div class="note">Bougez les curseurs pour inventer un carreau. Le modèle mesure des liens, pas des causes : ce n'est pas une garantie qu'un kebab y marcherait.</div>
      </div>
      <div class="page" id="p-arr">
        <div class="note" style="margin:0 0 8px">Carreaux qui ont au moins un kebab : en vrai, et ce que le modèle attendait. Cliquez sur une ligne pour zoomer.</div>
        <table class="arr" id="table-arr"></table>
      </div>
    </div>
  </div>
</div>
<script>
const CARREAUX = [__CARREAUX__];   // [coins, arr, kebabs, proba, habitants, age, pauvrete, logsoc, distance, gare]
const KEBABS = [__KEBABS__];       // [lat, lon, nom, adresse, note, carreau]
const GARES = [__GARES__];
const ARR = [__ARR__];             // [arr, carreaux, kebabs, carreaux avec kebab, carreaux attendus]
const MODELE = __MODELE__, MEDIANE = __MEDIANE__, SEUIL = __SEUIL__, FIAB = __AUC__;
const CONTOURS = __CONTOURS__;

const PALETTE = ["#fff7bc", "#fec44f", "#fe9929", "#d95f0e", "#993404"], BORNES = [0.10, 0.22, 0.40, 0.60];
const TYPES = { vp: ["#1a9850", "Bien trouvé", "kebab attendu et présent"], fp: ["#f46d43", "Fausse alerte", "kebab attendu mais absent"],
                fn: ["#7b3294", "Inattendu", "kebab présent mais pas attendu"], vn: ["#e3e6ec", "Rien", "ni attendu ni présent"] };
const pct = x => Math.round(100 * x) + " %";
const nb = x => Math.round(x).toLocaleString("fr-FR");
const er = a => a + (a === 1 ? "er" : "e");
const couleur = p => PALETTE[BORNES.filter(b => p >= b).length];
const type = c => c[3] > SEUIL ? (c[2] > 0 ? "vp" : "fp") : (c[2] > 0 ? "fn" : "vn");

// ------------------------------------------------ scores en francais simple
(() => { const n = { vp: 0, fp: 0, fn: 0, vn: 0 }; CARREAUX.forEach(c => n[type(c)]++);
  document.getElementById("s-trouve").textContent = pct(n.vp / (n.vp + n.fn));
  document.getElementById("s-juste").textContent = pct(n.vp / (n.vp + n.fp));
  document.getElementById("s-fiab").textContent = FIAB.toLocaleString("fr-FR", { maximumFractionDigits: 2 }); })();

// ------------------------------------------------ carte
const carte = L.map("carte", { preferCanvas: true }).setView([48.857, 2.345], 12);
L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM&FORMAT=image/png&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", {
  maxZoom: 18, opacity: 0.5,
  attribution: "Fond : Plan IGN | Insee Filosofi 2021 | Kebabs : OpenStreetMap (ODbL), kebab-frites.com | Gares : SNCF | Contours : Ville de Paris (ODbL)"
}).addTo(carte);
let vue = "prediction", choisi = null, arrChoisi = null;
const formes = CARREAUX.map((c, i) => {
  const f = L.polygon(c[0], { weight: 0.3, color: "#fff", fillOpacity: 0.85 });
  f.bindTooltip(() => pct(c[3]) + " de chances · " + c[2] + " kebab" + (c[2] > 1 ? "s" : ""), { sticky: true, direction: "top", offset: [0, -6] });
  f.on("click", () => choisir(i));
  return f.addTo(carte);
});
L.geoJSON(CONTOURS, { style: { weight: 1.3, color: "#333", fill: false }, interactive: false }).addTo(carte);
const pointsKebabs = L.layerGroup(KEBABS.map(p => L.circleMarker([p[0], p[1]], { radius: 3.5, weight: 1, color: "#fff", fillColor: "#1d2433", fillOpacity: 0.9 })
  .bindPopup("<b>" + p[2] + "</b>" + (p[3] ? "<br>" + p[3] : "") + (p[4] ? "<br>Note kebab-frites : " + p[4] : ""))));
GARES.forEach(g => {
  L.circleMarker([g[0], g[1]], { radius: 6, weight: 2, color: "#fff", fillColor: "#b2182b", fillOpacity: 1, interactive: false }).addTo(carte);
  L.marker([g[0], g[1]], { interactive: false, icon: L.divIcon({ className: "gare", html: g[2], iconSize: [0, 0], iconAnchor: [-9, 6] }) }).addTo(carte);
});

const ctrlVues = L.control({ position: "topleft" });
ctrlVues.onAdd = () => {
  const d = L.DomUtil.create("div", "vues");
  d.innerHTML = "<button data-v='prediction' class='actif'>Ce que prédit le modèle</button>" +
                "<button data-v='realite'>Le modèle face à la réalité</button>" +
                "<label><input type='checkbox' id='voir-kebabs'> Voir les vrais kebabs (776)</label>";
  L.DomEvent.disableClickPropagation(d);
  d.querySelectorAll("button").forEach(b => b.onclick = () => { vue = b.dataset.v; d.querySelectorAll("button").forEach(x => x.classList.toggle("actif", x === b)); dessiner(); });
  d.querySelector("#voir-kebabs").onchange = e => e.target.checked ? pointsKebabs.addTo(carte) : pointsKebabs.remove();
  return d;
};
ctrlVues.addTo(carte);
const ctrlLegende = L.control({ position: "topright" });
ctrlLegende.onAdd = () => { const d = L.DomUtil.create("div", "legende"); d.id = "legende"; return d; };
ctrlLegende.addTo(carte);

function dessiner() {
  CARREAUX.forEach((c, i) => {
    const dans = arrChoisi === null || c[1] === arrChoisi;
    formes[i].setStyle({ fillColor: vue === "prediction" ? couleur(c[3]) : TYPES[type(c)][0], fillOpacity: dans ? 0.85 : 0.15,
                         weight: i === choisi ? 3 : 0.3, color: i === choisi ? "#000" : "#fff" });
  });
  if (choisi !== null) formes[choisi].bringToFront();
  document.getElementById("legende").innerHTML = vue === "prediction"
    ? "<b>Chances d'avoir un kebab</b><div class='barre'>" + PALETTE.map(c => "<div style='background:" + c + "'></div>").join("") +
      "</div><div class='graduation'><span>0</span><span>10</span><span>22</span><span>40</span><span>60</span><span>100 %</span></div>"
    : Object.values(TYPES).map(t => "<div><i style='background:" + t[0] + "'></i><b>" + t[1] + "</b> : " + t[2] + "</div>").join("");
}

// ------------------------------------------------ onglets
function ouvrir(id) {
  document.querySelectorAll(".onglet").forEach(o => o.classList.toggle("actif", o.dataset.p === id));
  document.querySelectorAll(".page").forEach(p => p.classList.toggle("actif", p.id === id));
}
document.querySelectorAll(".onglet").forEach(o => o.onclick = () => ouvrir(o.dataset.p));

// ------------------------------------------------ fiche d'un carreau
const RESULTATS = { vp: ["#1a9850", "✔ Bonne prédiction", "Le modèle attendait un kebab, et il y en a."],
                    fp: ["#f46d43", "Fausse alerte", "Profil favorable, mais aucun kebab : un emplacement libre possible."],
                    fn: ["#7b3294", "Kebab inattendu", "Le modèle n'en attendait pas, mais il y en a."],
                    vn: ["#6b7385", "✔ Bien écarté", "Le modèle n'attendait pas de kebab, et il n'y en a pas."] };
function choisir(i) {
  choisi = i; dessiner();
  const c = CARREAUX[i], r = RESULTATS[type(c)];
  const noms = KEBABS.filter(k => k[5] === i).map(k => "<li>" + k[2] + (k[3] ? " — " + k[3] : "") + "</li>").join("");
  document.getElementById("p-carreau").innerHTML =
    "<div class='titre-fiche'>Carreau du " + er(c[1]) + " arrondissement</div>" +
    "<div class='resultat' style='background:" + r[0] + "'><b>" + r[1] + "</b>" + r[2] + "</div>" +
    "<table class='infos'>" +
    "<tr><td>Kebabs dans le carreau</td><td>" + c[2] + "</td></tr>" +
    "<tr><td>Le modèle disait</td><td>" + (c[3] > SEUIL ? "OUI" : "NON") + " (" + pct(c[3]) + " de chances)</td></tr>" +
    "<tr><td>Habitants</td><td>" + nb(c[4]) + "</td></tr>" +
    "<tr><td>Densité</td><td>" + nb(c[4] / 0.04) + " hab./km²</td></tr>" +
    "<tr><td>Âge médian</td><td>" + c[5].toLocaleString("fr-FR", { maximumFractionDigits: 1 }) + " ans</td></tr>" +
    "<tr><td>Taux de pauvreté</td><td>" + pct(c[6]) + "</td></tr>" +
    "<tr><td>Logements sociaux par ménage</td><td>" + pct(c[7]) + "</td></tr>" +
    "<tr><td>Grande gare la plus proche</td><td>" + GARES[c[9]][2] + ", " + nb(c[8]) + " m</td></tr>" +
    "</table>" + (noms ? "<div style='margin-top:10px'><b>Les kebabs du carreau :</b><ul class='liste'>" + noms + "</ul></div>" : "") +
    "<button class='bouton' id='vers-simu'>Modifier ce carreau dans le simulateur</button>" +
    "<div class='note'>Chances calculées par un modèle qui n'avait jamais vu cet arrondissement (validation croisée).</div>";
  document.getElementById("vers-simu").onclick = () => {
    regler({ densite: c[4] / 0.04, age: c[5], pauvrete: 100 * c[6], logsoc: 100 * c[7], distance: c[8] }); ouvrir("p-simu"); };
  ouvrir("p-carreau");
}

// ------------------------------------------------ simulateur
const VARS = [
  { cle: "densite", nom: "Densité de population", unite: " hab./km²", min: 500, max: 80000, log: true, haut: "forte densité", bas: "faible densité" },
  { cle: "age", nom: "Âge médian", unite: " ans", min: 25, max: 60, pas: 0.5, haut: "population âgée", bas: "population jeune" },
  { cle: "pauvrete", nom: "Taux de pauvreté", unite: " %", min: 0, max: 50, pas: 0.5, haut: "pauvreté élevée", bas: "pauvreté faible" },
  { cle: "logsoc", nom: "Logements sociaux par ménage", unite: " %", min: 0, max: 100, pas: 1, haut: "beaucoup de logements sociaux", bas: "peu de logements sociaux" },
  { cle: "distance", nom: "Distance à la grande gare", unite: " m", min: 75, max: 7500, log: true, haut: "loin des grandes gares", bas: "grande gare proche" }
];
const val = {};
document.getElementById("curseurs").innerHTML = VARS.map(v =>
  "<div class='curseur'><div class='haut'><span>" + v.nom + "</span><b id='v-" + v.cle + "'></b></div>" +
  "<input type='range' id='c-" + v.cle + "' min='0' max='1000' step='1'></div>").join("");
const versC = (v, x) => v.log ? 1000 * Math.log(x / v.min) / Math.log(v.max / v.min) : 1000 * (x - v.min) / (v.max - v.min);
const depuisC = (v, s) => { if (v.log) return v.min * Math.pow(v.max / v.min, s / 1000);
  return Math.round((v.min + (v.max - v.min) * s / 1000) / v.pas) * v.pas; };
const terme = (cle, x) => cle === "densite" || cle === "distance" ? MODELE[cle] * Math.log(x) : cle === "age" ? MODELE.age * x : MODELE[cle] * x / 100;
function montrer(v) {
  const x = val[v.cle];
  document.getElementById("v-" + v.cle).textContent = (v.log ? nb(x < 1000 ? Math.round(x / 5) * 5 : Math.round(x / 50) * 50)
    : x.toLocaleString("fr-FR", { maximumFractionDigits: 1 })) + v.unite;
}
VARS.forEach(v => document.getElementById("c-" + v.cle).addEventListener("input", e => { val[v.cle] = depuisC(v, +e.target.value); montrer(v); calculer(); }));
function regler(p) { VARS.forEach(v => { val[v.cle] = Math.min(v.max, Math.max(v.min, p[v.cle]));
  document.getElementById("c-" + v.cle).value = versC(v, val[v.cle]); montrer(v); }); calculer(); }
function calculer() {
  let z = MODELE.b0; const effets = [];
  VARS.forEach(v => { z += terme(v.cle, val[v.cle]);
    const e = terme(v.cle, val[v.cle]) - terme(v.cle, MEDIANE[v.cle]);   // par rapport au carreau moyen (median)
    const plusHaut = val[v.cle] > MEDIANE[v.cle];
    if (Math.abs(e) > 0.1) effets.push([e, plusHaut ? v.haut : v.bas]); });
  const p = 1 / (1 + Math.exp(-z)), oui = p > SEUIL;
  const justesse = oui && p < 0.30;                  // entre 22 et 30 % : a peine plus favorable que la moyenne
  document.getElementById("oui-non").textContent = justesse ? "KEBAB : OUI DE JUSTESSE" : oui ? "KEBAB : OUI ✔" : "KEBAB : NON ✘";
  document.getElementById("chances").textContent = pct(p) + " de chances" + (justesse
    ? " : à peine plus que la moyenne de Paris (22 %)" : oui ? " (OUI au-dessus de 22 %, la moyenne de Paris)" : " (moins que la moyenne de Paris, 22 %)");
  document.getElementById("verdict").style.background = justesse ? "#8cb369" : oui ? "#1a9850" : "#6b7385";
  document.getElementById("oui-non").style.fontSize = justesse ? "19px" : "26px";
  const aide = effets.filter(e => e[0] > 0).sort((a, b) => b[0] - a[0]).map(e => e[1]);
  const frein = effets.filter(e => e[0] < 0).sort((a, b) => a[0] - b[0]).map(e => e[1]);
  document.getElementById("phrase").innerHTML = (aide.length || frein.length)
    ? "Par rapport à un carreau parisien moyen :<br>" + (aide.length ? "<span class='plus'>▲ Ce qui aide :</span> " + aide.join(", ") + "<br>" : "") +
      (frein.length ? "<span class='moins'>▼ Ce qui freine :</span> " + frein.join(", ") : "")
    : "C'est un carreau parisien moyen.";
}
document.getElementById("b-med").onclick = () => regler(MEDIANE);
document.getElementById("b-fav").onclick = () => regler({ densite: 45000, age: 34, pauvrete: 25, logsoc: 5, distance: 250 });
document.getElementById("b-def").onclick = () => regler({ densite: 8000, age: 48, pauvrete: 8, logsoc: 40, distance: 3500 });

// ------------------------------------------------ arrondissements
document.getElementById("table-arr").innerHTML =
  "<tr><th>Arr.</th><th>Kebabs</th><th>Carreaux avec kebab<br>réels / attendus</th><th>Par rapport<br>au modèle</th></tr>" +
  ARR.map(a => { const e = a[3] - a[4];
    return "<tr class='ligne' data-a='" + a[0] + "'><td>" + er(a[0]) + "</td><td>" + a[2] + "</td><td>" + a[3] + " / " + Math.round(a[4]) + "</td><td class='" +
      (e > 2 ? "plus" : e < -2 ? "moins" : "") + "'>" + (e > 2 ? "▲ plus" : e < -2 ? "▼ moins" : "= prévu") + "</td></tr>"; }).join("") +
  "<tr><td colspan='4' class='note' style='text-align:left'>« Attendus » = somme des chances prédites. Écart de plus de 2 carreaux signalé. Cliquez à nouveau pour voir tout Paris.</td></tr>";
document.querySelectorAll("#table-arr tr.ligne").forEach(tr => tr.onclick = () => {
  const a = +tr.dataset.a;
  arrChoisi = arrChoisi === a ? null : a;
  document.querySelectorAll("#table-arr tr.ligne").forEach(x => x.classList.toggle("choisi", +x.dataset.a === arrChoisi));
  if (arrChoisi === null) carte.setView([48.857, 2.345], 12);
  else carte.fitBounds(L.featureGroup(formes.filter((f, i) => CARREAUX[i][1] === a)).getBounds(), { padding: [20, 20] });
  dessiner();
});

regler(MEDIANE);
dessiner();
</script>
</body>
</html>
)---"

remplace <- function(s, cle, valeur) paste(strsplit(s, cle, fixed = TRUE)[[1]], collapse = valeur)
page <- remplace(page, "__CARREAUX__", paste(carreaux, collapse = ","))
page <- remplace(page, "__KEBABS__", paste(kebabs, collapse = ","))
page <- remplace(page, "__GARES__", paste(gares, collapse = ","))
page <- remplace(page, "__ARR__", paste(arr_js, collapse = ","))
page <- remplace(page, "__MODELE__", modele)
page <- remplace(page, "__MEDIANE__", mediane)
page <- remplace(page, "__SEUIL__", as.character(SEUIL))
page <- remplace(page, "__AUC__", sprintf("%.2f", AUC))
page <- sub("__CONTOURS__", contours, page, fixed = TRUE)
sortie <- file.path(ici, "..", "visualisation", "interface_modele.html")
con <- file(sortie, "w", encoding = "UTF-8"); writeLines(page, con); close(con)

cat("interface_modele.html :", nrow(d), "carreaux,", nrow(k), "kebabs,", file.size(sortie), "octets\n")
cat("Kebabs places dans un carreau habite :", sum(!is.na(k$i)), "; ecarts avec la jointure :", ecarts, "; AUC :", round(AUC, 3), "\n")
cat("Controle simulateur - profil median :", round(plogis(b0 + sum(b * c(log(median(d$densite_population)), median(d$age_median),
    median(d$taux_pauvrete), median(d$taux_logement_social), log(median(d$dist_grande_gare))))), 3), "\n")
print(cbind(arr[, 1:4], attendus = round(arr$attendus, 1)), row.names = FALSE)
