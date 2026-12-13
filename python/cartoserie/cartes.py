"""Cartes choroplèthes conformes aux usages : titre, légende, échelle, nord, source, projection."""
from __future__ import annotations
import difflib, json, os, textwrap, warnings
import numpy as np
import pandas as pd
import geopandas as gpd
import mapclassify as mc
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import matplotlib.patheffects as pe
from matplotlib.colors import to_hex, to_rgb
from matplotlib.patches import Patch, Polygon, Rectangle
from .outils import (Resultat, decimales, en_nombre, enumerer, fr, fr_p, lire, norm, preparer_sortie,
                     verifier_colonnes)
from .pays import code_pays, source_fond as source_pays, telecharger_fond

FONDS = os.path.join(os.path.dirname(os.path.abspath(__file__)), "fonds")
FONDS_INCLUS = ("benin_communes", "benin_departements", "afrique_pays")
SUD_BENIN = ["Atlantique", "Littoral", "Mono", "Couffo", "Ouémé", "Plateau"]
COTE_OUEST = ["Sénégal", "Gambie", "Guinée-Bissau", "Guinée", "Sierra Leone", "Liberia", "Côte d'Ivoire", "Ghana", "Togo", "Bénin", "Burkina Faso"]
AGRANDIR = {"benin_communes": SUD_BENIN, "benin_departements": SUD_BENIN, "afrique_pays": COTE_OUEST}
PALETTES = {"chaleur": ["#ffffcc", "#feb24c", "#f03b20", "#800026"],
            "bleu": ["#eff3ff", "#9ecae1", "#3182bd", "#08306b"],
            "vert": ["#edf8e9", "#a1d99b", "#31a354", "#00441b"],
            "violet": ["#f2f0f7", "#bcbddc", "#756bb1", "#3f007d"]}
NOMS = {3: ["Faible", "Moyen", "Élevé"], 4: ["Faible", "Modéré", "Élevé", "Très élevé"],
        5: ["Très faible", "Faible", "Moyen", "Élevé", "Très élevé"]}
LISA = {1: ("Haut-Haut (foyer de valeurs élevées)", "#d7191c"), 3: ("Bas-Bas (foyer de valeurs faibles)", "#2c7bb6"),
        2: ("Bas-Haut (bas entouré de haut)", "#abd9e9"), 4: ("Haut-Bas (haut entouré de bas)", "#fdae61"),
        0: ("Non significatif", "#eeeeee")}
GRIS = "#cfcfcf"


def couleurs(palette, k):
    anc = palette if isinstance(palette, (list, tuple)) else PALETTES[palette]
    if isinstance(palette, (list, tuple)) and len(palette) == k: return list(palette)
    rgb = np.array([to_rgb(a) for a in anc]); x = np.linspace(0, 1, len(anc))
    return [to_hex([np.interp(t, x, rgb[:, j]) for j in range(3)]) for t in np.linspace(0, 1, k)]


def est_pays(fond):
    """Vrai si fond désigne un pays à télécharger, et non un fond inclus ou un fichier."""
    return fond not in FONDS_INCLUS and not os.path.isfile(str(fond)) and not os.path.splitext(str(fond))[1] and code_pays(fond) is not None


def charger_fond(fond, nom_fond=None, zone=None, niveau=1, dossier="fonds"):
    """Retourne (geo avec colonnes nom / zone / cle, alias, source, noms portés par plusieurs unités)."""
    alias, source = {}, ""; telecharge = est_pays(fond)
    if telecharge: fond = telecharger_fond(fond, niveau, dossier); nom_fond = "shapeName"; zone = None; source = source_pays(fond)
    if fond in FONDS_INCLUS:
        g = gpd.read_file(os.path.join(FONDS, fond + ".geojson")); nom_fond = "nom"
        if fond == "benin_communes":
            zone = zone or "departement"
            with open(os.path.join(FONDS, "benin_alias.json"), encoding="utf-8") as f: alias = json.load(f)
        elif fond == "afrique_pays":
            zone = zone or "region"
            with open(os.path.join(FONDS, "afrique_alias.json"), encoding="utf-8") as f: alias = json.load(f)
        else: alias = {"Atakora": "Atacora"}
        source = "fond Natural Earth (1:50m)" if fond == "afrique_pays" else "limites administratives geoBoundaries (ADM2)"
    else:
        if not os.path.exists(str(fond)): raise FileNotFoundError(f"Fond de carte introuvable : {fond}. Indiquez un fichier, un pays (« Togo ») ou l'un de ces fonds : {', '.join(FONDS_INCLUS)}.")
        g = gpd.read_file(fond)
        if not nom_fond: raise ValueError(f"Précisez nom_fond, la colonne des noms du fond. Colonnes : {list(g.columns)}")
    verifier_colonnes(g, nom_fond, zone)
    if g.crs is None:
        raise ValueError("Le fond de carte n'a pas de système de coordonnées (fichier .prj manquant ?).")
    g = g.rename(columns={nom_fond: "nom"}) if nom_fond != "nom" else g
    g["zone"] = g[zone].astype(str) if zone else ""
    g = g[["nom", "zone", "geometry"]].copy(); g["cle"] = g.nom.map(norm)
    dbl = g.nom[g.cle.duplicated(keep=False)].unique().tolist()
    if telecharge:  # noms absents ou portés par plusieurs unités : aucune valeur ne peut leur être attribuée
        flou = g.cle.duplicated(keep=False) | (g.cle == ""); g.loc[flou, "cle"] = [f"?{i}" for i in range(int(flou.sum()))]
    elif dbl: raise ValueError(f"Noms en double dans le fond de carte : {dbl[:10]}")
    g["geometry"] = g.geometry.make_valid()
    return g, alias, source, dbl if telecharge else []


def _etendue_lon(x):
    """(ouest, est) d'un territoire coupé par le méridien 180° (États-Unis, Russie, Fidji…) : on écarte le plus grand vide en longitude."""
    x = np.unique(x); vides = np.diff(np.append(x, x[0] + 360)); i = int(np.argmax(vides))
    return (x[0], x[-1]) if i == len(x) - 1 else (x[i + 1], x[i] + 360)


def projeter(g, projection="auto"):
    if projection != "auto":
        p = g.to_crs(projection)
        if not p.crs.is_projected: raise ValueError("La projection demandée n'est pas en mètres : l'échelle serait fausse.")
        return p, str(projection)
    w = g.to_crs(4326); x0, y0, x1, y1 = w.total_bounds
    if x1 - x0 > 180:
        x0, x1 = _etendue_lon(w.get_coordinates().x); lon = ((x0 + x1) / 2 + 180) % 360 - 180
        if x1 - x0 <= 6:
            z, sud = int((lon + 180) // 6) + 1, (y0 + y1) / 2 < 0; epsg = (32700 if sud else 32600) + z
            return g.to_crs(epsg), f"WGS 84 / UTM zone {z}{'S' if sud else 'N'} (EPSG:{epsg})"
        x0 = x1 = lon
    if x1 - x0 <= 6 and x0 != x1:
        crs = w.estimate_utm_crs(); return g.to_crs(crs), f"{crs.name} (EPSG:{crs.to_epsg()})"
    lat, lon = round((y0 + y1) / 2, 2), round((x0 + x1) / 2, 2)
    return g.to_crs(f"+proj=laea +lat_0={lat} +lon_0={lon} +datum=WGS84 +units=m"), f"azimutale équivalente de Lambert ({fr(lat,2)}° ; {fr(lon,2)}°)"


def classer(v, methode="jenks", k=4, bornes=None):
    """Bornes supérieures des classes (la dernière est le maximum) et numéro de classe."""
    v = np.asarray(v, float); n = len(np.unique(v))
    if bornes is not None:
        b = np.array(sorted(float(x) for x in bornes)); cl = np.searchsorted(b, v, side="left")
        return np.append(b, max(v.max(), b[-1])), cl
    if n < 2: raise ValueError("La variable est constante : aucune classe possible.")
    k = min(k, n)
    if methode == "jenks": cl = np.asarray(mc.FisherJenks(v, k=k).yb)
    elif methode == "quantiles":
        q = np.unique(np.quantile(v, np.arange(1, k) / k)); cl = np.searchsorted(q, v, side="left")
    elif methode == "egaux":
        q = v.min() + (v.max() - v.min()) * np.arange(1, k) / k; cl = np.searchsorted(q, v, side="left")
        return np.append(q, v.max()), cl
    else: raise ValueError("methode : « jenks », « quantiles », « egaux » ou bornes manuelles.")
    _, cl = np.unique(cl, return_inverse=True)
    return np.array([v[cl == i].max() for i in range(cl.max() + 1)]), cl


def associer(df, geo, colonne, alias):
    """Relie les noms du tableau au fond. Rien n'est deviné : les noms inconnus sont signalés."""
    cles = set(geo.cle); al = {norm(a): norm(b) for a, b in alias.items()}
    faux = [b for b in al.values() if b not in cles]
    if faux: raise ValueError(f"Alias vers des noms absents du fond de carte : {faux[:10]}")
    k = df[colonne].map(norm); k = k.map(lambda s: s if s in cles else al.get(s, s))
    inconnus = []
    for n in df[colonne][~k.isin(cles)].dropna().unique():
        p = difflib.get_close_matches(norm(n), sorted(cles), n=1, cutoff=.75)
        inconnus.append((str(n), geo.nom[geo.cle == p[0]].iloc[0] if p else ""))
    return k.where(k.isin(cles)), inconnus


def agreger(d, agregation, poids):
    def f(s):
        v = s.v.to_numpy()
        if agregation == "somme": return v.sum()
        if agregation == "mediane": return np.median(v)
        return np.average(v, weights=s.w) if poids else v.mean()
    if agregation not in ("moyenne", "mediane", "somme"): raise ValueError("agregation : moyenne, mediane ou somme.")
    if poids and agregation != "moyenne": raise ValueError("Les poids ne s'appliquent qu'à la moyenne.")
    return pd.DataFrame([{"cle": k, "valeur": f(s), "n": len(s)} for k, s in d.groupby("cle")])


def _moran_local(v, voisins, graine, R=9999):
    """Quadrants (1 haut-haut, 2 bas-haut, 3 bas-bas, 4 haut-bas) et p-values par permutations conditionnelles.

    Écrit avec numpy seul : les p-values d'esda changent selon que numba est installé ou non.
    """
    rng = np.random.default_rng(graine); z = v - v.mean(); m2 = np.mean(z ** 2); n = len(z); p = np.empty(n)
    lag = np.array([z[k].mean() for k in voisins])
    for i, k in enumerate(voisins):
        autres = np.delete(z, i); nk = len(k)
        tirages = np.argpartition(rng.random((R, n - 1)), nk - 1, axis=1)[:, :nk]
        plus = int(np.sum(z[i] * autres[tirages].mean(axis=1) / m2 >= z[i] * lag[i] / m2 - 1e-9)); p[i] = (min(plus, R - plus) + 1) / (R + 1)
    return np.select([(z > 0) & (lag > 0), (z <= 0) & (lag > 0), (z <= 0) & (lag <= 0)], [1, 2, 3], 4), p


def analyse_spatiale(g, permutations=999, seuil=.05, graine=42):
    """Moran global et local (contiguïté reine, poids standardisés en ligne) sur les unités renseignées."""
    from libpysal.weights import Queen
    from esda.moran import Moran
    h = g[g.valeur.notna()].reset_index(drop=True)
    if len(h) < 10: return None
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        W = Queen.from_dataframe(h, use_index=False)
        isoles = h.nom[list(W.islands)].tolist()
        if isoles:
            h = h.drop(index=list(W.islands)).reset_index(drop=True)
            if len(h) < 10: return None
            W = Queen.from_dataframe(h, use_index=False)
        W.transform = "r"; np.random.seed(graine)
        M = Moran(h.valeur.to_numpy(), W, permutations=permutations)
    q, pl = _moran_local(h.valeur.to_numpy(float), [W.neighbors[i] for i in range(len(h))], graine)
    o = np.sort(pl); ok = o <= seuil * np.arange(1, len(o) + 1) / len(o); lim = o[ok].max() if ok.any() else -1
    h["lisa"] = np.where(pl < seuil, q, 0); h["lisa_p"] = pl; h["lisa_fdr"] = pl <= lim
    return {"I": float(M.I), "p": float(M.p_sim), "n": len(h), "isoles": isoles, "table": h[["cle", "lisa", "lisa_p", "lisa_fdr"]]}


HALO = [pe.withStroke(linewidth=2, foreground="white")]


def _pas(largeur):
    p = 10 ** np.floor(np.log10(largeur)); return max(m * p for m in (1, 2, 5) if m * p <= largeur)


def _habillage(ax, b, nord=True, part=.30):
    L, H = b[2] - b[0], b[3] - b[1]; km = _pas(L * part / 1000); y = b[1] - .065 * H; x = b[2] - km * 1000
    for i in range(2):
        ax.add_patch(Rectangle((x + i * km * 500, y), km * 500, .007 * H, fc="black" if i == 0 else "white", ec="black", lw=.8, zorder=9))
    demi = km / 2
    milieu = fr(demi, 0 if demi == int(demi) else 1) if km * 1000 >= .17 * L else ""   # barre courte : les nombres se toucheraient
    for t, s in ((0, "0"), (km * 500, milieu), (km * 1000, f"{fr(km, 0)} km")):
        ax.text(x + t, y + .011 * H, s, ha="center", va="bottom", fontsize=7, zorder=9)
    if nord:
        h = .055 * max(H, L); nx, ny = b[0] + .06 * L, b[3] - h * 1.4 - max(0, L - H) * .05
        ax.add_patch(Polygon([(nx, ny + h), (nx - h * .28, ny), (nx, ny + h * .25)], fc="black", ec="black", zorder=9))
        ax.add_patch(Polygon([(nx, ny + h), (nx + h * .28, ny), (nx, ny + h * .25)], fc="white", ec="black", zorder=9))
        ax.text(nx, ny + h * 1.08, "N", ha="center", va="bottom", fontsize=12, fontweight="bold")
    ax.set_xlim(b[0] - .05 * L, b[2] + .08 * L); ax.set_ylim(b[1] - .085 * H, b[3] + .03 * H)
    ax.set_aspect("equal"); ax.set_xticks([]); ax.set_yticks([]); ax.set_xlabel(""); ax.set_ylabel("")


def _etiqueter(ax, points, fs, gras):
    """Place les noms ; un nom qui en recouvrirait un autre est décalé et relié par un trait."""
    rendu = ax.figure.canvas.get_renderer(); cadre = ax.get_window_extent(rendu); pris = []
    ax.apply_aspect()
    for p, nom in sorted(points, key=lambda q: -q[0].y):
        o = ax.text(p.x, p.y, nom, fontsize=fs, ha="center", va="center", path_effects=HALO, zorder=8,
                    fontweight="bold" if gras else "normal")
        b = o.get_window_extent(rendu); x, y = ax.transData.transform((p.x, p.y)); choix = (0, 0)
        essais = [(0, 0)] + [(r * np.cos(a) * 1.5, r * np.sin(a)) for r in b.height * np.arange(1, 9, .5) for a in np.linspace(0, 2 * np.pi, 16, endpoint=False)]
        for dx, dy in essais:
            q = b.translated(dx, dy)
            if q.x0 > cadre.x0 and q.x1 < cadre.x1 and q.y0 > cadre.y0 and q.y1 < cadre.y1 and not any(q.overlaps(z) for z in pris):
                choix = (dx, dy); break
        pris.append(b.translated(*choix).expanded(1.02, 1.05))
        if choix != (0, 0):
            o.set_position(ax.transData.inverted().transform((x + choix[0], y + choix[1])))
            if np.hypot(*choix) > 1.6 * b.height:
                ax.plot([p.x, o.get_position()[0]], [p.y, o.get_position()[1]], color="black", lw=.5, zorder=7)


def _tracer(g, col, poignees, titre_legende, titre, pied, fichier, agrandissement, etiquettes):
    zones = g[["zone", "geometry"]].dissolve("zone") if g.zone.nunique() > 1 else None
    def couche(ax, sel=None):
        g.plot(color=col, ax=ax, edgecolor="#777777", linewidth=.35)
        vide = g[[c == GRIS for c in col]]
        if len(vide): vide.plot(ax=ax, facecolor="none", edgecolor="#9a9a9a", hatch="////", linewidth=0)
        if zones is not None: zones.boundary.plot(ax=ax, color="black", linewidth=1)
    def noms(ax, t, champ, fs, gras=False):
        _etiqueter(ax, [(r.geometry.representative_point(), getattr(r, champ)) for r in t.itertuples()], fs, gras)
    b = g.total_bounds; ratio = (b[3] - b[1]) / (b[2] - b[0]); s = g[g.zone.isin(agrandissement or []) | g.nom.isin(agrandissement or [])]
    if agrandissement and s.empty: raise ValueError(f"agrandissement : zones ou unités inconnues {agrandissement}. Zones : {sorted(g.zone.unique())}")
    haut = float(np.clip(3.9 * ratio * 1.03, 4, 8)); H = haut + 1.35; bas = .085
    if agrandissement: fig = plt.figure(figsize=(8.4, H)); a = fig.add_axes([.01, .085, .485, haut / H])
    else:
        # Une seule vue : la légende est placée à droite
        haut = float(np.clip(4.75 * ratio, 2.6, 8)); H = haut + 1.45; bas = max(.085, .55 / H)
        fig = plt.figure(figsize=(8.0, H)); a = fig.add_axes([.01, bas, .60, haut / H])
    couche(a); _habillage(a, b)
    z = zones.reset_index() if zones is not None else None
    if etiquettes == "unites": noms(a, g[~g.index.isin(s.index)], "nom", 5.6)
    elif etiquettes == "zones" and z is not None: noms(a, z[~z.zone.isin(agrandissement or [])], "zone", 7, True)
    if agrandissement:
        sb = s.total_bounds; m = .03 * max(sb[2] - sb[0], sb[3] - sb[1])
        c = fig.add_axes([.505, .085, .485, .56 * haut / H / .86]); couche(c); _habillage(c, sb, nord=False, part=.35)
        noms(c, s, "nom", 5.6)
        a.add_patch(Rectangle((sb[0] - m, sb[1] - m), sb[2] - sb[0] + 2 * m, sb[3] - sb[1] + 2 * m, fill=False, ec="#1f4e9e", lw=1.3, ls="--", zorder=9))
        for q in c.spines.values(): q.set_edgecolor("#1f4e9e")
        c.set_title("Agrandissement", fontsize=9, color="#1f4e9e")
    if zones is not None: poignees = poignees + [plt.Line2D([], [], color="black", lw=1.2, label="Limite de zone administrative")]
    fig.legend(handles=poignees, title=titre_legende, loc="upper left", bbox_to_anchor=((.503 if agrandissement else .615), bas + haut / H),
               fontsize=7.8, title_fontsize=8.4, alignment="left", framealpha=1, edgecolor="black")
    lg = fig.legends[0]; w = lg.get_window_extent(fig.canvas.get_renderer()); libre = fig.bbox.width * .995 - w.x0
    if w.width > libre:                                                 # légende trop large : on réduit le texte
        for x in [*lg.get_texts(), lg.get_title()]: x.set_fontsize(x.get_fontsize() * max(.6, .97 * libre / w.width))
    fig.suptitle(titre, fontsize=11.5, fontweight="bold", y=.985, wrap=True)
    fig.text(.01, .012, pied, fontsize=6.4, va="bottom"); fig.savefig(fichier, dpi=220, facecolor="white"); plt.close(fig)


def carte_auto(donnees, unite_geo, variable, fond="benin_communes", nom_fond=None, zone=None, agregation="moyenne",
               poids=None, methode="jenks", classes=4, bornes=None, noms_classes="auto", palette="chaleur",
               decimale=None, unite="", titre=None, legende=None, source="", source_fond="", auteur="", annee=None,
               projection="auto", alias=None, agrandissement="auto", etiquettes="auto", spatial=True, feuille=0,
               sortie="sorties", nom="carte", niveau=1) -> Resultat:
    """Produit une carte choroplèthe, l'analyse spatiale et leur interprétation. Voir le guide (README.md).

    fond : un fond inclus, un fichier, ou un pays (« Togo », « Sénégal », « KEN ») téléchargé depuis geoBoundaries ; niveau : 1 pour
    les régions, 2 pour les départements ou préfectures, etc. Le fond téléchargé est gardé dans sortie/fonds.
    """
    base = preparer_sortie(sortie, nom); df = lire(donnees, feuille); verifier_colonnes(df, unite_geo, variable, poids)
    if agrandissement == "auto": agrandissement = AGRANDIR.get(str(fond))          # petites unités illisibles sur la carte principale
    elif not agrandissement or agrandissement == "aucun": agrandissement = None
    elif isinstance(agrandissement, str): agrandissement = [agrandissement]
    telecharge = est_pays(fond); g, al, src, dbl = charger_fond(fond, nom_fond, zone, niveau, os.path.join(sortie, "fonds"))
    if etiquettes == "auto": etiquettes = "unites" if fond in ("benin_departements", "afrique_pays") or (telecharge and len(g) <= 40) else "zones"
    src = source_fond or src; titre = titre or f"{variable} par unité administrative"
    res = Resultat(titre, "carte"); u = f" {unite}" if unite else ""
    d = pd.DataFrame({unite_geo: df[unite_geo], "v": en_nombre(df[variable]), "w": en_nombre(df[poids]) if poids else 1.0})
    nv = int(d.v.isna().sum()); d["cle"], inconnus = associer(d, g, unite_geo, {**al, **(alias or {})}); flous = {norm(x) for x in dbl}
    inconnus = [x for x in inconnus if norm(x[0]) not in flous]
    perdues = int(d.cle.isna().sum()); d = d.dropna()
    if poids and (d.w <= 0).any(): d = d[d.w > 0]; res.alertes.append("Lignes de poids nul ou négatif écartées.")
    if d.empty: raise ValueError("Aucun nom du tableau ne correspond au fond de carte, ou aucune valeur numérique. "
                                 f"Noms du tableau : {df[unite_geo].astype(str).unique()[:5].tolist()} ; du fond : {g.nom[:5].tolist()}")
    if nv: res.alertes.append(f"{nv} valeur(s) manquante(s) ou non numérique(s) ignorée(s) dans « {variable} ».")
    if inconnus:
        res.alertes.append(f"{len(inconnus)} nom(s) absent(s) du fond de carte, {perdues} ligne(s) ignorée(s) : " + " ; ".join(
            f"« {a} »" + (f" (peut-être « {b} » : à confirmer avec alias)" if b else "") for a, b in inconnus[:15]) + ".")
    abimes = int(g.nom.astype(str).str.contains("[?\ufffd]").sum()) if telecharge else 0
    if abimes: res.alertes.append(f"{abimes} nom(s) du fond de carte ont perdu leurs accents à la source (« ? ») : vérifiez leur correspondance ou utilisez un autre fond.")
    if dbl: res.alertes.append(f"{len(dbl)} nom(s) porté(s) par plusieurs unités du fond de carte, laissées sans valeur : {enumerer(dbl)}.")
    g = g.merge(agreger(d, agregation, bool(poids)), on="cle", how="left"); g, proj = projeter(g, projection)
    v = g.valeur.dropna(); dec = decimales(v) if decimale is None else int(decimale)
    B, cl = classer(v, methode, classes, bornes); K = len(B)
    while dec < 6 and len({fr(x, dec) for x in B}) < K: dec += 1
    g["classe"] = pd.array([pd.NA] * len(g), dtype="Int64"); g.loc[v.index, "classe"] = cl
    nc = (NOMS.get(K) if noms_classes == "auto" else noms_classes) or [f"Classe {i+1}" for i in range(K)]
    if len(nc) != K: raise ValueError(f"noms_classes doit contenir {K} noms.")
    C = couleurs(palette, K); mini = v.min()
    etq = [f"{nc[i]} : {fr(mini if i == 0 else B[i-1], dec)} – {fr(B[i], dec)}{u}  (n = {(cl == i).sum()})" for i in range(K)]
    manq = int(g.valeur.isna().sum()); H = [Patch(fc=C[i], ec="#777777", label=etq[i]) for i in range(K)]
    if manq: H.append(Patch(fc=GRIS, ec="#777777", hatch="////", label=f"Pas de données  (n = {manq})"))
    pied = "\n".join(textwrap.fill(x, 165) for x in (f"Source : {source or 'à préciser'}" + (f" ; {src}" if src else "") + ".",
             f"Projection : {proj}." + (f" Réalisation : {(auteur + (f', {annee}' if annee else '')).rstrip('.')}." if auteur else "")) if x)
    col = [GRIS if pd.isna(c) else C[int(c)] for c in g.classe]
    _tracer(g, col, H, legende or variable, titre, pied, base + "_carte.png", agrandissement, etiquettes)
    nm = {"jenks": "seuils naturels de Jenks", "quantiles": "quantiles", "egaux": "intervalles égaux"}
    res.figures.append((base + "_carte.png", f"{titre} ({'bornes fixées' if bornes is not None else nm[methode]}, {K} classes)"))
    if not source: res.alertes.append("La source des données n'est pas renseignée : une carte doit toujours la citer.")
    # Interprétation
    t = g[g.valeur.notna()].sort_values("valeur", ascending=False); hi, lo = t.iloc[0], t.iloc[-1]; N = len(g); couv = len(t) / N
    res.textes.append(("Couverture et niveau", f"La carte renseigne {len(t)} des {N} unités du fond ({fr(100*couv, 0)} %). "
        f"Les valeurs vont de {fr(lo.valeur, dec)}{u} ({lo.nom}) à {fr(hi.valeur, dec)}{u} ({hi.nom}), avec une médiane de {fr(v.median(), dec)}{u}."))
    haut = t[t.classe == K - 1]; res.textes.append(("Répartition", f"La classe la plus élevée (au-delà de {fr(B[K-2], dec)}{u}) réunit "
        f"{len(haut)} unité(s) : {enumerer(haut.nom)}." if K > 1 and len(haut) else "Toutes les unités relèvent d'une même classe."))
    if couv < .8: res.alertes.append(f"{manq} unités sans données : la carte ne décrit pas l'ensemble du territoire.")
    faible = t[t.n < 5] if t.n.max() > 1 else t.iloc[:0]
    if len(faible): res.alertes.append(f"{len(faible)} unité(s) reposent sur moins de 5 observations : {enumerer(faible.nom)}.")
    sp = analyse_spatiale(g) if spatial else None
    res.valeurs = {"n": len(t), "bornes": [float(x) for x in B], "effectifs": [int((cl == i).sum()) for i in range(K)], "inconnus": inconnus}
    if spatial and sp is None: res.alertes.append("Analyse spatiale non réalisée : moins de 10 unités contiguës renseignées.")
    if sp:
        g = g.merge(sp["table"], on="cle", how="left"); res.valeurs.update(moran=sp["I"], moran_p=sp["p"])
        sig = sp["p"] < .05; lu = "positive : les unités voisines se ressemblent" if sp["I"] > 0 else "négative : les unités voisines s'opposent"
        res.textes.append(("Autocorrélation spatiale", f"L'indice de Moran vaut {fr(sp['I'], 3)} ({fr_p(sp['p'])}, 999 permutations, {sp['n']} unités). "
            + (f"L'autocorrélation spatiale est significative et {lu}." if sig else "Aucune autocorrélation spatiale significative n'est détectée au seuil de 5 %.")))
        phr = []
        for k, mot in ((1, "de valeurs élevées"), (3, "de valeurs faibles")):
            x = g[g.lisa == k]
            if len(x): phr.append(f"un regroupement {mot} ({enumerer(x.nom)} ; {int(x.lisa_fdr.astype(bool).sum())} sur {len(x)} après contrôle des fausses découvertes)")
        res.textes.append(("Foyers locaux", "Les indices locaux (LISA, seuil de 5 %) font ressortir " + " et ".join(phr) + "." + (" Aucun de ces foyers ne résiste à ce contrôle : ils sont à présenter comme de simples pistes." if not g.lisa_fdr[g.lisa.isin([1, 3])].astype(bool).any() else "") if phr
                           else "Aucun foyer local de valeurs élevées ou faibles n'est significatif au seuil de 5 %."))
        if sp["n"] < 30: res.alertes.append(f"Analyse spatiale sur {sp['n']} unités seulement : indices de Moran et foyers à titre indicatif.")
        if sp["isoles"]: res.alertes.append(f"Unités sans voisin renseigné, exclues de l'analyse spatiale : {enumerer(sp['isoles'])}.")
        HL = [Patch(fc=LISA[k][1], ec="#777777", label=f"{LISA[k][0]}  (n = {int((g.lisa == k).sum())})") for k in (1, 3, 2, 4, 0)]
        nd = int(g.lisa.isna().sum())
        if nd: HL.append(Patch(fc=GRIS, ec="#777777", hatch="////", label=f"Non analysé  (n = {nd})"))
        _tracer(g, [GRIS if pd.isna(x) else LISA[int(x)][1] for x in g.lisa], HL, "Moran local (p < 0,05)", f"Regroupements spatiaux : {titre[0].lower() + titre[1:]}",
                "Contiguïté reine, poids standardisés en ligne, 9 999 permutations, sans correction pour tests multiples.\n" + pied, base + "_lisa.png", agrandissement, etiquettes)
        res.figures.append((base + "_lisa.png", "Foyers locaux (indices de Moran locaux, seuil de 5 %, sans correction pour tests multiples)"))
    g["n"] = g.n.astype("Int64"); T = g.drop(columns=["geometry", "cle"]).sort_values("valeur", ascending=False); T["classe"] = [None if pd.isna(c) else nc[int(c)] for c in T.classe]
    if "lisa" in T: T["lisa"] = [None if pd.isna(x) else LISA[int(x)][0].split(" (")[0] for x in T.lisa]
    T.to_csv(base + "_tableau.csv", index=False, encoding="utf-8-sig"); res.table = T.reset_index(drop=True)
    top = T.dropna(subset=["valeur"]).head(10); ent = {"nom": "Unité", "zone": "Zone", "n": "Observations", "valeur": f"Valeur{f' ({unite})' if unite else ''}", "classe": "Classe"}
    top = top[[c for c in ent if not (c == "zone" and g.zone.nunique() < 2) and not (c == "n" and t.n.max() == 1)]].assign(valeur=top.valeur.map(lambda x: fr(x, dec))).rename(columns=ent)
    res.tableaux.append(("Les dix valeurs les plus élevées", top))
    return res
