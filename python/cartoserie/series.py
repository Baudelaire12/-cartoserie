"""Analyse automatique d'une série chronologique : contrôle, décomposition, tests, modèles, prévision."""
from __future__ import annotations
import itertools
import warnings
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from scipy import stats
from statsmodels.graphics.tsaplots import plot_acf, plot_pacf
from statsmodels.stats.diagnostic import acorr_ljungbox
from statsmodels.tsa.exponential_smoothing.ets import ETSModel
from statsmodels.tsa.seasonal import STL
from statsmodels.tsa.statespace.sarimax import SARIMAX
from statsmodels.tsa.stattools import adfuller, kpss
from .outils import (Resultat, decimales, en_date, en_nombre, enumerer, fr, fr_p, lire, preparer_sortie,
                     verifier_colonnes)

FREQ = {"journaliere": ("D", 7), "hebdomadaire": ("W-SUN", 52), "mensuelle": ("M", 12),
        "trimestrielle": ("Q", 4), "annuelle": ("Y", 1)}
MOIS = ["janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août", "septembre", "octobre",
        "novembre", "décembre"]
JOURS = ["lundi", "mardi", "mercredi", "jeudi", "vendredi", "samedi", "dimanche"]
TRIM = ["premier trimestre", "deuxième trimestre", "troisième trimestre", "quatrième trimestre"]
BLEU, ROUGE, GRISF = "#1f4e9e", "#c0392b", "#555555"


def deviner_frequence(dates):
    e = np.median(np.diff(np.sort(dates.unique())).astype("timedelta64[D]").astype(float))
    return ("journaliere" if e <= 2 else "hebdomadaire" if e <= 10 else "mensuelle" if e <= 45
            else "trimestrielle" if e <= 135 else "annuelle")


def libelle(p, freq):
    if freq == "annuelle": return str(p.year)
    if freq == "trimestrielle": return f"T{p.quarter} {p.year}"
    if freq == "mensuelle": return f"{MOIS[p.month - 1]} {p.year}"
    return p.start_time.strftime("%d/%m/%Y")


# ---- Choix des modèles -----------------------------------------------------------------------------
def aj_ets(y, m, o):
    return ETSModel(y, error="add", trend=o[0], damped_trend=o[1], seasonal=o[2],
                    seasonal_periods=m if o[2] else None).fit(disp=False)


def choisir_ets(y, m):
    """Lissage exponentiel à erreurs additives, retenu par AICc."""
    best = None
    saisons = (None, "add") if 1 < m <= 24 and len(y) >= 2 * m + 5 else (None,)
    for (t, a), s in itertools.product(((None, False), ("add", False), ("add", True)), saisons):
        try:
            r = aj_ets(y, m, (t, a, s))
        except Exception:
            continue
        if np.isfinite(r.aicc) and (best is None or r.aicc < best[0]):
            best = (r.aicc, (t, a, s))
    return best[1] if best else (None, False, None)


def force(y, m):
    """Décomposition STL et forces de tendance et de saisonnalité (0 à 1 ; Hyndman et Athanasopoulos)."""
    s = STL(y, period=m, robust=True).fit()
    R, T, S = (np.asarray(a) for a in (s.resid, s.trend, s.seasonal))
    return s, max(0., 1 - R.var() / (T + R).var()), max(0., 1 - R.var() / (S + R).var())


def kpss_p(y, reg="c"):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return kpss(y, regression=reg, nlags="auto")[1]


def aj_arima(y, o, maxiter=200):
    return SARIMAX(y, order=o[0], seasonal_order=o[1], trend=o[2]).fit(disp=False, maxiter=maxiter)


def log_utile(y):
    """Vrai si les variations sont plus stables dans le temps en logarithme qu'à l'échelle d'origine."""
    if not (y > 0).all(): return False

    def instabilite(v):
        d = np.diff(v); k = len(d) // 2; a, b = d[:k].std(ddof=1), d[k:].std(ddof=1)
        return abs(np.log(b / a)) if a > 0 and b > 0 else np.inf
    v = y.to_numpy(float); return bool(instabilite(np.log(v)) < instabilite(v))


def choisir_arima(y, m):
    """Ordres retenus par AICc, recherche pas à pas ; D selon la force saisonnière (seuil 0,64), d selon le test KPSS."""
    s = 1 < m <= 24 and len(y) >= 3 * m
    D, z = 0, np.asarray(y, float)
    if s and force(y, m)[2] > .64:
        D, z = 1, z[m:] - z[:-m]
    d = 0
    while d < 2 - D and np.ptp(z) > 0 and kpss_p(z) < .05:
        z = np.diff(z); d += 1
    # Dans SARIMAX, la constante porte sur la série différenciée : « c » y est donc la dérive
    tendances = ("c",) if d + D == 0 else (None, "c") if d + D == 1 else (None,)
    vus = {}

    def note(o):
        """AICc, sur la série déjà différenciée (d et D sont communs à tous les candidats)."""
        if o not in vus:
            p, q, P, Q, t = o; vus[o] = np.inf
            if 0 <= p <= 3 and 0 <= q <= 3 and (0 <= P <= 1 and 0 <= Q <= 1 if s else P == Q == 0) and t in tendances:
                try:
                    r = SARIMAX(z, order=(p, 0, q), seasonal_order=(P, 0, Q, m) if P + Q else (0, 0, 0, 0), trend=t).fit(disp=False, maxiter=80, cov_type="none")
                    racines = np.abs(np.concatenate([r.arroots, r.maroots]))      # modèles presque instables écartés, comme auto.arima
                    if r.mle_retvals.get("converged", True) and np.isfinite(r.aicc) and (racines > 1.01).all(): vus[o] = r.aicc
                except Exception: pass
        return vus[o]

    # Recherche pas à pas (Hyndman et Khandakar, 2008) : on part du meilleur modèle simple et on explore ses voisins
    S = int(s); c = tendances[-1]
    best = min([(0, 0, 0, 0, c), (1, 0, S, 0, c), (0, 1, 0, S, c), (2, 2, S, S, c), (0, 0, 0, 0, tendances[0])], key=note)
    while True:
        p, q, P, Q, t = best
        voisins = [(p + i, q + j, P, Q, t) for i, j in ((1, 0), (-1, 0), (0, 1), (0, -1), (1, 1), (-1, -1))]
        voisins += [(p, q, 1 - P, Q, t), (p, q, P, 1 - Q, t), (p, q, 1 - P, 1 - Q, t)] if s else []
        voisins += [(p, q, P, Q, u) for u in tendances if u != t]
        v = min(voisins, key=note)
        if not note(v) < note(best): break
        best = v
    if not np.isfinite(note(best)): return (0, 1, 0), (0, 0, 0, 0), None
    p, q, P, Q, t = best
    return (p, d, q), ((P, D, Q, m) if P + D + Q else (0, 0, 0, 0)), t


def nom_arima(o):
    (p, d, q), (P, D, Q, m), t = o
    return (f"ARIMA({p},{d},{q})" + (f"({P},{D},{Q})[{m}]" if m and P + D + Q else "")
            + ((" avec dérive" if d + D else " avec constante") if t else ""))


def nom_ets(o):
    return "ETS(A," + ("N" if not o[0] else "Ad" if o[1] else "A") + "," + ("A" if o[2] else "N") + ")"


class Modeles:
    """Ordres choisis sur les données fournies ; paramètres réestimés à chaque appel de prevoir()."""

    def __init__(self, y, m):
        self.m = m
        self.stl = m > 24 and len(y) >= 2 * m + 5      # saison longue : retirée par STL avant modélisation
        z = self._saison(y, 1)[0]
        self.mm = 1 if self.stl or m > 24 else m
        self.ets, self.ar = choisir_ets(z, self.mm), choisir_arima(z, self.mm)
        self.liste = ["Naïf", "Dérive"] + (["Naïf saisonnier"] if m > 1 and len(y) >= 2 * m else []) + ["ETS", "ARIMA"]

    def _saison(self, y, h):
        if not self.stl: return y, np.zeros(h)
        s = STL(y, period=self.m, robust=True).fit().seasonal
        return y - s, np.resize(s.to_numpy()[-self.m:], h)

    def nom(self, n):
        x = nom_ets(self.ets) if n == "ETS" else nom_arima(self.ar) if n == "ARIMA" else n
        return ("STL + " if self.stl and n in ("ETS", "ARIMA") else "") + x

    def prevoir(self, n, y, h):
        """(prévision, erreur-type, résidus, nombre de paramètres ARMA), à l'échelle de travail."""
        a = y.to_numpy(float); T = len(a); k = np.arange(1, h + 1)
        if n == "Naïf":
            r = np.diff(a)
            return np.repeat(a[-1], h), np.sqrt(np.mean(r ** 2) * k), r, 0
        if n == "Dérive":
            b = (a[-1] - a[0]) / (T - 1); r = np.diff(a) - b
            return a[-1] + b * k, np.sqrt(np.mean(r ** 2) * k * (1 + k / (T - 1))), r, 0
        if n == "Naïf saisonnier":
            m = self.m; r = a[m:] - a[:-m]
            return np.resize(a[-m:], h), np.sqrt(np.mean(r ** 2) * ((k - 1) // m + 1)), r, 0
        z, s = self._saison(y, h)
        if n == "ETS":
            f = aj_ets(z, self.mm, self.ets)
            q = f.get_prediction(start=T, end=T + h - 1).summary_frame(alpha=.05)
            bornes = np.sort(q.drop(columns="mean").to_numpy(float), axis=1)
            return q["mean"].to_numpy() + s, (bornes[:, -1] - bornes[:, 0]) / (2 * 1.959964), np.asarray(f.resid), 0
        f = aj_arima(z, self.ar); p = f.get_forecast(h); P, D, Q, S = self.ar[1]
        return (np.asarray(p.predicted_mean) + s, np.asarray(p.se_mean), np.asarray(f.resid)[self.ar[0][1] + D * S:],
                self.ar[0][0] + self.ar[0][2] + P + Q)


# ---- Fonction principale ---------------------------------------------------------------------------
def serie_auto(donnees, date, valeur, frequence="auto", agregation="moyenne", horizon=None, origines=4, log="auto",
               titre=None, unite="", source="", auteur="", decimale=None, feuille=0, sortie="sorties",
               nom="serie") -> Resultat:
    """Analyse et prévision d'une série, avec interprétation. Voir le guide (README.md)."""
    base = preparer_sortie(sortie, nom); df = lire(donnees, feuille); verifier_colonnes(df, date, valeur)
    titre = titre or valeur; res = Resultat(titre, "serie"); u = f" {unite}" if unite else ""
    d = pd.DataFrame({"d": en_date(df[date]), "v": en_nombre(df[valeur])})
    mal, nv = int(d.d.isna().sum()), int(d.v.isna().sum()); d = d.dropna().sort_values("d")
    if mal: res.alertes.append(f"{mal} date(s) non reconnue(s), lignes ignorées.")
    if nv: res.alertes.append(f"{nv} valeur(s) manquante(s) ou non numérique(s) ignorée(s).")
    if d.d.nunique() < 3: raise ValueError("Moins de 3 dates exploitables : vérifiez les colonnes de date et de valeur.")
    freq = deviner_frequence(d.d) if frequence == "auto" else frequence
    if freq not in FREQ: raise ValueError(f"frequence : auto, {', '.join(FREQ)}.")
    fonctions = {"moyenne": "mean", "mediane": "median", "somme": "sum", "derniere": "last"}
    if agregation not in fonctions: raise ValueError(f"agregation : {', '.join(fonctions)}.")
    code, m = FREQ[freq]; gr = d.groupby(d.d.dt.to_period(code)).v
    y0 = getattr(gr, fonctions[agregation])()
    y0 = y0.reindex(pd.period_range(y0.index.min(), y0.index.max(), freq=code))
    trous = y0.isna().to_numpy(); nt, n = int(trous.sum()), len(y0); besoin = max(12, 2 * m + 4 if m <= 12 else 12)
    if n < besoin: raise ValueError(f"Série trop courte : {n} périodes, il en faut au moins {besoin}.")
    if nt:
        suite = max(len(list(g)) for k, g in itertools.groupby(trous) if k)
        res.alertes.append(f"{nt} période(s) sans donnée sur {n} ({fr(100 * nt / n, 1)} %), estimée(s) par interpolation "
                           f"linéaire ; plus longue interruption : {suite} période(s)."
                           + (" Proportion élevée : résultats à prendre avec prudence." if nt / n > .1 else ""))
    nb_obs = gr.size()
    if nb_obs.max() > 3 * nb_obs.min():
        res.alertes.append(f"Le nombre d'observations par période varie de {nb_obs.min()} à {nb_obs.max()} : une partie des variations peut venir "
                           "du changement des sites ou unités relevés, et non du phénomène étudié.")
    y = y0.interpolate()
    if np.ptp(y) == 0: raise ValueError("La série est constante : aucune analyse possible.")
    dec = decimales(y) if decimale is None else int(decimale); L = lambda p: libelle(p, freq)
    positif = bool((y > 0).all()); lg = log_utile(y) if log == "auto" else bool(log)
    if lg and not positif: raise ValueError("log impossible : la série contient des valeurs nulles ou négatives.")
    z = np.log(y) if lg else y.copy(); inv = np.exp if lg else (lambda v: np.maximum(v, 0)) if positif else (lambda v: v)
    h = int(horizon or {1: 3, 4: 4, 7: 14, 12: 12, 52: 13}[m])
    if h < 1: raise ValueError("horizon doit être au moins égal à 1.")
    x = y.index.to_timestamp()
    pied = f"Source : {source or 'à préciser'}." + (f" Réalisation : {auteur.rstrip(chr(46))}." if auteur else "")
    if not source: res.alertes.append("La source des données n'est pas renseignée.")

    def garder(fig, suffixe, legende):
        fig.text(.01, .008, pied, fontsize=6.5, va="bottom")
        f = f"{base}_{suffixe}.png"; fig.savefig(f, dpi=200, facecolor="white"); plt.close(fig)
        res.figures.append((f, legende))

    style = {"axes.spines.top": False, "axes.spines.right": False, "axes.grid": True, "grid.alpha": .3, "font.size": 9}
    with plt.rc_context(style), warnings.catch_warnings():
        warnings.simplefilter("ignore")
        # 1. Description
        w = m if m > 1 else 5; ma = y.rolling(w, center=True).mean()
        fig, ax = plt.subplots(figsize=(8, 3.8)); fig.subplots_adjust(.09, .13, .98, .9)
        ax.plot(x, y, color=BLEU, lw=1.1, label="Série"); ax.plot(x, ma, color=ROUGE, lw=1.8, label=f"Moyenne mobile ({w} périodes)")
        if nt: ax.plot(x[trous], y[trous], "o", ms=3.5, mfc="white", color=GRISF, label="Valeur interpolée")
        ax.set_title(titre, fontsize=11, fontweight="bold"); ax.set_ylabel(unite or valeur); ax.legend(fontsize=8)
        garder(fig, "evolution", "Évolution de la série et moyenne mobile")
        txt = (f"La série {'journalière' if freq == 'journaliere' else freq} couvre {n} périodes, de {L(y.index[0])} à {L(y.index[-1])}. "
               f"Sa moyenne est de {fr(y.mean(), dec)}{u}, avec un minimum de {fr(y0.min(), dec)}{u} ({L(y0.idxmin())}) et un maximum de "
               f"{fr(y0.max(), dec)}{u} ({L(y0.idxmax())}).")
        if positif and freq != "journaliere" and n >= 3 * w:
            # Moyennes des premières et dernières périodes : moins sensible aux extrêmes que les deux bornes
            par_an = {"hebdomadaire": 52, "mensuelle": 12, "trimestrielle": 4, "annuelle": 1}[freq]
            tc = 100 * ((y.iloc[-w:].mean() / y.iloc[:w].mean()) ** (par_an / (n - w)) - 1); res.valeurs["croissance"] = float(tc)
            txt += f" Entre les {w} premières et les {w} dernières périodes, la variation moyenne est de {fr(tc, 1)} % par an."
        res.textes.append(("Évolution", txt))
        # 2. Décomposition
        FT = FS = np.nan
        if m > 1 and n >= 2 * m + 5:
            s, FT, FS = force(z, m)
            fig, axs = plt.subplots(4, 1, figsize=(8, 6.4), sharex=True); fig.subplots_adjust(.1, .07, .98, .93, hspace=.18)
            for a, q, t in zip(axs, (z, s.trend, s.seasonal, s.resid), ("Série" + (" (log)" if lg else ""), "Tendance", "Saison", "Reste")):
                a.plot(x, np.asarray(q), color=BLEU, lw=1); a.set_ylabel(t, fontsize=8)
            fig.suptitle(f"Décomposition STL : {titre}", fontsize=11, fontweight="bold")
            garder(fig, "decomposition", "Décomposition STL (tendance, saison, reste)")
            mot = lambda q: "forte" if q >= .64 else "modérée" if q >= .3 else "faible"
            txt = f"La tendance est {mot(FT)} (indice {fr(FT, 2)} sur 1) et la saisonnalité {mot(FS)} (indice {fr(FS, 2)})."
            if FS >= .3 and m in (4, 7, 12):
                num = y.index.month if m == 12 else y.index.quarter if m == 4 else y.index.dayofweek + 1
                noms = {12: MOIS, 4: TRIM, 7: JOURS}[m]
                sa = pd.Series(np.asarray(s.seasonal)[-5 * m:]).groupby(np.asarray(num)[-5 * m:]).mean()
                ecart = lambda q: f" ({'+' if q > 0 else ''}{fr(100 * (np.exp(q) - 1), 0)} % par rapport à la tendance)" if lg else ""
                hau, bas = noms[sa.idxmax() - 1], noms[sa.idxmin() - 1]; res.valeurs.update(saison_haut=hau, saison_bas=bas)
                txt += f" Sur les derniers cycles (cinq au plus), le point haut est : {hau}{ecart(sa.max())} ; le point bas : {bas}{ecart(sa.min())}."
            res.textes.append(("Tendance et saisonnalité", txt))
            rr = np.asarray(s.resid); q1, q3 = np.quantile(rr, [.25, .75]); e = 3 * (q3 - q1)
            ab = y.index[(rr < q1 - e) | (rr > q3 + e)]
            if len(ab): res.alertes.append(f"{len(ab)} valeur(s) atypique(s) à vérifier : {enumerer([L(p) for p in ab], 8)}. Elles ont été conservées.")
        # 3. Stationnarité
        reg = "ct" if m == 1 or FT > .64 else "c"; pa = float(adfuller(z, regression=reg, autolag="AIC")[1]); pk = float(kpss_p(z, reg))
        autour = "autour d'une tendance" if reg == "ct" else "autour d'un niveau constant"
        concl = (f"les deux tests s'accordent : la série n'est pas stationnaire {autour}, une différenciation est justifiée" if pa >= .05 and pk < .05
                 else f"les deux tests s'accordent : la série est stationnaire {autour}" if pa < .05 and pk >= .05
                 else "les deux tests ne concordent pas : la conclusion reste incertaine")
        res.textes.append(("Stationnarité", f"Test de Dickey-Fuller augmenté (hypothèse nulle : racine unitaire) : {fr_p(pa)}. Test KPSS (hypothèse nulle : "
                           f"stationnarité) : {'p ≤ 0,01' if pk <= .01 else 'p ≥ 0,10' if pk >= .1 else fr_p(pk)}. Au seuil de 5 %, {concl}."))
        zz = z.diff().dropna(); lags = min(3 * m if m > 1 else 15, len(zz) // 2 - 1, 60)
        fig, axs = plt.subplots(1, 2, figsize=(8, 3)); fig.subplots_adjust(.07, .15, .98, .88)
        plot_acf(zz, ax=axs[0], lags=lags, title="Autocorrélation", auto_ylims=True)
        plot_pacf(zz, ax=axs[1], lags=lags, title="Autocorrélation partielle", method="ywm", auto_ylims=True)
        garder(fig, "acf", "Autocorrélations de la série différenciée")
        # 4. Comparaison hors échantillon (origine glissante)
        mini = max(3 * m if m <= 24 else 2 * m + 5, 10); K = min(int(origines), (n - mini) // h)
        if K < 1:
            h1, K = max(1, min(h, n // 5)), 1
            res.alertes.append(f"Série courte : modèles comparés une seule fois, sur {h1} période(s).")
        else: h1 = h
        coupes = [n - h1 * i for i in range(K, 0, -1)]; M = Modeles(z.iloc[:coupes[0]], m); E = {q: [] for q in M.liste}
        obs = np.concatenate([y.iloc[c:c + h1].to_numpy() for c in coupes])
        for c, q in itertools.product(coupes, M.liste):
            try: E[q].append(inv(M.prevoir(q, z.iloc[:c], h1)[0]))
            except Exception: E[q].append(np.full(h1, np.nan))
        pas = m if m > 1 and coupes[0] > m else 1; a0 = y.iloc[:coupes[0]].to_numpy(); ech = np.mean(np.abs(a0[pas:] - a0[:-pas]))
        lignes = []
        for q in M.liste:
            e = obs - np.concatenate(E[q])
            lignes.append({"cle": q, "modele": M.nom(q), "rmse": np.sqrt(np.mean(e ** 2)), "mae": np.mean(np.abs(e)),
                           "mape": 100 * np.mean(np.abs(e / obs)) if (obs != 0).all() else np.nan, "mase": np.mean(np.abs(e)) / ech if ech else np.nan})
        cmp = pd.DataFrame(lignes); cmp = cmp[np.isfinite(cmp.rmse)].sort_values("rmse", kind="stable").reset_index(drop=True)
        g = cmp.iloc[0]; ref = cmp[cmp.cle.isin(["Naïf", "Naïf saisonnier"])].rmse.min(); gain = 100 * (1 - g.rmse / ref) if ref else 0.
        echelle = "en logarithme" if lg else "à l'échelle d'origine"
        res.textes.append(("Choix du modèle", f"{len(cmp)} modèles ont été comparés sur {K * h1} périodes mises de côté ({K} évaluation(s) à {h1} période(s)), {echelle}. "
            f"Le plus précis est {g.modele}, avec une erreur absolue moyenne de {fr(g.mae, max(dec, 1))}{u}"
            + (f" ({fr(g.mape, 1)} % des valeurs observées)" if np.isfinite(g.mape) else "") + ". "
            + (f"Il réduit l'erreur quadratique de {fr(gain, 0)} % par rapport à la meilleure méthode naïve." if gain >= 5
               else "Aucun modèle plus élaboré ne fait mieux que cette méthode naïve : la série est difficile à prévoir." if g.cle.startswith("Naïf")
               else "Il ne fait pas nettement mieux qu'une méthode naïve : la série est difficile à prévoir.")))
        # 5. Prévision : ordres choisis à nouveau sur toute la série
        M2 = Modeles(z, m); mu, se, r, npar = M2.prevoir(g.cle, z, h); nb = M2.nom(g.cle)
        nl = max(int(min(2 * m if m > 1 else 10, len(r) // 5)), npar + 1)
        plj = float(acorr_ljungbox(r, lags=[nl], model_df=npar).lb_pvalue.iloc[0]); pjb = float(stats.jarque_bera(r).pvalue)
        fut = pd.period_range(y.index[-1] + 1, periods=h, freq=code); q = lambda c: inv(mu + stats.norm.ppf(c) * se)
        P = pd.DataFrame({"periode": [L(p) for p in fut], "prevision": inv(mu), "bas80": q(.1), "haut80": q(.9), "bas95": q(.025), "haut95": q(.975)})
        xf = fut.to_timestamp(); k = min(n, 8 * m if m > 1 else n)
        fig, ax = plt.subplots(figsize=(8, 3.8)); fig.subplots_adjust(.09, .13, .98, .9); ax.plot(x[-k:], y.iloc[-k:], color=BLEU, lw=1.2, label="Observé")
        ax.fill_between(xf, P.bas95, P.haut95, color=ROUGE, alpha=.15, lw=0, label="Intervalle à 95 %")
        ax.fill_between(xf, P.bas80, P.haut80, color=ROUGE, alpha=.28, lw=0, label="Intervalle à 80 %"); ax.plot(xf, P.prevision, color=ROUGE, lw=1.8, label="Prévision")
        ax.set_title(f"Prévision : {titre}", fontsize=11, fontweight="bold"); ax.set_ylabel(unite or valeur); ax.legend(fontsize=8, loc="upper left")
        garder(fig, "prevision", f"Prévision à {h} période(s), modèle {nb}")
    f = P.iloc[-1]
    res.textes.append(("Prévision", f"Réestimé sur toute la série, le modèle {nb} prévoit {fr(f.prevision, dec)}{u} en {f.periode}, avec un intervalle à 95 % de "
        f"{fr(f.bas95, dec)} à {fr(f.haut95, dec)}{u}. Cette prévision prolonge les régularités passées : elle n'anticipe ni choc ni changement de politique."))
    res.textes.append(("Validité du modèle", f"Test de Ljung-Box sur les résidus : {fr_p(plj)}. "
        + ("Aucune autocorrélation résiduelle n'est détectée." if plj >= .05 else "Il reste de l'autocorrélation : le modèle n'exploite pas toute l'information.")
        + f" Test de normalité de Jarque-Bera : {fr_p(pjb)}" + ("." if pjb >= .05 else " ; les résidus ne sont pas normaux, les intervalles sont donc approximatifs.")))
    if n < 50: res.alertes.append(f"Série de {n} périodes seulement : les tests ont peu de puissance et le choix du modèle est fragile.")
    if plj < .05: res.alertes.append("Résidus autocorrélés : les intervalles de prévision peuvent être trop étroits.")
    if trous[-m:].any(): res.alertes.append("Des valeurs récentes sont interpolées : la prévision en dépend directement.")
    c2 = lambda c: cmp[c].map(lambda v: fr(v, 2)); iv = lambda a, b: [f"{fr(i, dec)} – {fr(j, dec)}" for i, j in zip(P[a], P[b])]
    res.tableaux.append(("Comparaison des modèles hors échantillon", pd.DataFrame({"Modèle": cmp.modele, "RMSE": c2("rmse"), "MAE": c2("mae"), "MAPE (%)": c2("mape"), "MASE": c2("mase")})))
    res.tableaux.append(("Prévisions", pd.DataFrame({"Période": P.periode, "Prévision": P.prevision.map(lambda v: fr(v, dec)),
                         "Intervalle à 80 %": iv("bas80", "haut80"), "Intervalle à 95 %": iv("bas95", "haut95")})))
    P.to_csv(base + "_previsions.csv", index=False, encoding="utf-8-sig")
    res.table = pd.DataFrame({"periode": [L(p) for p in y.index], "debut": x.strftime("%Y-%m-%d"), "valeur": y.to_numpy(), "interpolee": trous})
    res.table.to_csv(base + "_serie.csv", index=False, encoding="utf-8-sig")
    res.valeurs.update(n=n, frequence=freq, manquantes=nt, modele=nb, comparaison=cmp, previsions=P, force_tendance=FT, force_saison=FS,
                       adf_p=pa, kpss_p=pk, ljung_box_p=plj, moyenne=float(y.mean()))
    return res
