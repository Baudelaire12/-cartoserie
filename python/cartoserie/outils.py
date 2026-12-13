"""Fonctions communes : lecture, nombres et dates à la française, résultat d'une analyse."""
from __future__ import annotations
import os, re, unicodedata
from dataclasses import dataclass, field
import numpy as np
import pandas as pd


@dataclass
class Resultat:
    """Sortie commune de carte_auto() et serie_auto(), lue telle quelle par rapport_auto()."""
    titre: str
    genre: str                                                 # "carte" ou "serie"
    valeurs: dict = field(default_factory=dict)                # chiffres clés
    textes: list = field(default_factory=list)                 # (sous-titre, paragraphe)
    figures: list = field(default_factory=list)                # (fichier, légende)
    tableaux: list = field(default_factory=list)               # (titre, DataFrame)
    alertes: list = field(default_factory=list)                # points à vérifier par l'auteur
    table: pd.DataFrame | None = None

    def _repr_html_(self):                                     # affichage dans un notebook
        from .affichage import html
        return html(self)


def lire(donnees, feuille=0) -> pd.DataFrame:
    """Accepte un DataFrame ou un fichier csv, tsv, txt, xlsx, xls ou dta."""
    if isinstance(donnees, pd.DataFrame):
        return donnees.copy()
    ext = os.path.splitext(str(donnees))[1].lower()
    if not os.path.exists(donnees):
        raise FileNotFoundError(f"Fichier introuvable : {donnees}")
    if ext in (".xlsx", ".xls"):
        return pd.read_excel(donnees, sheet_name=feuille)
    if ext == ".dta":
        return pd.read_stata(donnees, convert_categoricals=False)
    if ext not in (".csv", ".tsv", ".txt"):
        raise ValueError(f"Format non pris en charge : {ext}")
    with open(donnees, encoding="utf-8-sig", errors="replace") as f:
        entete = f.readline()
    sep = max((";", "\t", ",", "|"), key=entete.count)
    try:
        return pd.read_csv(donnees, sep=sep, encoding="utf-8-sig", low_memory=False)
    except UnicodeDecodeError:
        return pd.read_csv(donnees, sep=sep, encoding="cp1252", low_memory=False)


def verifier_colonnes(df, *cols):
    manque = [c for c in cols if c is not None and c not in df.columns]
    if manque:
        raise KeyError(f"Colonne(s) absente(s) : {manque}. Colonnes disponibles : {list(df.columns)}")


def en_nombre(s: pd.Series) -> pd.Series:
    """Convertit « 1 234,5 » en 1234.5 ; un texte non numérique devient manquant."""
    if pd.api.types.is_numeric_dtype(s):
        return s.astype(float).replace([np.inf, -np.inf], np.nan)
    t = s.astype("string").str.replace(r"[\s  ]", "", regex=True)
    virgule = t.str.contains(",", na=False) & ~t.str.contains(".", regex=False, na=False)
    t = t.where(~virgule, t.str.replace(",", ".", regex=False))
    return pd.to_numeric(t, errors="coerce").astype(float)


FORMATS = [(r"\d{4}-\d{1,2}-\d{1,2}", "%Y-%m-%d"), (r"\d{1,2}/\d{1,2}/\d{4}", "%d/%m/%Y"),
           (r"\d{1,2}-\d{1,2}-\d{4}", "%d-%m-%Y"), (r"\d{4}/\d{1,2}/\d{1,2}", "%Y/%m/%d"),
           (r"\d{4}-\d{1,2}", "%Y-%m"), (r"\d{1,2}/\d{4}", "%m/%Y"), (r"\d{4}", "%Y")]


def en_date(s: pd.Series) -> pd.Series:
    """Dates ISO, françaises (jour/mois/année), « 2020-03 », « 03/2020 » ou année seule."""
    if pd.api.types.is_datetime64_any_dtype(s):
        return s.dt.tz_localize(None) if getattr(s.dt, "tz", None) else s
    if pd.api.types.is_float_dtype(s):
        s = s.astype("Int64")
    t = s.astype("string").str.strip().str.replace(r"[T ]\d{2}:\d{2}.*$", "", regex=True)
    out = pd.Series(pd.NaT, index=s.index, dtype="datetime64[ns]")
    for motif, fmt in FORMATS:
        m = t.str.fullmatch(motif).fillna(False).astype(bool)
        if m.any():
            out[m] = pd.to_datetime(t[m], format=fmt, errors="coerce")
    return out


def norm(s) -> str:
    """Clé de comparaison des noms : sans accent, casse, espace ni ponctuation."""
    s = unicodedata.normalize("NFKD", str(s)).encode("ascii", "ignore").decode().lower()
    return re.sub(r"[^a-z0-9]", "", s)


def fr(x, d=1) -> str:
    """Nombre à la française : 1 234,5 (espaces insécables)."""
    if x is None or (isinstance(x, float) and not np.isfinite(x)):
        return "n.d."
    s = f"{x:,.{d}f}".replace(",", " ").replace(".", ",")
    return s[1:] if s.startswith("-") and not re.search(r"[1-9]", s) else s


def fr_p(p) -> str:
    return "n.d." if p is None or not np.isfinite(p) else ("p < 0,001" if p < .001 else f"p = {fr(p, 3)}")


def decimales(v) -> int:
    """Nombre de décimales lisible pour une série de valeurs."""
    v = np.abs(np.asarray(v, float)); v = v[np.isfinite(v) & (v > 0)]
    if not len(v): return 0
    m = np.median(v)
    return 0 if m >= 100 else 1 if m >= 1 else 2 if m >= .1 else 3


def enumerer(noms, maxi=12) -> str:
    noms = [str(n) for n in noms]
    if len(noms) > maxi: return ", ".join(noms[:maxi]) + f" et {len(noms) - maxi} autre{'s' if len(noms) - maxi > 1 else ''}"
    return noms[0] if len(noms) == 1 else ", ".join(noms[:-1]) + " et " + noms[-1] if noms else ""


def preparer_sortie(sortie, nom):
    if not re.fullmatch(r"[\w-]+", nom):
        raise ValueError("« nom » sert de nom de fichier : lettres, chiffres, « - » et « _ » uniquement.")
    os.makedirs(sortie, exist_ok=True)
    return os.path.join(sortie, nom)
