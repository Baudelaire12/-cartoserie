"""Fonds de carte des pays, téléchargés depuis geoBoundaries (gbOpen)."""
from __future__ import annotations
import json, os, ssl, urllib.error, urllib.request
import certifi
from .outils import norm

API = "https://www.geoboundaries.org/api/current/gbOpen/{}/ADM{}/"


def code_pays(pays):
    """Code ISO3 d'un pays nommé en français, en anglais ou par son code ; None s'il est inconnu."""
    with open(os.path.join(os.path.dirname(os.path.abspath(__file__)), "fonds", "pays.json"), encoding="utf-8") as f: return json.load(f).get(norm(pays))


def _ouvrir(url):
    q = urllib.request.Request(url, headers={"User-Agent": "cartoserie"})
    # certifi d'abord : le magasin de certificats de Windows contient parfois des copies périmées ; puis celui du système
    for ca in (certifi.where(), None):
        try:
            with urllib.request.urlopen(q, timeout=120, context=ssl.create_default_context(cafile=ca)) as r: return r.read()
        except urllib.error.URLError as e:
            if ca is None or not isinstance(getattr(e, "reason", None), ssl.SSLError): raise


def telecharger_fond(pays, niveau=1, dossier="fonds"):
    """Télécharge les limites administratives d'un pays et renvoie le chemin du fichier GeoJSON.

    niveau : 1 (régions), 2 (départements, préfectures...), puis 3 et plus selon les pays. Un fichier déjà présent
    n'est pas téléchargé de nouveau. La colonne des noms s'appelle shapeName ; la source est dans le fichier .json voisin.
    """
    iso = code_pays(pays)
    if iso is None: raise ValueError(f"Pays inconnu : {pays}. Essayez son nom français ou anglais, ou son code à trois lettres.")
    if int(niveau) not in range(0, 6): raise ValueError("niveau : un entier de 0 à 5.")
    base = os.path.join(dossier, f"{iso}_ADM{int(niveau)}"); f = base + ".geojson"
    if os.path.exists(f) and os.path.exists(base + ".json"): return f
    try:
        m = json.loads(_ouvrir(API.format(iso, int(niveau)))); g = _ouvrir(m["simplifiedGeometryGeoJSON"]); json.loads(g)
    except urllib.error.HTTPError as e:
        if e.code == 404: raise ValueError(f"geoBoundaries n'a pas de niveau {niveau} pour {pays} ({iso}). Essayez un niveau plus petit.") from None
        raise ConnectionError(f"geoBoundaries ne répond pas correctement (erreur {e.code}). Réessayez plus tard.") from None
    except (OSError, KeyError, ValueError) as e:
        raise ConnectionError(f"Téléchargement du fond de carte impossible : vérifiez la connexion Internet ({e}).") from None
    os.makedirs(dossier, exist_ok=True)
    infos = {"pays": iso, "niveau": int(niveau), "annee": m.get("boundaryYearRepresented", ""), "source": m.get("boundarySource", ""), "licence": m.get("boundaryLicense", "")}
    with open(f, "wb") as h: h.write(g)
    with open(base + ".json", "w", encoding="utf-8") as h: json.dump(infos, h, ensure_ascii=False, indent=1)
    return f


def source_fond(f):
    with open(os.path.splitext(f)[0] + ".json", encoding="utf-8") as h: i = json.load(h)
    return f"geoBoundaries, {i['pays']} ADM{i['niveau']}, {i['annee']} ({i['source']} ; {i['licence']})"
