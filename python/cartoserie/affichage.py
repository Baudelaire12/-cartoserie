"""Affichage : figures dans le notebook ou la visionneuse, rapport dans Word, dossier des résultats."""
import base64
import html as _h
import os
import subprocess
import sys

from .outils import Resultat


def _noyau():
    """Vrai dans Jupyter, Spyder ou VS Code, où les images s'affichent dans la page."""
    ip = sys.modules["IPython"].get_ipython() if "IPython" in sys.modules else None
    return ip is not None and hasattr(ip, "kernel")


def interactif():
    return _noyau() or hasattr(sys, "ps1")


def ouvrir_fichier(f):
    f = os.path.abspath(f)
    try:
        if sys.platform == "win32": os.startfile(f)
        else: subprocess.run(["open" if sys.platform == "darwin" else "xdg-open", f], check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        return True
    except (OSError, subprocess.SubprocessError):
        print(f"Ouvrez ce fichier vous-même : {f}"); return False


def html(r):
    """Titre, textes et figures d'un résultat, pour un notebook."""
    o = [f"<h3>{_h.escape(r.titre)}</h3>"] + [f"<p><b>{_h.escape(a)}</b> : {_h.escape(b)}</p>" for a, b in r.textes]
    for f, legende in r.figures:
        if os.path.isfile(f):
            with open(f, "rb") as x: b = base64.b64encode(x.read()).decode()
            o.append(f"<img alt='{_h.escape(legende, quote=True)}' style='max-width:100%;width:760px' src='data:image/png;base64,{b}'>")
    return "".join(o)


def chemin_libre(f):
    """Un rapport resté ouvert dans Word est verrouillé : on écrit alors à côté, sans rien perdre."""
    def libre(p):
        if not os.path.exists(p): return True
        try:
            with open(p, "ab"): return True
        except OSError: return False
    if libre(f): return f
    racine, ext = os.path.splitext(f); i = 2
    while not libre(f"{racine}_{i}{ext}"): i += 1
    print(f"{os.path.basename(f)} est ouvert dans un autre logiciel : le nouveau rapport est enregistré sous {os.path.basename(racine)}_{i}{ext}.")
    return f"{racine}_{i}{ext}"


def afficher(x, rapport=True, dossier=False):
    """Affiche les cartes et les graphiques, et ouvre le rapport dans Word (à défaut, dans le navigateur).

    x : résultat de lancer_config(), carte_auto() ou serie_auto(). Dans un notebook, les figures s'affichent dans la page.
    Dans une console, le rapport, qui les contient toutes, s'ouvre ; sans rapport, ce sont les images.
    """
    if isinstance(x, Resultat): R, rapports = [x], []
    elif isinstance(x, tuple) and len(x) == 2 and all(isinstance(r, Resultat) for r in x[0]): R, rapports = x
    else: raise TypeError("afficher() attend le résultat de lancer_config(), carte_auto() ou serie_auto(). Exemple : r = lancer_config(p), puis afficher(r).")
    figures = [f for r in R for f, _ in r.figures if os.path.isfile(f)]; rapports = [f for f in rapports if os.path.isfile(f)]
    if not figures and not rapports: raise FileNotFoundError("Les fichiers de ce résultat n'existent plus : relancez l'analyse.")
    if _noyau():
        from IPython.display import Image, display
        for f in figures: display(Image(filename=f, width=760))
    elif not (rapport and rapports):
        for f in figures: ouvrir_fichier(f)
    if rapport and rapports: ouvrir_fichier(next((f for f in rapports if f.endswith(".docx")), rapports[0]))
    if dossier: ouvrir_fichier(os.path.dirname(os.path.abspath((figures + rapports)[0])))
