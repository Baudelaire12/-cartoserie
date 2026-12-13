"""Lance un projet complet (cartes + séries + rapport) décrit dans un fichier YAML."""
from __future__ import annotations
import os
import shutil
import sys
import yaml
from .affichage import afficher, interactif
from .cartes import FONDS_INCLUS, carte_auto
from .pays import code_pays
from .series import serie_auto
from .rapport import rapport_auto


class Projet(tuple):
    """(résultats, fichiers du rapport), avec un affichage court dans la console."""
    def __repr__(self):
        return "Résultats dans : " + os.path.dirname(os.path.abspath(self[1][0])) + "\nPour tout revoir : afficher(r), où r est le nom donné au résultat."


def lancer_config(fichier, sortie=None, ouvrir=None):
    """Les chemins du fichier YAML partent de son dossier. Renvoie (résultats, fichiers du rapport).

    ouvrir : afficher les figures et ouvrir le rapport à la fin. Par défaut, seulement dans un notebook ou une console interactive.
    """
    with open(fichier, encoding="utf-8-sig") as f: cfg = yaml.safe_load(f) or {}
    inconnu = set(cfg) - {"projet", "cartes", "series", "rapport"}
    if inconnu: raise ValueError(f"Rubrique(s) inconnue(s) dans {fichier} : {sorted(inconnu)}")
    racine = os.path.dirname(os.path.abspath(fichier)); pr = cfg.get("projet") or {}; auteur = pr.get("auteur", "")
    chemin = lambda p: p if os.path.isabs(str(p)) else os.path.normpath(os.path.join(racine, str(p)))
    sortie = sortie or chemin(pr.get("sortie", "sorties")); R, noms = [], set()
    for genre, fonction in (("cartes", carte_auto), ("series", serie_auto)):
        for i, a in enumerate(cfg.get(genre) or [], 1):
            a = {"nom": f"{genre[:-1]}_{i}", "auteur": auteur, **a, "donnees": chemin(a["donnees"])}
            if a["nom"] in noms: raise ValueError(f"Deux analyses portent le même nom : {a['nom']}")
            noms.add(a["nom"])
            if genre == "cartes" and a.get("fond", "benin_communes") not in FONDS_INCLUS:
                f = chemin(a["fond"])  # un fichier du projet l'emporte sur un nom de pays
                if os.path.isfile(f) or code_pays(a["fond"]) is None: a["fond"] = f
            print(f"{genre[:-1]} : {a['nom']}", flush=True); R.append(fonction(sortie=sortie, **a))
    if not R: raise ValueError("Le fichier ne décrit aucune carte ni série.")
    rapports = rapport_auto(R, sortie=sortie, **{"titre": pr.get("titre", "Rapport d'analyse"), "auteur": auteur, **(cfg.get("rapport") or {})})
    print(f"Terminé. Cartes, graphiques et rapport sont dans : {os.path.abspath(sortie)}", flush=True)
    res = Projet((R, rapports))
    if interactif() if ouvrir is None else ouvrir: afficher(res)
    return res


EXEMPLES = ("modele", "mais_benin", "mobile_money_afrique")


def creer_projet(dossier, exemple="modele"):
    """Copie un modèle de projet, ou un exemple avec ses données réelles, dans un dossier. Renvoie le chemin du fichier YAML.

    exemple : "modele" (à remplir), "mais_benin" ou "mobile_money_afrique". Aucun fichier existant n'est écrasé.
    """
    if exemple not in EXEMPLES: raise ValueError(f"exemple : {', '.join(EXEMPLES)}.")
    d = os.path.join(os.path.dirname(os.path.abspath(__file__)), "exemples", exemple); fichiers = sorted(os.listdir(d))
    deja = [f for f in fichiers if os.path.exists(os.path.join(dossier, f))]
    if deja: raise FileExistsError(f"Fichier(s) déjà présent(s) dans {dossier} : {', '.join(deja)}")
    os.makedirs(dossier, exist_ok=True)
    for f in fichiers: shutil.copyfile(os.path.join(d, f), os.path.join(dossier, f))
    return os.path.join(dossier, f"{exemple}.yaml")


def principal():
    a = sys.argv[1:]
    if a and a[0] == "nouveau" and len(a) in (2, 3):
        print("Projet créé :", creer_projet(*a[1:]))
    elif len(a) == 1 and a[0].lower().endswith((".yaml", ".yml")):
        for f in lancer_config(a[0])[1]: print("Rapport :", f)
    else:
        sys.exit("Usage : python -m cartoserie projet.yaml\n   ou : python -m cartoserie nouveau DOSSIER [" + " | ".join(EXEMPLES) + "]")
