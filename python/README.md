# cartoserie

**Cartes choroplèthes, séries chronologiques et rapport Word automatiques, en R et en Python.**

*English: twin R and Python packages that turn a table into publication-ready choropleth maps (with Moran/LISA statistics), time series analyses with forecasts, and an editable Word/HTML report written in French. Base maps of Benin and Africa are included; any other country works with your own shapefile or GeoJSON.*

![Exemple de carte : prix du maïs au Bénin](https://raw.githubusercontent.com/Baudelaire12/-cartoserie/main/images/carte.png)

## Installer

**R / RStudio** (R 4.1 ou plus)

```r
install.packages("remotes")
remotes::install_github("Baudelaire12/-cartoserie", subdir = "r/cartoserie")
```

**Python** (3.10 ou plus)

```
pip install cartoserie
```

## Essayer tout de suite, avec de vraies données

**R**

```r
library(cartoserie)
p <- creer_projet("essai", "mais_benin")   # crée le dossier « essai »
lancer_config(p)                           # cartes, prévisions et rapport dans essai/sorties
```

**Python**

```python
from cartoserie import creer_projet, lancer_config
p = creer_projet("essai", "mais_benin")
lancer_config(p)
```

Autre exemple inclus : `"mobile_money_afrique"`.

## Voir les résultats

À la fin, la console n'affiche que quelques lignes (`carte : …`, `serie : …`) : c'est normal. **Les résultats sont des fichiers**, rangés dans `essai/sorties`, dans votre dossier de travail (`getwd()` en R, `os.getcwd()` en Python).

| Fichier | Contenu |
|---|---|
| `rapport_….docx` et `.html` | le rapport complet, à ouvrir en premier |
| `…_carte.png`, `…_lisa.png` | les cartes |
| `…_evolution.png`, `…_prevision.png`… | les graphiques |
| `….csv` | les tableaux |

Le plus simple : dans RStudio, onglet **Files**, ouvrez `essai`, puis `sorties`, et cliquez sur un fichier. Ou tapez :

**R**

```r
# Afficher la carte dans l'onglet Plots
install.packages("png")   # une seule fois
grid::grid.newpage()
grid::grid.raster(png::readPNG("essai/sorties/prix_mais_carte.png"))

# Windows : ouvrir le rapport dans Word, puis le dossier
shell.exec(normalizePath("essai/sorties/rapport_mais_benin.docx"))
shell.exec(normalizePath("essai/sorties"))

# Mac : system("open essai/sorties")      Linux : system("xdg-open essai/sorties")
```

**Python**

```python
# Dans un notebook : afficher la carte
from IPython.display import Image
Image("essai/sorties/prix_mais_carte.png")

# Windows : ouvrir le rapport dans Word
import os
os.startfile(os.path.abspath("essai/sorties/rapport_mais_benin.docx"))
```

À savoir :
- Fermez le rapport dans Word avant de relancer une analyse, sinon il ne peut pas être remplacé.
- `creer_projet()` n'écrase jamais un projet : pour recommencer, changez le nom du dossier, ou relancez seulement `lancer_config(p)`.

## Votre propre étude

1. Créez un dossier avec un modèle à remplir : `creer_projet("mon_etude")`.
2. Mettez-y vos données (`.csv`, `.xlsx` ou `.dta`), puis changez dans `modele.yaml` les noms de fichiers, de colonnes, les titres et les sources.
3. Lancez `lancer_config("mon_etude/modele.yaml")`.
4. Relisez le rapport créé dans `mon_etude/sorties` et traitez ses « Points à vérifier ».

En ligne de commande : `python -m cartoserie nouveau mon_etude`, puis `python -m cartoserie mon_etude/modele.yaml`.

## Ou fonction par fonction

```r
carte <- carte_auto("donnees.xlsx", unite_geo = "commune", variable = "taux", unite = "%",
                    source = "INStaD 2025", sortie = "sorties")
serie <- serie_auto("ventes.csv", date = "mois", valeur = "total", agregation = "somme",
                    horizon = 12, source = "Enquête", sortie = "sorties")
rapport_auto(list(carte, serie), titre = "Mon étude", auteur = "Mon nom", sortie = "sorties")
```

En Python, les mêmes appels, avec `rapport_auto([carte, serie], ...)`. En R, sans `sortie`, les fichiers vont dans un dossier temporaire.

### Réglages utiles des cartes
- `fond` : `benin_communes` (77), `benin_departements` (12), `afrique_pays` (noms français, anglais ou codes ISO3), ou un fichier `.shp`, `.gpkg`, `.geojson` avec `nom_fond` (colonne des noms) et, si elle existe, `zone` (région).
- `agregation` : `moyenne`, `mediane`, `somme` ; `poids` : colonne de pondération.
- `methode` : `jenks`, `quantiles`, `egaux`, ou des `bornes` choisies à la main ; `classes`, `palette`.
- `alias` : corrige un nom non reconnu, par exemple `list("Parakoo" = "Parakou")` (Python : `{"Parakoo": "Parakou"}`).
- `agrandissement` : `auto`, `aucun`, ou une liste de zones ou de lieux.

### Réglages utiles des séries
- `frequence` : `auto`, `journaliere`, `hebdomadaire`, `mensuelle`, `trimestrielle`, `annuelle`. Il faut au moins 12 périodes (28 mois pour une série mensuelle).
- `horizon` : nombre de périodes à prévoir ; `log` : `auto`, vrai ou faux.

## Méthodes
- **Cartes** : projection UTM choisie selon le territoire (Lambert équivalente s'il est large), Jenks exact, indice de Moran (contiguïté reine, 999 permutations), LISA (9 999 permutations, contrôle des fausses découvertes).
- **Séries** : décomposition STL, tests ADF et KPSS ; modèles naïfs, ETS et ARIMA comparés sur des périodes mises de côté, le plus précis servant à la prévision.

## Limites
- Les textes décrivent les chiffres, **ils ne connaissent pas le contexte** : relisez-les toujours.
- Une carte en aplats convient aux taux, moyennes et prix. Pour des effectifs bruts, calculez d'abord un taux.
- Les noms inconnus ne sont jamais devinés : l'outil propose, vous confirmez avec `alias`.
- R et Python donnent les mêmes valeurs, classes et indices de Moran, mais **leurs prévisions peuvent différer un peu**. Gardez un seul langage par étude.

## Données incluses
| Données | Source | Licence |
|---|---|---|
| Prix du maïs au Bénin | PAM, *Benin – Food Prices*, via HDX | CC BY-IGO |
| Rendement des céréales | Banque mondiale, `AG.YLD.CREL.KG` | CC BY 4.0 |
| Comptes mobile money | Banque mondiale, Global Findex | CC BY 4.0 |
| Communes et départements du Bénin | geoBoundaries gbOpen, ADM2 | domaine public |
| Pays d'Afrique | Natural Earth 1:50m | domaine public |

Les données ont été extraites et mises en forme sans modifier les valeurs. Les frontières dessinées n'impliquent aucune prise de position.

## Auteur et licence
Pinel Baudelaire DAHOUI. Code sous licence [MIT](LICENSE). Problème ou idée : [ouvrir une discussion](https://github.com/Baudelaire12/-cartoserie/issues).
