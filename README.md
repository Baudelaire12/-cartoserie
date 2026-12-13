# cartoserie

**Cartes choroplèthes, séries chronologiques et rapport Word automatiques, en R et en Python.**

*English: twin R and Python packages that turn a table into publication-ready choropleth maps (with Moran/LISA statistics), time series analyses with forecasts, and an editable Word/HTML report written in French. Base maps of Benin and Africa are included; boundaries of other countries are downloaded from geoBoundaries on request, or supplied as a shapefile or GeoJSON.*

![Exemple de carte : prix du maïs au Bénin](https://raw.githubusercontent.com/Baudelaire12/-cartoserie/main/images/carte.png)

## Le tutoriel en vidéo (6 minutes)

https://github.com/user-attachments/assets/59898d34-d97e-4e68-84f6-d40478931628

Installation, deux exemples avec de vraies données, puis vos propres données. [Télécharger la vidéo](https://github.com/Baudelaire12/-cartoserie/raw/medias/tutoriel-cartoserie.mp4)

## Installer

**R / RStudio** (R 4.1 ou plus)

```r
install.packages("remotes")
remotes::install_github("Baudelaire12/-cartoserie", subdir = "r/cartoserie", upgrade = "never")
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

Dans RStudio, les cartes s'affichent dans l'onglet **Plots** (flèches pour passer de l'une à l'autre) et le rapport s'ouvre dans **Word**. Dans un notebook Python, les images s'affichent dans la page. Tous les fichiers restent dans `essai/sorties`, dans votre dossier de travail.

```r
r <- lancer_config(p)          # Python : r = lancer_config(p)
afficher(r)                    # revoir les figures et rouvrir le rapport
afficher(r, dossier = TRUE)    # ouvrir aussi le dossier (Python : True)
```

Pour que rien ne s'ouvre : `lancer_config(p, ouvrir = FALSE)` (Python : `False`).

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
- `fond` : `benin_communes` (77), `benin_departements` (12), `afrique_pays` (noms français, anglais ou codes ISO3), un nom de pays (voir plus bas), ou un fichier `.shp`, `.gpkg`, `.geojson` avec `nom_fond` (colonne des noms) et, si elle existe, `zone` (région).
- `agregation` : `moyenne`, `mediane`, `somme` ; `poids` : colonne de pondération.
- `methode` : `jenks`, `quantiles`, `egaux`, ou des `bornes` choisies à la main ; `classes`, `palette`.
- `alias` : corrige un nom non reconnu, par exemple `list("Parakoo" = "Parakou")` (Python : `{"Parakoo": "Parakou"}`).
- `agrandissement` : `auto`, `aucun`, ou une liste de zones ou de lieux.

### Un autre pays
Écrivez simplement son nom : ses limites administratives sont téléchargées depuis [geoBoundaries](https://www.geoboundaries.org) et gardées dans `sorties/fonds`.

```r
carte_auto("donnees.xlsx", "region", "taux", fond = "Sénégal", niveau = 1, source = "ANSD 2025", sortie = "sorties")
```

- `niveau` : 1 pour les régions, 2 pour les départements ou préfectures, puis 3 et plus selon les pays.
- Les 54 pays d'Afrique sont disponibles au niveau 1, et tous au niveau 2 sauf la Libye et Maurice (vérifié en décembre 2026). Ailleurs, presque tous les pays sont disponibles au niveau 1 ; il manque surtout de petits territoires.
- Il faut Internet la première fois. La source et la licence du fond sont ajoutées sous la carte.
- Si plusieurs lieux portent le même nom, ils restent sans valeur et le rapport le signale.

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
