# cartoserie 0.2.0

* `fond` accepte un nom de pays (`"Togo"`, `"Kenya"`, `"SEN"`) et `niveau` un niveau administratif : les limites sont téléchargées depuis geoBoundaries.
* Nouvelle fonction `telecharger_fond()`.
* Les cartes et les graphiques s'affichent à l'écran et le rapport s'ouvre dans Word à la fin de `lancer_config()`. Nouvelle fonction `afficher()` pour les revoir.
* Les pays traversés par le méridien 180° (États-Unis, Russie, Fidji, Nouvelle-Zélande) sont dessinés d'un seul tenant.
* Un rapport resté ouvert dans Word ne bloque plus l'analyse : le nouveau est enregistré sous un autre nom.

# cartoserie 0.1.0

* Première version : `carte_auto()`, `serie_auto()`, `rapport_auto()`, `lancer_config()` et `creer_projet()`.
