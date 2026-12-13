"""cartoserie : cartes aux normes, séries chronologiques et rapport d'analyse automatiques."""
from .cartes import carte_auto
from .pays import telecharger_fond
from .series import serie_auto
from .rapport import rapport_auto
from .affichage import afficher
from .config import creer_projet, lancer_config

__all__ = ["carte_auto", "serie_auto", "rapport_auto", "lancer_config", "creer_projet", "telecharger_fond", "afficher"]
__version__ = "0.2.0"
