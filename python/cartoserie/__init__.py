"""cartoserie : cartes aux normes, séries chronologiques et rapport d'analyse automatiques."""
from .cartes import carte_auto
from .series import serie_auto
from .rapport import rapport_auto
from .config import creer_projet, lancer_config

__all__ = ["carte_auto", "serie_auto", "rapport_auto", "lancer_config", "creer_projet"]
__version__ = "0.1.0"
