"""Les séries de ce fichier sont fabriquées : elles servent à vérifier le code, jamais à un rapport."""
import os
import numpy as np, pandas as pd, pytest
import cartoserie as cs
from cartoserie.cartes import FONDS, classer
from cartoserie.outils import en_date, en_nombre, fr

BJ = os.path.join(FONDS, "benin_communes.geojson")

def communes():
    import geopandas as gpd
    return gpd.read_file(BJ).nom.tolist()

def serie(freq, n, m, bruit=1.0):
    t = np.arange(n); g = np.random.default_rng(1)
    return pd.DataFrame({"d": pd.date_range("2015-01-01", periods=n, freq=freq), "v": 100 + .2 * t + 10 * np.sin(2 * np.pi * t / max(m, 2)) + g.normal(0, bruit, n)})

def test_nombres_et_dates():
    assert en_nombre(pd.Series(["1 234,5", "12.5", "x"])).tolist()[:2] == [1234.5, 12.5]
    d = en_date(pd.Series(["05/03/2020", "2020-03", "2020", "2020-03-05T00:00:00", "31/02/2020", "abc"]))
    assert [str(x)[:10] for x in d] == ["2020-03-05", "2020-03-01", "2020-01-01", "2020-03-05", "NaT", "NaT"]
    assert fr(1234.5) == "1 234,5" and fr(-.01, 1) == "0,0"

def test_classes():
    v = np.array([1, 2, 3, 10, 11, 12, 50, 51]); b, c = classer(v, "jenks", 3)
    assert b.tolist() == [3, 12, 51] and np.bincount(c).tolist() == [3, 3, 2]
    for mth in ("quantiles", "egaux"): assert classer(v, mth, 4)[0][-1] == 51
    assert classer(v, bornes=[5, 20])[1].tolist() == [0, 0, 0, 1, 1, 1, 2, 2]
    with pytest.raises(ValueError): classer(np.ones(5))

def test_carte_noms_inconnus_et_manquants(tmp_path):
    n = communes(); df = pd.DataFrame({"c": n[:40] + ["Parakoo", "Lagos"], "v": ["1,5"] + list(range(1, 40)) + [5, 5]}); df["v"] = df.v.astype(str)
    df.loc[3, "v"] = ""; r = cs.carte_auto(df, "c", "v", sortie=tmp_path, source="essai")
    assert r.valeurs["n"] == 39 and dict(r.valeurs["inconnus"])["Parakoo"] == "Parakou" and dict(r.valeurs["inconnus"])["Lagos"] == ""
    assert any("absent(s) du fond" in a for a in r.alertes) and all(os.path.getsize(f) > 10000 for f, _ in r.figures)
    r2 = cs.carte_auto(df, "c", "v", sortie=tmp_path, source="x", alias={"Parakoo": "Parakou"}, spatial=False); assert r2.valeurs["n"] >= 39

def test_carte_ponderee_et_erreurs(tmp_path):
    n = communes(); df = pd.DataFrame({"c": [n[0], n[0], n[1]], "v": [10, 20, 5], "w": [3, 1, 1]})
    r = cs.carte_auto(df, "c", "v", poids="w", sortie=tmp_path, fond=BJ, nom_fond="nom"); assert r.table.valeur.max() == 12.5
    with pytest.raises(KeyError): cs.carte_auto(df, "commune", "v", sortie=tmp_path)
    with pytest.raises(ValueError): cs.carte_auto(df.assign(c="inconnu"), "c", "v", sortie=tmp_path)

@pytest.mark.parametrize("freq,n,m,nom", [("D", 120, 7, "journaliere"), ("W", 170, 52, "hebdomadaire"), ("MS", 72, 12, "mensuelle"), ("QS", 40, 4, "trimestrielle"), ("YS", 25, 1, "annuelle")])
def test_frequences(tmp_path, freq, n, m, nom):
    r = cs.serie_auto(serie(freq, n, m), "d", "v", sortie=tmp_path, source="essai"); P = r.valeurs["previsions"]
    assert r.valeurs["frequence"] == nom and r.valeurs["n"] == n and np.isfinite(P.drop(columns="periode").to_numpy()).all()
    assert (P.bas95 < P.bas80).all() and (P.bas80 < P.prevision).all() and (P.prevision < P.haut80).all() and (P.haut80 < P.haut95).all()

def test_serie_retrouve_saison(tmp_path):
    r = cs.serie_auto(serie("MS", 96, 12), "d", "v", sortie=tmp_path, source="essai"); assert r.valeurs["force_saison"] > .9 and r.valeurs["saison_haut"] == "avril"
    vrai = 100 + .2 * np.arange(96, 108) + 10 * np.sin(2 * np.pi * np.arange(96, 108) / 12); assert np.abs(r.valeurs["previsions"].prevision - vrai).max() < 4

def test_serie_negative_trous_et_erreurs(tmp_path):
    d = serie("MS", 60, 12); d["v"] -= 105; d = d.drop(index=[20, 21]); r = cs.serie_auto(d, "d", "v", sortie=tmp_path, source="x"); assert r.valeurs["manquantes"] == 2 and r.valeurs["n"] == 60
    for k in (dict(donnees=d.head(8)), dict(donnees=d.assign(v=3)), dict(donnees=d, log=True)):
        with pytest.raises(ValueError): cs.serie_auto(**{**dict(date="d", valeur="v", sortie=tmp_path), **k})

def test_rapport(tmp_path):
    r = cs.serie_auto(serie("YS", 25, 1), "d", "v", titre="A & <B>", sortie=tmp_path, source="x"); f = cs.rapport_auto(r, titre="T", introduction="Intro", conclusion="Fin", sortie=tmp_path)
    assert [os.path.splitext(x)[1] for x in f] == [".docx", ".html"] and "A &amp; &lt;B&gt;" in open(f[1], encoding="utf-8").read()
    with pytest.raises(ValueError): cs.rapport_auto(r, formats="pdf", sortie=tmp_path)

def test_derive_lineaire():
    """La dérive d'un ARIMA(0,1,0) prolonge la pente moyenne : (y_n - y_1) / (n - 1), sans courbure."""
    from cartoserie.series import aj_arima
    y = pd.Series(np.cumsum(np.random.default_rng(0).normal(2, 1, 60))); p = np.asarray(aj_arima(y, ((0, 1, 0), (0, 0, 0, 0), "c")).forecast(5))
    assert np.allclose(np.diff(p), (y.iloc[-1] - y.iloc[0]) / 59, atol=.05)

def test_afrique_codes_iso_et_noms(tmp_path):
    df = pd.DataFrame({"p": ["BEN", "Togo", "Ivory Coast", "Congo, Dem. Rep.", "Égypte", "Atlantide"], "v": range(6)})
    r = cs.carte_auto(df, "p", "v", fond="afrique_pays", sortie=tmp_path, source="essai", spatial=False); assert r.valeurs["n"] == 5 and [a for a, _ in r.valeurs["inconnus"]] == ["Atlantide"]

def test_creer_projet(tmp_path):
    p = cs.creer_projet(tmp_path / "a", "mobile_money_afrique"); R, f = cs.lancer_config(p)
    assert R[0].valeurs["n"] == 37 and not R[0].valeurs["inconnus"] and all(os.path.getsize(x) > 10000 for x in f)
    assert os.path.exists(cs.creer_projet(tmp_path / "b"))
    with pytest.raises(FileExistsError): cs.creer_projet(tmp_path / "b")

def test_foyers_locaux(tmp_path):
    import geopandas as gpd
    g = gpd.read_file(BJ); y = g.to_crs(32631).representative_point().y  # valeurs croissantes du sud au nord
    t = cs.carte_auto(pd.DataFrame({"c": g.nom, "v": (y - y.min()) / 1e4}), "c", "v", sortie=tmp_path, source="essai").table
    assert t.lisa_p.between(1e-4, .5001).all() and t.lisa.iloc[0].startswith("Haut-Haut") and t.lisa.iloc[-1].startswith("Bas-Bas")

def test_fond_par_pays(tmp_path):
    """Sans Internet : un fond fabriqué est placé là où l'outil garde ses téléchargements."""
    import json
    from cartoserie.pays import code_pays
    assert [code_pays(p) for p in ("Sénégal", "Kenya", "CIV", "ivory coast", "Narnia", "nan")] == ["SEN", "KEN", "CIV", "CIV", None, None]
    d = tmp_path / "fonds"; d.mkdir(); carre = lambda i: [[[i, 0], [i + 1, 0], [i + 1, 1], [i, 1], [i, 0]]]
    f = {"type": "FeatureCollection", "features": [{"type": "Feature", "properties": {"shapeName": n}, "geometry": {"type": "Polygon", "coordinates": carre(i)}} for i, n in enumerate(["Nord", "Sud", "Centre", "Bassa", "Bassa"])]}
    (d / "TGO_ADM2.geojson").write_text(json.dumps(f), encoding="utf-8"); (d / "TGO_ADM2.json").write_text(json.dumps({"pays": "TGO", "niveau": 2, "annee": "2020", "source": "S", "licence": "L"}), encoding="utf-8")
    r = cs.carte_auto(pd.DataFrame({"c": ["Nord", "Sud", "Centre", "Bassa"], "v": [1, 2, 3, 4]}), "c", "v", fond="Togo", niveau=2, sortie=tmp_path, source="essai")
    assert r.valeurs["n"] == 3 and r.valeurs["inconnus"] == [] and any("plusieurs unités" in a for a in r.alertes)
    with pytest.raises(ValueError): cs.telecharger_fond("Narnia")
    with pytest.raises(FileNotFoundError): cs.carte_auto(pd.DataFrame({"c": ["a"], "v": [1]}), "c", "v", fond="Narnia", sortie=tmp_path)


def test_afficher(tmp_path, monkeypatch):
    from cartoserie import affichage, afficher, config, creer_projet, lancer_config
    vus = []; monkeypatch.setattr(affichage, "ouvrir_fichier", lambda f: vus.append(os.path.basename(f)))
    p = creer_projet(tmp_path / "e", "mobile_money_afrique"); r = lancer_config(p); assert not vus          # rien ne s'ouvre dans un script
    monkeypatch.setattr(config, "interactif", lambda: True); r = lancer_config(p); assert vus == ["rapport_mobile_money.docx"]
    vus.clear(); afficher(r[0][0]); assert vus == ["afrique_mobile_money_carte.png", "afrique_mobile_money_lisa.png"]
    assert r[0][0]._repr_html_().count("<img") == 2 and "Résultats dans" in repr(r); R, rapports = r
    with pytest.raises(TypeError): afficher(p)
    vrai = open
    def verrou(f, m="r", *a, **k):                                                                           # Word verrouille le fichier ouvert
        if m == "ab" and str(f).endswith("money.docx"): raise PermissionError
        return vrai(f, m, *a, **k)
    monkeypatch.setattr(affichage, "open", verrou, raising=False); assert affichage.chemin_libre(rapports[0]).endswith("money_2.docx")


def test_meridien_180():
    import geopandas as gpd; from shapely.geometry import MultiPolygon, box
    from cartoserie.cartes import projeter
    fidji = gpd.GeoDataFrame(geometry=[MultiPolygon([box(177, -19, 180, -16), box(-180, -19, -178, -16)])], crs=4326)
    p, nom = projeter(fidji); b = p.total_bounds; assert "zone 60S" in nom and b[2] - b[0] < 7e5
    russie = gpd.GeoDataFrame(geometry=[box(27, 45, 180, 75), box(-180, 62, -170, 70)], crs=4326); assert "108,5" in projeter(russie)[1]
