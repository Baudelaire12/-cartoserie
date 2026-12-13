"""Rapport d'analyse Word et HTML à partir des résultats de carte_auto() et serie_auto()."""
from __future__ import annotations
import base64
import datetime
import html
from .affichage import chemin_libre
from .outils import preparer_sortie

RELIRE = ("Les textes d'interprétation sont rédigés automatiquement d'après les chiffres. Ils ne connaissent pas le contexte "
          "de l'étude : relisez-les, complétez-les et traitez les points à vérifier avant toute diffusion.")


def rapport_auto(resultats, titre="Rapport d'analyse", auteur="", introduction="", conclusion="",
                 formats=("docx", "html"), sortie="sorties", nom="rapport"):
    """Écrit le rapport et renvoie la liste des fichiers créés."""
    if not isinstance(resultats, (list, tuple)): resultats = [resultats]
    formats = [formats] if isinstance(formats, str) else list(formats)
    inconnu = set(formats) - {"docx", "html"}
    if inconnu: raise ValueError(f"Format(s) inconnu(s) : {sorted(inconnu)}. Formats possibles : docx, html.")
    base = preparer_sortie(sortie, nom); date = datetime.date.today().strftime("%d/%m/%Y"); ecrits = []
    for f, ecrire in (("docx", _docx), ("html", _html)):
        if f in formats:
            chemin = chemin_libre(f"{base}.{f}"); ecrire(resultats, titre, auteur, introduction, conclusion, date, chemin); ecrits.append(chemin)
    return ecrits


def _docx(R, titre, auteur, intro, concl, date, fichier):
    from docx import Document
    from docx.enum.text import WD_ALIGN_PARAGRAPH
    from docx.oxml import OxmlElement
    from docx.oxml.ns import qn
    from docx.shared import Cm, Pt
    from PIL import Image
    D = Document(); D.styles["Normal"].font.name = "Calibri"; D.styles["Normal"].font.size = Pt(11); nf = nt = 0
    D.core_properties.title, D.core_properties.author, D.core_properties.language = titre, auteur, "fr-FR"
    s = D.sections[0]; s.page_width, s.page_height = Cm(21), Cm(29.7)
    s.left_margin = s.right_margin = s.top_margin = s.bottom_margin = Cm(2.5)

    def legende(t, avant=False):
        p = D.add_paragraph(t, style="Caption"); p.alignment = WD_ALIGN_PARAGRAPH.CENTER
        p.paragraph_format.keep_with_next = avant

    D.add_heading(titre, 0); D.add_paragraph(" · ".join(t for t in (auteur, date) if t))
    D.add_paragraph().add_run(RELIRE).italic = True
    if intro: D.add_heading("Introduction", 1); D.add_paragraph(intro)
    for i, r in enumerate(R, 1):
        if i > 1: D.add_page_break()
        D.add_heading(f"{i}. {r.titre}", 1)
        for t, p in r.textes: D.add_heading(t, 2); D.add_paragraph(p)
        for img, leg in r.figures:
            with Image.open(img) as im: w, h = im.size
            nf += 1; D.add_picture(img, width=Cm(min(16, 20 * w / h)))
            q = D.paragraphs[-1]; q.alignment = WD_ALIGN_PARAGRAPH.CENTER; q.paragraph_format.keep_with_next = True
            legende(f"Figure {nf} – {leg}")
        for t, T in r.tableaux:
            nt += 1; legende(f"Tableau {nt} – {t}", True)
            tb = D.add_table(rows=1, cols=len(T.columns), style="Light Grid Accent 1")
            x = OxmlElement("w:tblHeader"); x.set(qn("w:val"), "true"); tb.rows[0]._tr.get_or_add_trPr().append(x)
            for c, n in zip(tb.rows[0].cells, T.columns): c.text = str(n)
            for lig in T.itertuples(index=False):
                for c, v in zip(tb.add_row().cells, lig): c.text = str(v)
            D.add_paragraph()
        if r.alertes:
            D.add_heading("Points à vérifier", 2)
            for a in r.alertes: D.add_paragraph(a, style="List Bullet")
    if concl: D.add_heading("Conclusion", 1); D.add_paragraph(concl)
    D.save(fichier)


CSS = """body{font:16px/1.6 system-ui,Segoe UI,sans-serif;max-width:880px;margin:2rem auto;padding:0 1rem;color:#222}
h1{color:#1f4e9e}h2{border-bottom:2px solid #1f4e9e;margin-top:2.5rem}h3{margin-bottom:.2rem}
figure{margin:1.5rem 0;text-align:center}img{max-width:100%}figcaption,caption{font-size:.9rem;color:#555;padding:.4rem}
table{border-collapse:collapse;margin:1rem 0;width:100%;font-size:.92rem}th,td{border:1px solid #ccc;padding:.35rem .6rem;text-align:left}
th{background:#eef3fb}.note{background:#f5f5f5;padding:.8rem 1rem;font-style:italic}
.alerte{background:#fff6e5;border-left:4px solid #e08a00;padding:.5rem 1rem}"""


def _html(R, titre, auteur, intro, concl, date, fichier):
    e = lambda t: html.escape(str(t)); nf = nt = 0
    o = [f"<!DOCTYPE html><html lang='fr'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width'>"
         f"<title>{e(titre)}</title><style>{CSS}</style></head><body><h1>{e(titre)}</h1>"
         f"<p>{e(' · '.join(t for t in (auteur, date) if t))}</p><p class='note'>{e(RELIRE)}</p>"]
    if intro: o.append(f"<h2>Introduction</h2><p>{e(intro)}</p>")
    for i, r in enumerate(R, 1):
        o.append(f"<h2>{i}. {e(r.titre)}</h2>"); o += [f"<h3>{e(t)}</h3><p>{e(p)}</p>" for t, p in r.textes]
        for img, leg in r.figures:
            nf += 1
            with open(img, "rb") as f: b = base64.b64encode(f.read()).decode()
            o.append(f"<figure><img alt=\"{e(leg)}\" src='data:image/png;base64,{b}'><figcaption>Figure {nf} – {e(leg)}</figcaption></figure>")
        for t, T in r.tableaux:
            nt += 1; ligne = lambda vals, b: "<tr>" + "".join(f"<{b}>{e(v)}</{b}>" for v in vals) + "</tr>"
            o.append(f"<table><caption>Tableau {nt} – {e(t)}</caption>" + ligne(T.columns, "th")
                     + "".join(ligne(q, "td") for q in T.itertuples(index=False)) + "</table>")
        if r.alertes: o.append("<div class='alerte'><h3>Points à vérifier</h3><ul>" + "".join(f"<li>{e(a)}</li>" for a in r.alertes) + "</ul></div>")
    if concl: o.append(f"<h2>Conclusion</h2><p>{e(concl)}</p>")
    with open(fichier, "w", encoding="utf-8") as f: f.write("\n".join(o) + "</body></html>")
