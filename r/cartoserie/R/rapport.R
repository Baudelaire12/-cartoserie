# Rapport Word et HTML, puis lancement d'un projet complet décrit en YAML.
RELIRE <- paste("Les textes d'interpr\u00e9tation sont r\u00e9dig\u00e9s automatiquement d'apr\u00e8s les chiffres. Ils ne connaissent pas le contexte de l'\u00e9tude :",
                "relisez-les, compl\u00e9tez-les et traitez les points \u00e0 v\u00e9rifier avant toute diffusion.")
CSS <- "body{font:16px/1.6 system-ui,Segoe UI,sans-serif;max-width:880px;margin:2rem auto;padding:0 1rem;color:#222}
h1{color:#1f4e9e}h2{border-bottom:2px solid #1f4e9e;margin-top:2.5rem}h3{margin-bottom:.2rem}
figure{margin:1.5rem 0;text-align:center}img{max-width:100%}figcaption,caption{font-size:.9rem;color:#555;padding:.4rem}
table{border-collapse:collapse;margin:1rem 0;width:100%;font-size:.92rem}th,td{border:1px solid #ccc;padding:.35rem .6rem;text-align:left}
th{background:#eef3fb}.note{background:#f5f5f5;padding:.8rem 1rem;font-style:italic}
.alerte{background:#fff6e5;border-left:4px solid #e08a00;padding:.5rem 1rem}"

taille_png <- function(f) { b <- as.integer(readBin(f, "raw", 24)); c(sum(b[17:20] * 256^(3:0)), sum(b[21:24] * 256^(3:0))) }

#' Rapport d'analyse Word et HTML
#'
#' Réunit les résultats de [carte_auto()] et [serie_auto()] dans un document modifiable. Les textes
#' décrivent les chiffres sans connaître le contexte de l'étude : ils sont à relire.
#'
#' @param resultats un résultat, ou une liste de résultats, de [carte_auto()] et [serie_auto()].
#' @param titre,auteur titre et auteur du rapport.
#' @param introduction,conclusion textes facultatifs.
#' @param formats `"docx"`, `"html"` ou les deux.
#' @param sortie dossier où écrire les fichiers. Par défaut (`NULL`), le dossier temporaire de la session R, effacé à la fermeture : indiquez un dossier pour conserver les résultats.
#' @param nom préfixe des fichiers créés (lettres, chiffres, `-` et `_`).
#' @return Les chemins des fichiers créés.
#' @examples
#' d <- data.frame(dep = c("Borgou", "Zou", "Mono", "Littoral"), taux = c(51.2, 36.5, 25.9, 4.2))
#' r <- carte_auto(d, "dep", "taux", fond = "benin_departements", source = "EDS 2017-2018",
#'                 agrandissement = "aucun", spatial = FALSE, sortie = tempdir())
#' rapport_auto(r, titre = "Mon rapport", formats = "html", sortie = tempdir())
#' @export
rapport_auto <- function(resultats, titre = "Rapport d'analyse", auteur = "", introduction = "", conclusion = "", formats = c("docx", "html"), sortie = NULL, nom = "rapport") {
  if (inherits(resultats, "cartoserie")) resultats <- list(resultats)
  formats <- unlist(formats); inc <- setdiff(formats, c("docx", "html")); if (length(inc)) stop("Format(s) inconnu(s) : ", enumerer(inc), ". Formats possibles : docx, html.", call. = FALSE)
  base <- preparer_sortie(sortie, nom); sous <- paste(c(auteur[nzchar(auteur)], format(Sys.Date(), "%d/%m/%Y")), collapse = " \u00b7 "); out <- character()
  if ("docx" %in% formats) { f <- chemin_libre(paste0(base, ".docx")); rapport_docx(resultats, titre, sous, introduction, conclusion, f); out <- c(out, f) }
  if ("html" %in% formats) { f <- chemin_libre(paste0(base, ".html")); rapport_html(resultats, titre, sous, introduction, conclusion, f); out <- c(out, f) }
  out
}

rapport_docx <- function(R, titre, sous, intro, concl, f) {
  D <- officer::read_docx(); par <- function(t, s = "Normal") D <<- officer::body_add_par(D, t, style = s); nf <- nt <- 0
  ital <- officer::fp_text(italic = TRUE, font.size = 9.5, font.family = "Calibri")
  legende <- function(t, suivi = FALSE) D <<- officer::body_add_fpar(D, officer::fpar(officer::ftext(t, ital), fp_p = officer::fp_par(text.align = "center", keep_with_next = suivi)))
  grand <- officer::fp_text(bold = TRUE, font.size = 22, color = "#1f4e9e", font.family = "Calibri"); D <- officer::body_add_fpar(D, officer::fpar(officer::ftext(titre, grand))); par(sous)
  D <- officer::body_add_fpar(D, officer::fpar(officer::ftext(RELIRE, ital))); if (nzchar(intro)) { par("Introduction", "heading 1"); par(intro) }
  for (i in seq_along(R)) { r <- R[[i]]; par(r$titre, "heading 1")   # titres numérotés par le modèle Word
    for (t in r$textes) { par(t[1], "heading 2"); par(t[2]) }
    for (g in r$figures) { nf <- nf + 1; wh <- taille_png(g[1]); l <- min(6.2, 7.8 * wh[1] / wh[2])
      D <- officer::body_add_fpar(D, officer::fpar(officer::external_img(g[1], l, l * wh[2] / wh[1]), fp_p = officer::fp_par(text.align = "center", keep_with_next = TRUE))); legende(paste0("Figure ", nf, " \u2013 ", g[2])) }
    for (t in r$tableaux) { nt <- nt + 1; legende(paste0("Tableau ", nt, " \u2013 ", t$titre), TRUE); D <- officer::body_add_table(D, t$donnees, style = "table_template"); par("") }
    if (length(r$alertes)) { par("Points \u00e0 v\u00e9rifier", "heading 2"); for (a in r$alertes) par(paste("\u2022", a)) } }
  if (nzchar(concl)) { par("Conclusion", "heading 1"); par(concl) }
  print(D, target = f)
}

rapport_html <- function(R, titre, sous, intro, concl, f) {
  e <- function(t) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", as.character(t), fixed = TRUE), fixed = TRUE), fixed = TRUE); nf <- nt <- 0
  o <- c(paste0("<!DOCTYPE html><html lang='fr'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width'><title>", e(titre), "</title><style>", CSS, "</style></head><body><h1>", e(titre), "</h1><p>", e(sous), "</p><p class='note'>", e(RELIRE), "</p>"))
  if (nzchar(intro)) o <- c(o, paste0("<h2>Introduction</h2><p>", e(intro), "</p>"))
  ligne <- function(v, b) paste0("<tr>", paste0("<", b, ">", e(v), "</", b, ">", collapse = ""), "</tr>")
  for (i in seq_along(R)) { r <- R[[i]]; o <- c(o, paste0("<h2>", i, ". ", e(r$titre), "</h2>"), vapply(r$textes, function(t) paste0("<h3>", e(t[1]), "</h3><p>", e(t[2]), "</p>"), ""))
    for (g in r$figures) { nf <- nf + 1; b <- gsub("\n", "", jsonlite::base64_enc(readBin(g[1], "raw", file.size(g[1]))))
      o <- c(o, paste0("<figure><img alt='Figure ", nf, "' src='data:image/png;base64,", b, "'><figcaption>Figure ", nf, " \u2013 ", e(g[2]), "</figcaption></figure>")) }
    for (t in r$tableaux) { nt <- nt + 1; M <- as.matrix(format(t$donnees, trim = TRUE)); o <- c(o, paste0("<table><caption>Tableau ", nt, " \u2013 ", e(t$titre), "</caption>", ligne(names(t$donnees), "th"), paste(apply(M, 1, ligne, "td"), collapse = ""), "</table>")) }
    if (length(r$alertes)) o <- c(o, paste0("<div class='alerte'><h3>Points \u00e0 v\u00e9rifier</h3><ul>", paste0("<li>", e(r$alertes), "</li>", collapse = ""), "</ul></div>")) }
  if (nzchar(concl)) o <- c(o, paste0("<h2>Conclusion</h2><p>", e(concl), "</p>"))
  con <- file(f, "wb"); on.exit(close(con)); writeLines(enc2utf8(c(o, "</body></html>")), con, useBytes = TRUE)
}

#' Lance un projet complet décrit dans un fichier YAML
#'
#' Produit toutes les cartes et séries décrites, puis le rapport. Les chemins du fichier partent de son
#' dossier. [creer_projet()] fournit des modèles prêts à remplir.
#'
#' @param fichier chemin du fichier `.yaml`.
#' @param sortie dossier des résultats. Par défaut, celui indiqué par `projet: sortie:` dans le fichier ;
#'   à défaut, le dossier temporaire de la session R.
#' @param ouvrir afficher les figures et ouvrir le rapport à la fin, avec [afficher()] ? Par défaut, seulement dans une session interactive.
#' @return Une liste, renvoyée de façon invisible : `resultats` (objets `cartoserie`) et `rapports` (chemins).
#' @examples
#' p <- creer_projet(file.path(tempdir(), "essai"), "mobile_money_afrique")
#' \donttest{
#' r <- lancer_config(p, sortie = tempdir())
#' r$rapports
#' }
#' @export
lancer_config <- function(fichier, sortie = NULL, ouvrir = interactive()) {
  cfg <- yaml::read_yaml(fichier, fileEncoding = "UTF-8"); inc <- setdiff(names(cfg), c("projet", "cartes", "series", "rapport"))
  if (length(inc)) stop("Rubrique(s) inconnue(s) dans ", fichier, " : ", enumerer(inc), call. = FALSE)
  rac <- dirname(normalizePath(fichier, "/", mustWork = TRUE)); ch <- function(p) if (grepl("^([A-Za-z]:|/|\\\\)", p)) p else file.path(rac, p)
  pr <- cfg$projet; ou <- function(a, b) if (is.null(a)) b else a; auteur <- ou(pr$auteur, ""); if (is.null(sortie)) sortie <- if (is.null(pr$sortie)) tempdir() else ch(pr$sortie); R <- list(); noms <- character()
  for (genre in c("cartes", "series")) for (i in seq_along(cfg[[genre]])) {
    a <- utils::modifyList(list(nom = paste0(sub("s$", "", genre), "_", i), auteur = auteur), cfg[[genre]][[i]]); a$donnees <- ch(a$donnees)
    if (a$nom %in% noms) stop("Deux analyses portent le m\u00eame nom : ", a$nom, call. = FALSE); noms <- c(noms, a$nom); if (genre == "cartes" && !ou(a$fond, "benin_communes") %in% FONDS_INCLUS && (file.exists(ch(a$fond)) || is.null(code_pays(a$fond)))) a$fond <- ch(a$fond)
    message(sub("s$", "", genre), " : ", a$nom); R[[length(R) + 1]] <- do.call(if (genre == "cartes") carte_auto else serie_auto, c(a, list(sortie = sortie))) }
  if (!length(R)) stop("Le fichier ne d\u00e9crit aucune carte ni s\u00e9rie.", call. = FALSE)
  rp <- utils::modifyList(list(titre = ou(pr$titre, "Rapport d'analyse"), auteur = auteur), ou(cfg$rapport, list()))
  rapports <- do.call(rapport_auto, c(list(resultats = R, sortie = sortie), rp)); d <- normalizePath(sortie, "/", mustWork = FALSE)
  message("Termin\u00e9. Cartes, graphiques et rapport sont dans : ", d)
  res <- structure(list(resultats = R, rapports = rapports), class = "cartoserie_projet"); if (ouvrir) afficher(res)
  invisible(res)
}
