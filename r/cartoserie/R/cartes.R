# Cartes choroplèthes conformes aux usages : titre, légende, échelle, nord, source, projection.
PALETTES <- list(chaleur = c("#ffffcc", "#feb24c", "#f03b20", "#800026"), bleu = c("#eff3ff", "#9ecae1", "#3182bd", "#08306b"),
                 vert = c("#edf8e9", "#a1d99b", "#31a354", "#00441b"), violet = c("#f2f0f7", "#bcbddc", "#756bb1", "#3f007d"))
NOMS_CL <- list(`3` = c("Faible", "Moyen", "\u00c9lev\u00e9"), `4` = c("Faible", "Mod\u00e9r\u00e9", "\u00c9lev\u00e9", "Tr\u00e8s \u00e9lev\u00e9"),
                `5` = c("Tr\u00e8s faible", "Faible", "Moyen", "\u00c9lev\u00e9", "Tr\u00e8s \u00e9lev\u00e9"))
LISA_NOM <- c("Haut-Haut (foyer de valeurs \u00e9lev\u00e9es)", "Bas-Bas (foyer de valeurs faibles)", "Bas-Haut (bas entour\u00e9 de haut)",
              "Haut-Bas (haut entour\u00e9 de bas)", "Non significatif")
LISA_COL <- c("#d7191c", "#2c7bb6", "#abd9e9", "#fdae61", "#eeeeee")
GRIS <- "#cfcfcf"
FONDS_INCLUS <- c("benin_communes", "benin_departements", "afrique_pays")
SUD_BENIN <- c("Atlantique", "Littoral", "Mono", "Couffo", "Ou\u00e9m\u00e9", "Plateau")
COTE_OUEST <- c("S\u00e9n\u00e9gal", "Gambie", "Guin\u00e9e-Bissau", "Guin\u00e9e", "Sierra Leone", "Liberia", "C\u00f4te d'Ivoire", "Ghana", "Togo", "B\u00e9nin", "Burkina Faso")
AGRANDIR <- list(benin_communes = SUD_BENIN, benin_departements = SUD_BENIN, afrique_pays = COTE_OUEST)

couleurs <- function(palette, k) {
  if (length(palette) == k && k > 1) return(palette)
  anc <- if (length(palette) > 1) palette else PALETTES[[palette]]
  if (is.null(anc)) stop("palette : ", paste(names(PALETTES), collapse = ", "), " ou une liste de couleurs.", call. = FALSE)
  grDevices::colorRampPalette(anc)(k)
}

charger_fond <- function(fond, nom_fond, zone, niveau, dossier) {
  alias <- list(); source <- ""; telecharge <- est_pays(fond); dbl <- character()
  if (telecharge) { fond <- telecharger_fond(fond, niveau, dossier); nom_fond <- "shapeName"; zone <- NULL; source <- source_pays(fond) }
  if (fond %in% FONDS_INCLUS) {
    d <- system.file("fonds", package = "cartoserie")
    g <- sf::st_read(file.path(d, paste0(fond, ".geojson")), quiet = TRUE); nom_fond <- "nom"; communes <- fond == "benin_communes"; afrique <- fond == "afrique_pays"; if (is.null(zone)) zone <- if (communes) "departement" else if (afrique) "region"
    alias <- if (communes) jsonlite::fromJSON(file.path(d, "benin_alias.json")) else if (afrique) jsonlite::fromJSON(file.path(d, "afrique_alias.json")) else list(Atakora = "Atacora")
    source <- if (afrique) "fond Natural Earth (1:50m)" else "limites administratives geoBoundaries (ADM2)"
  } else {
    if (!file.exists(fond)) stop("Fond de carte introuvable : ", fond, ". Indiquez un fichier, un pays (Togo) ou l'un de ces fonds : ", paste(FONDS_INCLUS, collapse = ", "), ".", call. = FALSE)
    g <- sf::st_read(fond, quiet = TRUE)
    if (is.null(nom_fond)) stop("Pr\u00e9cisez nom_fond, la colonne des noms du fond. Colonnes : ", paste(names(g), collapse = ", "), call. = FALSE)
  }
  verifier_colonnes(g, c(nom_fond, zone))
  if (is.na(sf::st_crs(g))) stop("Le fond de carte n'a pas de syst\u00e8me de coordonn\u00e9es (fichier .prj manquant ?).", call. = FALSE)
  h <- sf::st_sf(nom = as.character(g[[nom_fond]]), zone = if (is.null(zone)) "" else as.character(g[[zone]]),
                 geometry = sf::st_make_valid(sf::st_geometry(g)))
  h$cle <- norm(h$nom); dbl <- unique(h$nom[h$cle %in% h$cle[duplicated(h$cle)]])
  if (telecharge) {   # noms absents ou portés par plusieurs unités : aucune valeur ne peut leur être attribuée
    flou <- is.na(h$nom) | h$cle == "" | h$cle %in% h$cle[duplicated(h$cle)]; h$nom[is.na(h$nom)] <- ""; h$cle[flou] <- paste0("?", seq_len(sum(flou)))
  } else if (length(dbl)) stop("Noms en double dans le fond de carte : ", enumerer(dbl, 10), call. = FALSE)
  list(g = h, alias = alias, source = source, dbl = dbl, telecharge = telecharge)
}

# (ouest, est) d'un territoire coupé par le méridien 180° (États-Unis, Russie, Fidji...) : on écarte le plus grand vide en longitude.
etendue_lon <- function(x) {
  x <- sort(unique(x)); n <- length(x); i <- which.max(diff(c(x, x[1] + 360))); if (i == n) c(x[1], x[n]) else c(x[i + 1], x[i] + 360)
}

projeter <- function(g, projection) {
  if (!identical(projection, "auto")) {
    p <- sf::st_transform(g, projection)
    if (sf::st_is_longlat(p)) stop("La projection demand\u00e9e n'est pas en m\u00e8tres : l'\u00e9chelle serait fausse.", call. = FALSE)
    return(list(g = p, nom = as.character(projection)))
  }
  w <- sf::st_transform(g, 4326); b <- sf::st_bbox(w); lon <- mean(b[c(1, 3)]); lat <- mean(b[c(2, 4)]); large <- b[[3]] - b[[1]]
  if (large > 180) {
    e <- etendue_lon(sf::st_coordinates(w)[, 1]); large <- e[2] - e[1]; lon <- (mean(e) + 180) %% 360 - 180
  }
  if (large <= 6) {
    z <- floor((lon + 180) / 6) + 1; epsg <- (if (lat >= 0) 32600 else 32700) + z
    return(list(g = sf::st_transform(g, epsg), nom = sprintf("WGS 84 / UTM zone %d%s (EPSG:%d)", z, if (lat >= 0) "N" else "S", epsg)))
  }
  lat <- round(lat, 2); lon <- round(lon, 2)
  list(g = sf::st_transform(g, sprintf("+proj=laea +lat_0=%s +lon_0=%s +datum=WGS84 +units=m", lat, lon)),
       nom = sprintf("azimutale \u00e9quivalente de Lambert (%s\u00b0 ; %s\u00b0)", fr(lat, 2), fr(lon, 2)))
}

classer <- function(v, methode = "jenks", k = 4, bornes = NULL) {
  n <- length(unique(v)); couper <- function(q) findInterval(v, q, left.open = TRUE) + 1
  if (!is.null(bornes)) { b <- sort(as.numeric(unlist(bornes))); return(list(b = c(b, max(v, b)), cl = couper(b))) }
  if (n < 2) stop("La variable est constante : aucune classe possible.", call. = FALSE)
  k <- min(k, n)
  if (methode == "egaux") { q <- min(v) + diff(range(v)) * seq_len(k - 1) / k; return(list(b = c(q, max(v)), cl = couper(q))) }
  cl <- switch(methode,
    jenks = if (k == n) match(v, sort(unique(v))) else { b <- classInt::classIntervals(v, k, style = "fisher")$brks; findInterval(v, b, rightmost.closed = TRUE) },
    quantiles = couper(unique(stats::quantile(v, seq_len(k - 1) / k, names = FALSE))),
    stop("methode : jenks, quantiles, egaux ou bornes manuelles.", call. = FALSE))
  cl <- match(cl, sort(unique(cl))); list(b = as.numeric(tapply(v, cl, max)), cl = cl)
}

associer <- function(x, g, alias) {
  al <- stats::setNames(norm(unlist(alias)), norm(names(alias))); faux <- setdiff(al, g$cle)
  if (length(faux)) stop("Alias vers des noms absents du fond de carte : ", enumerer(faux, 10), call. = FALSE)
  k <- norm(x); i <- !(k %in% g$cle) & k %in% names(al); k[i] <- al[k[i]]; ok <- k %in% g$cle
  inc <- unique(stats::na.omit(x[!ok])); prop <- vapply(inc, function(n) {
    d <- utils::adist(norm(n), g$cle)[1, ]; j <- which.min(d); if (d[j] / max(nchar(norm(n)), nchar(g$cle[j])) <= .3) g$nom[j] else "" }, "")
  list(cle = ifelse(ok, k, NA), inconnus = data.frame(nom = as.character(inc), proposition = unname(prop)))
}

# Moran global et local ; contiguïté reine, poids standardisés en ligne, permutations conditionnelles pour le local.
analyse_spatiale <- function(g, permutations = 999, seuil = .05, graine = 42) {
  h <- g[!is.na(g$valeur), ]; if (nrow(h) < 10) return(NULL)
  vois <- suppressMessages(sf::st_intersects(h, h)); vois <- lapply(seq_along(vois), function(i) setdiff(vois[[i]], i))
  seul <- lengths(vois) == 0; isoles <- h$nom[seul]
  if (any(seul)) { id <- which(!seul); h <- h[id, ]; vois <- lapply(vois[id], function(v) match(v, id)) }
  n <- nrow(h); if (n < 10) return(NULL)
  withr::local_seed(graine); z <- h$valeur - mean(h$valeur); m2 <- sum(z^2) / n; nv <- lengths(vois)
  I <- function(z) sum(z * vapply(vois, function(v) mean(z[v]), 0)) / sum(z^2)
  Io <- I(z); s <- replicate(permutations, I(sample(z))); larger <- sum(s >= Io); p <- (min(larger, permutations - larger) + 1) / (permutations + 1)
  lag <- vapply(vois, function(v) mean(z[v]), 0); li <- z * lag / m2; R <- 9999
  pl <- vapply(seq_len(n), function(i) {
    autres <- z[-i]; k <- nv[i]; t <- z[i] / m2 * colMeans(matrix(vapply(seq_len(R), function(r) autres[sample.int(n - 1, k)], numeric(k)), nrow = k))
    l <- sum(t >= li[i] - 1e-9); (min(l, R - l) + 1) / (R + 1) }, 0)
  q <- ifelse(z > 0 & lag > 0, 1, ifelse(z <= 0 & lag <= 0, 2, ifelse(z <= 0, 3, 4)))
  o <- sort(pl); ok <- o <= seuil * seq_len(n) / n; lim <- if (any(ok)) max(o[ok]) else -1
  list(I = Io, p = p, n = n, isoles = isoles, table = data.frame(cle = h$cle, lisa = ifelse(pl < seuil, q, 5), lisa_p = pl, lisa_fdr = pl <= lim))
}

tracer <- function(g, col, niveaux, coul, leg, titre, pied, fichier, agrandissement, etiquettes) {
  g$.f <- factor(col, levels = seq_along(niveaux)); plusieurs <- length(unique(g$zone)) > 1
  zones <- if (plusieurs) stats::aggregate(g["geometry"], list(zone = g$zone), FUN = length, do_union = TRUE) else NULL
  if (length(agrandissement)) { faux <- setdiff(agrandissement, c(g$zone, g$nom)); if (length(faux)) stop("agrandissement : zones ou unit\u00e9s inconnues ", enumerer(faux), ". Zones : ", enumerer(sort(unique(g$zone)), 40), call. = FALSE) }
  s <- g[g$zone %in% agrandissement | g$nom %in% agrandissement, ]; pts <- function(x) { xy <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(x)))); data.frame(x = xy[, 1], y = xy[, 2]) }
  habiller <- function(b, nord, part) {
    L <- b[[3]] - b[[1]]; H <- b[[4]] - b[[2]]; p <- 10^floor(log10(L * part / 1000)); km <- max(c(1, 2, 5)[c(1, 2, 5) * p <= L * part / 1000]) * p
    y <- b[[2]] - .065 * H; x <- b[[3]] - km * 1000; d <- km / 2
    o <- list(ggplot2::annotate("rect", xmin = x + c(0, 1) * km * 500, xmax = x + c(1, 2) * km * 500, ymin = y, ymax = y + .007 * H, fill = c("black", "white"), colour = "black", linewidth = .3),
              ggplot2::annotate("text", x = x + c(0, 1, 2) * km * 500, y = y + .013 * H, label = c("0", if (nord && km * 1000 >= .17 * L) fr(d, if (d == round(d)) 0 else 1) else "", paste(fr(km, 0), "km")), size = 2.3, vjust = 0))
    if (nord) {
      h <- .055 * H; nx <- b[[1]] + .06 * L; ny <- b[[4]] - 1.4 * h
      o <- c(o, list(ggplot2::annotate("polygon", x = nx + c(0, -.28, 0) * h, y = ny + c(1, 0, .25) * h, fill = "black", colour = "black", linewidth = .3),
                     ggplot2::annotate("polygon", x = nx + c(0, .28, 0) * h, y = ny + c(1, 0, .25) * h, fill = "white", colour = "black", linewidth = .3),
                     ggplot2::annotate("text", x = nx, y = ny + 1.1 * h, label = "N", fontface = "bold", size = 4, vjust = 0)))
    }
    o
  }
  base <- function(b) {
    L <- b[[3]] - b[[1]]; H <- b[[4]] - b[[2]]
    p <- ggplot2::ggplot(g) + ggplot2::geom_sf(ggplot2::aes(fill = .data$.f), colour = "#777777", linewidth = .12, show.legend = TRUE)
    if (plusieurs) p <- p + ggplot2::geom_sf(data = zones, fill = NA, colour = "black", linewidth = .4)
    p + ggplot2::scale_fill_manual(values = stats::setNames(coul, seq_along(coul)), labels = niveaux, name = leg, drop = FALSE) +
      ggplot2::coord_sf(xlim = c(b[[1]] - .05 * L, b[[3]] + .08 * L), ylim = c(b[[2]] - .085 * H, b[[4]] + .03 * H), expand = FALSE, datum = NA) +
      ggplot2::theme_void(base_size = 9) + ggplot2::theme(panel.border = ggplot2::element_rect(fill = NA, colour = "black", linewidth = .5),
        plot.margin = ggplot2::margin(3, 3, 3, 3), legend.title = ggplot2::element_text(size = 8.5), legend.text = ggplot2::element_text(size = 7.8),
        legend.key.size = ggplot2::unit(4.2, "mm"), legend.key = ggplot2::element_rect(colour = "#777777", linewidth = .2), legend.justification = c(0, 1), legend.box.margin = ggplot2::margin(0, 0, 0, 0))
  }
  noms <- function(x, champ, taille, gras) {
    d <- pts(x); d$t <- x[[champ]]
    ggrepel::geom_text_repel(data = d, ggplot2::aes(x = .data$x, y = .data$y, label = .data$t), size = taille, fontface = if (gras) "bold" else "plain", bg.color = "white", bg.r = .15,
                             box.padding = .05, point.padding = 0, point.size = NA, segment.size = .2, min.segment.length = .25, max.overlaps = Inf, seed = 1, inherit.aes = FALSE)
  }
  b <- sf::st_bbox(g); p <- base(b) + habiller(b, TRUE, .3)
  if (etiquettes == "unites") p <- p + noms(g[!g$cle %in% s$cle, ], "nom", 1.9, FALSE)
  if (etiquettes == "zones" && plusieurs) p <- p + noms(zones[!zones$zone %in% agrandissement, ], "zone", 2.4, TRUE)
  # Mise en page fixe : carte à gauche, légende en haut à droite, agrandissement en dessous
  cadre <- function(b) (1.115 * (b[[4]] - b[[2]])) / (1.13 * (b[[3]] - b[[1]]))
  zoom <- nrow(s) > 0; Lg <- if (zoom) 4.1 else 5; haut <- min(Lg * cadre(b), 8); Lg <- haut / cadre(b); tit <- strwrap(titre, if (zoom) 95 else 85); ht <- .22 * length(tit) + .15; hp <- .5
  x2 <- Lg + .25; l2 <- if (zoom) max(4.1, 8.4 - x2 - .1) else 3.2; larg <- x2 + l2 + .1; H <- ht + haut + hp; legende <- NULL
  grDevices::pdf(NULL); gt <- ggplot2::ggplotGrob(p); grDevices::dev.off(); i <- which(gt$layout$name == "guide-box-right"); if (length(i)) legende <- gt$grobs[[i[1]]]
  if (zoom) {
    sb <- sf::st_bbox(s); m <- .03 * max(sb[[3]] - sb[[1]], sb[[4]] - sb[[2]])
    p <- p + ggplot2::annotate("rect", xmin = sb[[1]] - m, xmax = sb[[3]] + m, ymin = sb[[2]] - m, ymax = sb[[4]] + m, fill = NA, colour = "#1f4e9e", linetype = 2, linewidth = .5)
    c2 <- base(sb) + habiller(sb, FALSE, .35) + noms(s, "nom", 1.9, FALSE) + ggplot2::theme(legend.position = "none", panel.border = ggplot2::element_rect(fill = NA, colour = "#1f4e9e", linewidth = .5))
    h2 <- min(l2 * cadre(sb), haut - 2.2); l2 <- min(l2, h2 / cadre(sb))
  }
  vue <- function(x, y, w, h) grid::viewport(x = x, y = y, width = w, height = h, default.units = "in", just = c("left", "bottom"))
  moteur <- if (Sys.info()[["sysname"]] == "Darwin") getOption("bitmapType", "quartz") else "cairo"  # cairo exige XQuartz sur Mac
  grDevices::png(fichier, width = larg, height = H, units = "in", res = 220, type = moteur, bg = "white"); on.exit(grDevices::dev.off())
  print(p + ggplot2::theme(legend.position = "none"), vp = vue(.05, hp, Lg, haut), newpage = TRUE)
  if (zoom) { suppressWarnings(print(c2, vp = vue(x2, hp, l2, h2), newpage = FALSE))
    grid::grid.text("Agrandissement", x2 + l2 / 2, hp + h2 + .1, default.units = "in", gp = grid::gpar(col = "#1f4e9e", fontsize = 9)) }
  if (!is.null(legende)) { grid::pushViewport(grid::viewport(x = x2, y = H - ht - .05, width = larg - x2 - .05, height = 2.1, default.units = "in", just = c("left", "top"))); grid::grid.draw(legende); grid::popViewport() }
  grid::grid.text(paste(tit, collapse = "\n"), larg / 2, H - .08, default.units = "in", just = c("centre", "top"), gp = grid::gpar(fontface = "bold", fontsize = 11.5, lineheight = 1))
  grid::grid.text(pied, .05, .06, default.units = "in", just = c("left", "bottom"), gp = grid::gpar(fontsize = 6.5, lineheight = 1.05))
  invisible(fichier)
}

#' Carte choroplèthe aux normes, analyse spatiale et interprétation
#'
#' Relie un tableau à un fond de carte, choisit les classes, dessine la carte (titre, légende, échelle,
#' nord, source, projection), calcule les indices de Moran global et locaux (LISA) et rédige une
#' interprétation en français. Les noms de lieux inconnus sont signalés, jamais devinés.
#'
#' @param donnees data.frame ou chemin d'un fichier `.csv`, `.tsv`, `.txt`, `.xlsx`, `.xls` ou `.dta`.
#' @param unite_geo nom de la colonne des lieux.
#' @param variable nom de la colonne à cartographier.
#' @param fond `"benin_communes"`, `"benin_departements"`, `"afrique_pays"` ou chemin d'un fichier géographique (`.shp`, `.gpkg`, `.geojson`).
#'   Aussi un pays (`"Togo"`, `"Kenya"`, `"SEN"`) : ses limites sont alors téléchargées, voir [telecharger_fond()], et gardées dans `sortie/fonds`.
#' @param niveau niveau administratif, pour un pays téléchargé : 1 pour les régions, 2 pour les départements ou préfectures, etc.
#' @param nom_fond colonne des noms de lieux, si `fond` est un fichier.
#' @param zone colonne de regroupement du fond (région, département), facultative.
#' @param agregation `"moyenne"`, `"mediane"` ou `"somme"` quand il y a plusieurs lignes par lieu.
#' @param poids colonne de pondération, pour une moyenne pondérée.
#' @param methode discrétisation : `"jenks"`, `"quantiles"` ou `"egaux"`.
#' @param classes nombre de classes.
#' @param bornes bornes supérieures choisies à la main, incluses dans leur classe ; elles remplacent `methode`.
#' @param noms_classes noms des classes, ou `"auto"`.
#' @param palette `"chaleur"`, `"bleu"`, `"vert"`, `"violet"` ou un vecteur de couleurs.
#' @param decimale nombre de décimales affichées.
#' @param unite unité affichée, par exemple `"%"`.
#' @param titre,legende titres de la carte et de la légende.
#' @param source,source_fond sources des données et du fond de carte.
#' @param auteur,annee auteur et année de réalisation.
#' @param projection `"auto"` (UTM, ou Lambert équivalente pour un grand territoire) ou un système de coordonnées projeté.
#' @param alias liste nommée corrigeant des noms, par exemple `list("Parakoo" = "Parakou")`.
#' @param agrandissement `"auto"`, `"aucun"` ou un vecteur de zones ou de lieux à agrandir.
#' @param etiquettes `"auto"`, `"zones"`, `"unites"` ou `"aucune"`.
#' @param spatial calculer les indices de Moran ?
#' @param feuille feuille à lire, pour un classeur Excel.
#' @param sortie dossier où écrire les fichiers. Par défaut (`NULL`), le dossier temporaire de la session R, effacé à la fermeture : indiquez un dossier pour conserver les résultats.
#' @param nom préfixe des fichiers créés (lettres, chiffres, `-` et `_`).
#' @return Un objet de classe `cartoserie` : une liste contenant `valeurs` (chiffres clés), `textes`, `figures`
#'   (chemins des images), `tableaux`, `alertes` (points à vérifier) et `table` (une ligne par lieu).
#'   Les images PNG et un tableau CSV sont écrits dans `sortie`.
#' @seealso [serie_auto()], [rapport_auto()], [lancer_config()]
#' @examples
#' d <- data.frame(dep = c("Borgou", "Zou", "Mono", "Littoral"), taux = c(51.2, 36.5, 25.9, 4.2))
#' r <- carte_auto(d, "dep", "taux", fond = "benin_departements", unite = "%",
#'                 source = "EDS 2017-2018", agrandissement = "aucun", spatial = FALSE,
#'                 sortie = tempdir())
#' r$valeurs$effectifs
#' @export
carte_auto <- function(donnees, unite_geo, variable, fond = "benin_communes", nom_fond = NULL, zone = NULL, agregation = "moyenne", poids = NULL,
                       methode = "jenks", classes = 4, bornes = NULL, noms_classes = "auto", palette = "chaleur", decimale = NULL, unite = "", titre = NULL,
                       legende = NULL, source = "", source_fond = "", auteur = "", annee = NULL, projection = "auto", alias = NULL, agrandissement = "auto",
                       etiquettes = "auto", spatial = TRUE, feuille = 1, sortie = NULL, nom = "carte", niveau = 1) {
  base <- preparer_sortie(sortie, nom); df <- lire(donnees, feuille); verifier_colonnes(df, c(unite_geo, variable, poids))
  agrandissement <- unlist(agrandissement)
  if (identical(agrandissement, "auto")) agrandissement <- AGRANDIR[[fond]] else if (identical(agrandissement, "aucun")) agrandissement <- NULL
  if (!agregation %in% c("moyenne", "mediane", "somme")) stop("agregation : moyenne, mediane ou somme.", call. = FALSE)
  if (!is.null(poids) && agregation != "moyenne") stop("Les poids ne s'appliquent qu'\u00e0 la moyenne.", call. = FALSE)
  F0 <- charger_fond(fond, nom_fond, zone, niveau, file.path(dirname(base), "fonds")); g <- F0$g
  if (etiquettes == "auto") etiquettes <- if (fond %in% c("benin_departements", "afrique_pays") || (F0$telecharge && nrow(g) <= 40)) "unites" else "zones"
  src <- if (nzchar(source_fond)) source_fond else F0$source
  if (is.null(titre)) titre <- paste(variable, "par unit\u00e9 administrative"); res <- nouveau(titre, "carte"); u <- if (nzchar(unite)) paste0(NBSP, unite) else ""
  al <- F0$alias; for (a in names(alias)) al[[a]] <- alias[[a]]
  A <- associer(df[[unite_geo]], g, al); d <- data.frame(cle = A$cle, v = en_nombre(df[[variable]]), w = if (is.null(poids)) 1 else en_nombre(df[[poids]]))
  nv <- sum(is.na(d$v)); perdues <- sum(is.na(d$cle)); d <- stats::na.omit(d)
  if (any(d$w <= 0)) { d <- d[d$w > 0, ]; res <- alerte(res, "Lignes de poids nul ou n\u00e9gatif \u00e9cart\u00e9es.") }
  if (!nrow(d)) stop("Aucun nom du tableau ne correspond au fond de carte, ou aucune valeur num\u00e9rique. Noms du tableau : ",
                     enumerer(unique(df[[unite_geo]]), 5), " ; du fond : ", enumerer(g$nom, 5), call. = FALSE)
  A$inconnus <- A$inconnus[!norm(A$inconnus$nom) %in% norm(F0$dbl), , drop = FALSE]; abimes <- if (F0$telecharge) sum(grepl("?", g$nom, fixed = TRUE) | grepl("\ufffd", g$nom, fixed = TRUE)) else 0
  if (abimes) res <- alerte(res, abimes, " nom(s) du fond de carte ont perdu leurs accents \u00e0 la source (\u00ab ? \u00bb) : v\u00e9rifiez leur correspondance ou utilisez un autre fond.")
  if (length(F0$dbl)) res <- alerte(res, length(F0$dbl), " nom(s) port\u00e9(s) par plusieurs unit\u00e9s du fond de carte, laiss\u00e9es sans valeur : ", enumerer(F0$dbl), ".")
  if (nv) res <- alerte(res, nv, " valeur(s) manquante(s) ou non num\u00e9rique(s) ignor\u00e9e(s) dans \u00ab ", variable, " \u00bb.")
  if (nrow(A$inconnus)) { q <- utils::head(A$inconnus, 15)
    res <- alerte(res, nrow(A$inconnus), " nom(s) absent(s) du fond de carte, ", perdues, " ligne(s) ignor\u00e9e(s) : ", paste0("\u00ab ", q$nom, " \u00bb",
      ifelse(nzchar(q$proposition), paste0(" (peut-\u00eatre \u00ab ", q$proposition, " \u00bb : \u00e0 confirmer avec alias)"), ""), collapse = " ; "), ".") }
  ag <- do.call(rbind, lapply(split(d, d$cle), function(s) data.frame(cle = s$cle[1], n = nrow(s),
    valeur = switch(agregation, somme = sum(s$v), mediane = stats::median(s$v), stats::weighted.mean(s$v, s$w)))))
  i <- match(g$cle, ag$cle); g$n <- ag$n[i]; g$valeur <- ag$valeur[i]; P <- projeter(g, projection); g <- P$g
  ok <- !is.na(g$valeur); v <- g$valeur[ok]; dec <- if (is.null(decimale)) decimales(v) else decimale; C <- classer(v, methode, classes, bornes); B <- C$b; K <- length(B)
  while (dec < 6 && length(unique(fr(B, dec))) < K) dec <- dec + 1
  g$classe <- NA_integer_; g$classe[ok] <- C$cl; nc <- if (identical(noms_classes, "auto")) NOMS_CL[[as.character(K)]] else unlist(noms_classes)
  if (is.null(nc)) nc <- paste("Classe", seq_len(K)); if (length(nc) != K) stop("noms_classes doit contenir ", K, " noms.", call. = FALSE)
  eff <- tabulate(C$cl, K); manq <- sum(!ok); etq <- sprintf("%s : %s \u2013 %s%s  (n = %d)", nc, fr(c(min(v), B[-K]), dec), fr(B, dec), u, eff); coul <- couleurs(unlist(palette), K)
  if (manq) { etq <- c(etq, sprintf("Pas de donn\u00e9es  (n = %d)", manq)); coul <- c(coul, GRIS) }
  pied <- paste0("Source : ", if (nzchar(source)) source else "\u00e0 pr\u00e9ciser", if (nzchar(src)) paste0(" ; ", src), ".") |> strwrap(165) |> paste(collapse = "\n") |> paste0("\nProjection : ", P$nom, ".",
                 if (nzchar(auteur)) paste0(" R\u00e9alisation : ", sans_point(paste(c(auteur, annee), collapse = ", ")), "."))
  f1 <- paste0(base, "_carte.png"); tracer(g, ifelse(ok, g$classe, K + 1), etq, coul, if (is.null(legende)) variable else legende, titre, pied, f1, unlist(agrandissement), etiquettes)
  res <- ajout_fig(res, f1, paste0(titre, " (", if (!is.null(bornes)) "bornes fix\u00e9es" else c(jenks = "seuils naturels de Jenks", quantiles = "quantiles", egaux = "intervalles \u00e9gaux")[[methode]], ", ", K, " classes)"))
  if (!nzchar(source)) res <- alerte(res, "La source des donn\u00e9es n'est pas renseign\u00e9e : une carte doit toujours la citer.")
  t <- sf::st_drop_geometry(g[ok, ]); t <- t[order(-t$valeur), ]; hi <- t[1, ]; lo <- t[nrow(t), ]; N <- nrow(g)
  res <- ajout_texte(res, "Couverture et niveau", sprintf("La carte renseigne %d des %d unit\u00e9s du fond (%s%s%%). Les valeurs vont de %s%s (%s) \u00e0 %s%s (%s), avec une m\u00e9diane de %s%s.",
    nrow(t), N, fr(100 * nrow(t) / N, 0), NBSP, fr(lo$valeur, dec), u, lo$nom, fr(hi$valeur, dec), u, hi$nom, fr(stats::median(v), dec), u))
  hauts <- t$nom[t$classe == K]
  res <- ajout_texte(res, "R\u00e9partition", if (K > 1 && length(hauts)) sprintf("La classe la plus \u00e9lev\u00e9e (au-del\u00e0 de %s%s) r\u00e9unit %d unit\u00e9(s) : %s.", fr(B[K - 1], dec), u, length(hauts), enumerer(hauts)) else "Toutes les unit\u00e9s rel\u00e8vent d'une m\u00eame classe.")
  if (nrow(t) / N < .8) res <- alerte(res, manq, " unit\u00e9s sans donn\u00e9es : la carte ne d\u00e9crit pas l'ensemble du territoire.")
  if (max(t$n) > 1 && any(t$n < 5)) res <- alerte(res, sum(t$n < 5), " unit\u00e9(s) reposent sur moins de 5 observations : ", enumerer(t$nom[t$n < 5]), ".")
  res$valeurs <- list(n = nrow(t), bornes = B, effectifs = eff, inconnus = A$inconnus); sp <- if (spatial) analyse_spatiale(g) else NULL
  if (spatial && is.null(sp)) res <- alerte(res, "Analyse spatiale non r\u00e9alis\u00e9e : moins de 10 unit\u00e9s contigu\u00ebs renseign\u00e9es.")
  if (!is.null(sp)) {
    i <- match(g$cle, sp$table$cle); for (c0 in c("lisa", "lisa_p", "lisa_fdr")) g[[c0]] <- sp$table[[c0]][i]; res$valeurs$moran <- sp$I; res$valeurs$moran_p <- sp$p
    res <- ajout_texte(res, "Autocorr\u00e9lation spatiale", paste0("L'indice de Moran vaut ", fr(sp$I, 3), " (", fr_p(sp$p), ", 999 permutations, ", sp$n, " unit\u00e9s). ",
      if (sp$p < .05) paste0("L'autocorr\u00e9lation spatiale est significative et ", if (sp$I > 0) "positive : les unit\u00e9s voisines se ressemblent." else "n\u00e9gative : les unit\u00e9s voisines s'opposent.")
      else paste0("Aucune autocorr\u00e9lation spatiale significative n'est d\u00e9tect\u00e9e au seuil de 5", NBSP, "%.")))
    phr <- character(); for (k in 1:2) { x <- which(g$lisa == k); if (length(x)) phr <- c(phr, sprintf("un regroupement de valeurs %s (%s ; %d sur %d apr\u00e8s contr\u00f4le des fausses d\u00e9couvertes)", c("\u00e9lev\u00e9es", "faibles")[k], enumerer(g$nom[x]), sum(g$lisa_fdr[x]), length(x))) }
    res <- ajout_texte(res, "Foyers locaux", if (length(phr)) paste0("Les indices locaux (LISA, seuil de 5", NBSP, "%) font ressortir ", paste(phr, collapse = " et "), ".",
      if (!any(g$lisa_fdr[g$lisa %in% 1:2])) " Aucun de ces foyers ne r\u00e9siste \u00e0 ce contr\u00f4le : ils sont \u00e0 pr\u00e9senter comme de simples pistes.") else paste0("Aucun foyer local de valeurs \u00e9lev\u00e9es ou faibles n'est significatif au seuil de 5", NBSP, "%."))
    if (sp$n < 30) res <- alerte(res, "Analyse spatiale sur ", sp$n, " unit\u00e9s seulement : indices de Moran et foyers \u00e0 titre indicatif.")
    if (length(sp$isoles)) res <- alerte(res, "Unit\u00e9s sans voisin renseign\u00e9, exclues de l'analyse spatiale : ", enumerer(sp$isoles), ".")
    nd <- sum(is.na(g$lisa)); ni <- sprintf("%s  (n = %d)", LISA_NOM, tabulate(g$lisa[!is.na(g$lisa)], 5)); co <- LISA_COL
    if (nd) { ni <- c(ni, sprintf("Non analys\u00e9  (n = %d)", nd)); co <- c(co, GRIS) }
    f2 <- paste0(base, "_lisa.png"); tracer(g, ifelse(is.na(g$lisa), 6, g$lisa), ni, co, "Moran local (p < 0,05)", paste0("Regroupements spatiaux : ", tolower(substr(titre, 1, 1)), substring(titre, 2)),
      paste0("Contigu\u00eft\u00e9 reine, poids standardis\u00e9s en ligne, 9 999 permutations, sans correction pour tests multiples.\n", pied), f2, unlist(agrandissement), etiquettes)
    res <- ajout_fig(res, f2, paste0("Foyers locaux (indices de Moran locaux, seuil de 5", NBSP, "%, sans correction pour tests multiples)"))
  }
  tab <- sf::st_drop_geometry(g); tab$cle <- NULL; tab <- tab[order(-tab$valeur), ]; tab$classe <- nc[tab$classe]; if (!is.null(tab$lisa)) tab$lisa <- sub(" \\(.*", "", LISA_NOM)[tab$lisa]
  rownames(tab) <- NULL; ecrire_csv(tab, paste0(base, "_tableau.csv")); res$table <- tab; x <- utils::head(tab[!is.na(tab$valeur), ], 10)
  D <- data.frame(x$nom, x$zone, x$n, fr(x$valeur, dec), x$classe); names(D) <- c("Unit\u00e9", "Zone", "Observations", if (nzchar(unite)) paste0("Valeur (", unite, ")") else "Valeur", "Classe")
  if (length(unique(g$zone)) < 2) D$Zone <- NULL
  if (max(t$n) == 1) D$Observations <- NULL
  ajout_tab(res, "Les dix valeurs les plus \u00e9lev\u00e9es", D)
}
