# Analyse automatique d'une série chronologique : contrôle, décomposition, tests, modèles, prévision.
MOIS <- c("janvier", "f\u00e9vrier", "mars", "avril", "mai", "juin", "juillet", "ao\u00fbt", "septembre", "octobre", "novembre", "d\u00e9cembre")
JOURS <- c("lundi", "mardi", "mercredi", "jeudi", "vendredi", "samedi", "dimanche")
TRIM <- paste(c("premier", "deuxi\u00e8me", "troisi\u00e8me", "quatri\u00e8me"), "trimestre")
FREQ <- c(journaliere = 7, hebdomadaire = 52, mensuelle = 12, trimestrielle = 4, annuelle = 1)

debut_periode <- function(d, freq) switch(freq, journaliere = d, hebdomadaire = d - (as.integer(format(d, "%u")) - 1), mensuelle = as.Date(format(d, "%Y-%m-01")),
  trimestrielle = as.Date(sprintf("%s-%02d-01", format(d, "%Y"), 3 * ((as.integer(format(d, "%m")) - 1) %/% 3) + 1)), annuelle = as.Date(format(d, "%Y-01-01")))
pas_date <- function(freq) c(journaliere = "day", hebdomadaire = "week", mensuelle = "month", trimestrielle = "quarter", annuelle = "year")[[freq]]
libelle <- function(d, freq) switch(freq, annuelle = format(d, "%Y"), trimestrielle = paste0("T", (as.integer(format(d, "%m")) + 2) %/% 3, " ", format(d, "%Y")),
  mensuelle = paste(MOIS[as.integer(format(d, "%m"))], format(d, "%Y")), format(d, "%d/%m/%Y"))
interpoler <- function(v) stats::approx(which(!is.na(v)), v[!is.na(v)], seq_along(v))$y

# Vrai si les variations sont plus stables dans le temps en logarithme qu'à l'échelle d'origine.
log_utile <- function(y) {
  if (!all(y > 0)) return(FALSE)
  inst <- function(v) { d <- diff(v); k <- length(d) %/% 2; a <- stats::sd(d[1:k]); b <- stats::sd(d[(k + 1):length(d)]); if (a > 0 && b > 0) abs(log(b / a)) else Inf }
  inst(log(y)) < inst(y)
}

force_stl <- function(z) {
  s <- stats::stl(z, s.window = 7, robust = TRUE)$time.series; R <- s[, "remainder"]
  list(s = s, FT = max(0, 1 - stats::var(R) / stats::var(R + s[, "trend"])), FS = max(0, 1 - stats::var(R) / stats::var(R + s[, "seasonal"])))
}

# Rend les prévisions de tous les modèles ; ordres d'ETS et d'ARIMA choisis par AICc (package forecast).
ajuster <- function(z, m, h, quoi) switch(quoi,
  naif = forecast::naive(z, h, level = c(80, 95)), derive = forecast::rwf(z, h, drift = TRUE, level = c(80, 95)),
  naif_s = forecast::snaive(z, h, level = c(80, 95)),
  ETS = if (m > 24) forecast::stlf(z, h = h, method = "ets", level = c(80, 95), robust = TRUE) else forecast::forecast(forecast::ets(z, additive.only = TRUE), h = h, level = c(80, 95)),
  ARIMA = if (m > 24) forecast::stlf(z, h = h, method = "arima", level = c(80, 95), robust = TRUE) else forecast::forecast(forecast::auto.arima(z), h = h, level = c(80, 95)))
nom_modele <- function(f, quoi) if (quoi %in% c("ETS", "ARIMA")) sub("with drift", "avec d\u00e9rive", sub("with non-zero mean", "avec constante", sub(" with zero mean", "", gsub("\\s+", " ", trimws(f$method))))) else c(naif = "Na\u00eff", derive = "D\u00e9rive", naif_s = "Na\u00eff saisonnier")[[quoi]]

#' Analyse et prévision d'une série chronologique, avec interprétation
#'
#' Contrôle la série, la décompose (STL), teste sa stationnarité (Dickey-Fuller augmenté, KPSS), compare des
#' modèles naïfs, ETS et ARIMA sur des périodes mises de côté, puis prévoit avec le plus précis (RMSE).
#'
#' @param donnees data.frame ou chemin d'un fichier `.csv`, `.tsv`, `.txt`, `.xlsx`, `.xls` ou `.dta`.
#' @param date nom de la colonne de dates (`2020-03-05`, `05/03/2020`, `2020-03`, `03/2020` ou `2020`).
#' @param valeur nom de la colonne de valeurs.
#' @param frequence `"auto"`, `"journaliere"`, `"hebdomadaire"`, `"mensuelle"`, `"trimestrielle"` ou `"annuelle"`.
#' @param agregation `"moyenne"`, `"mediane"`, `"somme"` ou `"derniere"` quand il y a plusieurs valeurs par période.
#' @param horizon nombre de périodes à prévoir.
#' @param origines nombre d'évaluations successives hors échantillon.
#' @param log `"auto"`, `TRUE` ou `FALSE` : analyser la série en logarithme ?
#' @param titre,unite,source,auteur textes affichés sur les figures.
#' @param decimale nombre de décimales affichées.
#' @param feuille feuille à lire, pour un classeur Excel.
#' @param sortie dossier où écrire les fichiers. Par défaut (`NULL`), le dossier temporaire de la session R, effacé à la fermeture : indiquez un dossier pour conserver les résultats.
#' @param nom préfixe des fichiers créés (lettres, chiffres, `-` et `_`).
#' @return Un objet de classe `cartoserie` (voir [carte_auto()]) ; `valeurs$previsions` contient les prévisions
#'   avec leurs intervalles à 80 et 95 pour cent, `valeurs$comparaison` la précision de chaque modèle.
#' @seealso [carte_auto()], [rapport_auto()], [lancer_config()]
#' @examples
#' d <- data.frame(annee = 1871:1900, debit = as.numeric(datasets::Nile)[1:30])
#' r <- serie_auto(d, "annee", "debit", horizon = 2, origines = 1, source = "datasets::Nile",
#'                 sortie = tempdir())
#' r$valeurs$previsions
#' @export
serie_auto <- function(donnees, date, valeur, frequence = "auto", agregation = "moyenne", horizon = NULL, origines = 4, log = "auto", titre = NULL, unite = "",
                       source = "", auteur = "", decimale = NULL, feuille = 1, sortie = NULL, nom = "serie") {
  base <- preparer_sortie(sortie, nom); df <- lire(donnees, feuille); verifier_colonnes(df, c(date, valeur)); if (is.null(titre)) titre <- valeur
  res <- nouveau(titre, "serie"); u <- if (nzchar(unite)) paste0(NBSP, unite) else ""; pc <- paste0(NBSP, "%")
  d <- data.frame(d = en_date(df[[date]]), v = en_nombre(df[[valeur]])); mal <- sum(is.na(d$d)); nv <- sum(is.na(d$v)); d <- stats::na.omit(d); d <- d[order(d$d), ]
  if (mal) res <- alerte(res, mal, " date(s) non reconnue(s), lignes ignor\u00e9es."); if (nv) res <- alerte(res, nv, " valeur(s) manquante(s) ou non num\u00e9rique(s) ignor\u00e9e(s).")
  if (length(unique(d$d)) < 3) stop("Moins de 3 dates exploitables : v\u00e9rifiez les colonnes de date et de valeur.", call. = FALSE)
  e <- stats::median(as.numeric(diff(unique(d$d)))); freq <- if (frequence != "auto") frequence else if (e <= 2) "journaliere" else if (e <= 10) "hebdomadaire" else if (e <= 45) "mensuelle" else if (e <= 135) "trimestrielle" else "annuelle"
  if (!freq %in% names(FREQ)) stop("frequence : auto, ", paste(names(FREQ), collapse = ", "), ".", call. = FALSE)
  fo <- list(moyenne = mean, mediane = stats::median, somme = sum, derniere = function(x) x[length(x)])[[agregation]]; if (is.null(fo)) stop("agregation : moyenne, mediane, somme, derniere.", call. = FALSE)
  m <- FREQ[[freq]]; pd <- debut_periode(d$d, freq); x <- seq(min(pd), max(pd), by = pas_date(freq)); n <- length(x); k0 <- as.character(x)
  y0 <- as.numeric(tapply(d$v, as.character(pd), fo)[k0]); trous <- is.na(y0); nt <- sum(trous); L <- function(p) libelle(p, freq); besoin <- max(12, if (m <= 12) 2 * m + 4 else 12)
  if (n < besoin) stop("S\u00e9rie trop courte : ", n, " p\u00e9riodes, il en faut au moins ", besoin, ".", call. = FALSE)
  if (nt) { rl <- rle(trous); res <- alerte(res, nt, " p\u00e9riode(s) sans donn\u00e9e sur ", n, " (", fr(100 * nt / n, 1), pc, "), estim\u00e9e(s) par interpolation lin\u00e9aire ; plus longue interruption : ",
                                            max(rl$lengths[rl$values]), " p\u00e9riode(s).", if (nt / n > .1) " Proportion \u00e9lev\u00e9e : r\u00e9sultats \u00e0 prendre avec prudence.") }
  nb <- range(table(as.character(pd)))
  if (nb[2] > 3 * nb[1]) res <- alerte(res, "Le nombre d'observations par p\u00e9riode varie de ", nb[1], " \u00e0 ", nb[2], " : une partie des variations peut venir du changement des sites ou unit\u00e9s relev\u00e9s, et non du ph\u00e9nom\u00e8ne \u00e9tudi\u00e9.")
  y <- if (nt) interpoler(y0) else y0; if (diff(range(y)) == 0) stop("La s\u00e9rie est constante : aucune analyse possible.", call. = FALSE)
  dec <- if (is.null(decimale)) decimales(y) else decimale; pos <- all(y > 0); lg <- if (identical(log, "auto")) log_utile(y) else isTRUE(log)
  if (lg && !pos) stop("log impossible : la s\u00e9rie contient des valeurs nulles ou n\u00e9gatives.", call. = FALSE)
  inv <- if (lg) exp else if (pos) function(v) pmax(v, 0) else identity; num <- switch(as.character(m), `12` = as.integer(format(x, "%m")), `4` = (as.integer(format(x, "%m")) + 2) %/% 3, `7` = as.integer(format(x, "%u")), NULL)
  z <- stats::ts(if (lg) base::log(y) else y, frequency = m, start = if (is.null(num)) 1 else c(1, num[1])); h <- as.integer(if (is.null(horizon)) c(`1` = 3, `4` = 4, `7` = 14, `12` = 12, `52` = 13)[[as.character(m)]] else horizon)
  if (h < 1) stop("horizon doit \u00eatre au moins \u00e9gal \u00e0 1.", call. = FALSE)
  pied <- paste0("Source : ", if (nzchar(source)) source else "\u00e0 pr\u00e9ciser", ".", if (nzchar(auteur)) paste0(" R\u00e9alisation : ", sans_point(auteur), ".")); if (!nzchar(source)) res <- alerte(res, "La source des donn\u00e9es n'est pas renseign\u00e9e.")
  th <- ggplot2::theme_minimal(base_size = 9.5) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 11, hjust = .5), plot.caption = ggplot2::element_text(hjust = 0, size = 6.5), plot.caption.position = "plot",
    legend.position = "bottom", legend.title = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank(), axis.line = ggplot2::element_line(linewidth = .3))
  garder <- function(p, suf, leg, H = 3.8) { f <- paste0(base, "_", suf, ".png"); p <- p + ggplot2::guides(colour = ggplot2::guide_legend(order = 1), fill = ggplot2::guide_legend(order = 2), shape = ggplot2::guide_legend(order = 2))
    suppressWarnings(ggplot2::ggsave(f, p, width = 8, height = H, dpi = 200, bg = "white")); res <<- ajout_fig(res, f, leg) }
  BLEU <- "#1f4e9e"; ROUGE <- "#c0392b"; aes <- ggplot2::aes; lab <- function(t) ggplot2::labs(title = t, x = NULL, y = if (nzchar(unite)) unite else valeur, caption = pied)
  # 1. Description
  w <- if (m > 1) m else 5; ma <- as.numeric(stats::filter(y, if (w %% 2) rep(1 / w, w) else c(.5, rep(1, w - 1), .5) / w)); G <- data.frame(x, y, ma, trous); lm <- sprintf("Moyenne mobile (%d p\u00e9riodes)", w)
  p <- ggplot2::ggplot(G, aes(.data$x)) + ggplot2::geom_line(aes(y = .data$y, colour = "S\u00e9rie"), linewidth = .45) + ggplot2::geom_line(aes(y = .data$ma, colour = lm), linewidth = .8, na.rm = TRUE) + lab(titre) + th
  if (nt) p <- p + ggplot2::geom_point(data = G[trous, ], aes(y = .data$y, shape = "Valeur interpol\u00e9e"), colour = "#555555", size = 1.2) + ggplot2::scale_shape_manual(values = 1)
  garder(p + ggplot2::scale_colour_manual(values = stats::setNames(c(BLEU, ROUGE), c("S\u00e9rie", lm)), breaks = c("S\u00e9rie", lm)), "evolution", "\u00c9volution de la s\u00e9rie et moyenne mobile")
  txt <- sprintf("La s\u00e9rie %s couvre %d p\u00e9riodes, de %s \u00e0 %s. Sa moyenne est de %s%s, avec un minimum de %s%s (%s) et un maximum de %s%s (%s).", sub("journaliere", "journali\u00e8re", freq), n, L(x[1]), L(x[n]), fr(mean(y), dec), u,
                 fr(min(y0, na.rm = TRUE), dec), u, L(x[which.min(y0)]), fr(max(y0, na.rm = TRUE), dec), u, L(x[which.max(y0)])); tc <- NA
  if (pos && freq != "journaliere" && n >= 3 * w) { tc <- 100 * ((mean(y[(n - w + 1):n]) / mean(y[1:w]))^(m / (n - w)) - 1)
    txt <- paste0(txt, " Entre les ", w, " premi\u00e8res et les ", w, " derni\u00e8res p\u00e9riodes, la variation moyenne est de ", fr(tc, 1), pc, " par an.") }
  res <- ajout_texte(res, "\u00c9volution", txt)
  # 2. Décomposition
  FT <- FS <- NA
  if (m > 1 && n >= 2 * m + 5) {
    S <- force_stl(z); FT <- S$FT; FS <- S$FS; nm <- c(paste0("S\u00e9rie", if (lg) " (log)"), "Tendance", "Saison", "Reste")
    D <- data.frame(x = rep(x, 4), v = c(z, S$s[, "trend"], S$s[, "seasonal"], S$s[, "remainder"]), c = factor(rep(nm, each = n), nm))
    garder(ggplot2::ggplot(D, aes(.data$x, .data$v)) + ggplot2::geom_line(colour = BLEU, linewidth = .4) + ggplot2::facet_grid(c ~ ., scales = "free_y", switch = "y") + ggplot2::labs(title = paste("D\u00e9composition STL :", titre), x = NULL, y = NULL, caption = pied) + th, "decomposition", "D\u00e9composition STL (tendance, saison, reste)", 6.4)
    mot <- function(q) if (q >= .64) "forte" else if (q >= .3) "mod\u00e9r\u00e9e" else "faible"; txt <- sprintf("La tendance est %s (indice %s sur 1) et la saisonnalit\u00e9 %s (indice %s).", mot(FT), fr(FT, 2), mot(FS), fr(FS, 2))
    if (FS >= .3 && !is.null(num)) { q <- utils::tail(seq_len(n), 5 * m); sa <- tapply(as.numeric(S$s[q, "seasonal"]), num[q], mean); NL <- switch(as.character(m), `12` = MOIS, `4` = TRIM, JOURS)
      ec <- function(a) if (lg) paste0(" (", if (a > 0) "+", fr(100 * (exp(a) - 1), 0), pc, " par rapport \u00e0 la tendance)") else ""; res$valeurs$saison_haut <- NL[which.max(sa)]; res$valeurs$saison_bas <- NL[which.min(sa)]
      txt <- paste0(txt, " Sur les derniers cycles (cinq au plus), le point haut est : ", NL[which.max(sa)], ec(max(sa)), " ; le point bas : ", NL[which.min(sa)], ec(min(sa)), ".") }
    res <- ajout_texte(res, "Tendance et saisonnalit\u00e9", txt); r <- as.numeric(S$s[, "remainder"]); q <- stats::quantile(r, c(.25, .75)); a <- which(r < q[1] - 3 * diff(q) | r > q[2] + 3 * diff(q))
    if (length(a)) res <- alerte(res, length(a), " valeur(s) atypique(s) \u00e0 v\u00e9rifier : ", enumerer(vapply(a, function(i) L(x[i]), ""), 8), ". Elles ont \u00e9t\u00e9 conserv\u00e9es.")
  }
  # 3. Stationnarité (adf.test inclut toujours une tendance)
  ten <- m == 1 || (!is.na(FT) && FT > .64); pa <- suppressWarnings(tseries::adf.test(z)$p.value); pk <- suppressWarnings(tseries::kpss.test(z, null = if (ten) "Trend" else "Level")$p.value); au <- if (ten) "autour d'une tendance" else "autour d'un niveau constant"
  bp <- function(p) if (p <= .01) "p \u2264 0,01" else fr_p(p); co <- if (pa >= .05 && pk < .05) paste0("les deux tests s'accordent : la s\u00e9rie n'est pas stationnaire ", au, ", une diff\u00e9renciation est justifi\u00e9e") else
    if (pa < .05 && pk >= .05) paste0("les deux tests s'accordent : la s\u00e9rie est stationnaire ", au) else "les deux tests ne concordent pas : la conclusion reste incertaine"
  res <- ajout_texte(res, "Stationnarit\u00e9", paste0("Test de Dickey-Fuller augment\u00e9 (hypoth\u00e8se nulle : racine unitaire) : ", bp(pa), ". Test KPSS (hypoth\u00e8se nulle : stationnarit\u00e9) : ", if (pk >= .1) "p \u2265 0,10" else bp(pk), ". Au seuil de 5", pc, ", ", co, "."))
  zz <- diff(as.numeric(z)); la <- min(if (m > 1) 3 * m else 15, length(zz) %/% 2 - 1, 60); A <- rbind(data.frame(k = 1:la, v = stats::acf(zz, la, plot = FALSE)$acf[-1], t = "Autocorr\u00e9lation"), data.frame(k = 1:la, v = stats::pacf(zz, la, plot = FALSE)$acf[, 1, 1], t = "Autocorr\u00e9lation partielle"))
  garder(ggplot2::ggplot(A, aes(.data$k, .data$v)) + ggplot2::geom_col(width = .25, fill = BLEU) + ggplot2::geom_hline(yintercept = c(-1, 1) * 1.96 / sqrt(length(zz)), linetype = 2, colour = ROUGE) + ggplot2::facet_wrap(~t) + ggplot2::labs(x = "D\u00e9calage", y = NULL, caption = pied) + th, "acf", "Autocorr\u00e9lations de la s\u00e9rie diff\u00e9renci\u00e9e", 3)
  # 4. Comparaison hors échantillon (origine glissante ; ordres choisis à nouveau à chaque origine)
  K <- min(as.integer(origines), (n - max(if (m <= 24) 3 * m else 2 * m + 5, 10)) %/% h); h1 <- h
  if (K < 1) { h1 <- max(1, min(h, n %/% 5)); K <- 1; res <- alerte(res, "S\u00e9rie courte : mod\u00e8les compar\u00e9s une seule fois, sur ", h1, " p\u00e9riode(s).") }
  cp <- n - h1 * (K:1); Q <- c("naif", "derive", if (m > 1 && cp[1] >= 2 * m) "naif_s", "ETS", "ARIMA"); sous <- function(c0) stats::ts(z[1:c0], frequency = m, start = stats::start(z)); obs <- unlist(lapply(cp, function(c0) y[c0 + 1:h1]))
  E <- sapply(Q, function(q) unlist(lapply(cp, function(c0) { f <- tryCatch(suppressWarnings(ajuster(sous(c0), m, h1, q)), error = function(e) NULL); if (is.null(f)) rep(NA, h1) else as.numeric(inv(f$mean)) })))
  E <- matrix(E, ncol = length(Q)); er <- obs - E; a0 <- y[1:cp[1]]; pas <- if (m > 1 && cp[1] > m) m else 1; ech <- mean(abs(diff(a0, pas)))
  C <- data.frame(cle = Q, rmse = sqrt(colMeans(er^2)), mae = colMeans(abs(er)), mape = if (all(obs != 0)) 100 * colMeans(abs(er / obs)) else NA, mase = colMeans(abs(er)) / ech); C <- C[is.finite(C$rmse), ]; C <- C[order(C$rmse), ]; b <- C[1, ]
  FF <- lapply(stats::setNames(C$cle, C$cle), function(q) suppressWarnings(ajuster(z, m, h, q))); C$modele <- vapply(C$cle, function(q) nom_modele(FF[[q]], q), ""); f <- FF[[b$cle]]; no <- C$modele[1]
  ref <- min(C$rmse[C$cle %in% c("naif", "naif_s")]); ga <- 100 * (1 - b$rmse / ref)
  res <- ajout_texte(res, "Choix du mod\u00e8le", paste0(nrow(C), " mod\u00e8les ont \u00e9t\u00e9 compar\u00e9s sur ", K * h1, " p\u00e9riodes mises de c\u00f4t\u00e9 (", K, " \u00e9valuation(s) \u00e0 ", h1, " p\u00e9riode(s)), ", if (lg) "en logarithme" else "\u00e0 l'\u00e9chelle d'origine", ". Le plus pr\u00e9cis est ", if (b$cle %in% c("ETS", "ARIMA")) paste0("la famille ", b$cle) else no, ", avec une erreur absolue moyenne de ", fr(b$mae, max(dec, 1)), u,
    if (is.finite(b$mape)) paste0(" (", fr(b$mape, 1), pc, " des valeurs observ\u00e9es)"), ". ", if (ga >= 5) paste0("Il r\u00e9duit l'erreur quadratique de ", fr(ga, 0), pc, " par rapport \u00e0 la meilleure m\u00e9thode na\u00efve.") else if (grepl("^naif", b$cle))
      "Aucun mod\u00e8le plus \u00e9labor\u00e9 ne fait mieux que cette m\u00e9thode na\u00efve : la s\u00e9rie est difficile \u00e0 pr\u00e9voir." else "Il ne fait pas nettement mieux qu'une m\u00e9thode na\u00efve : la s\u00e9rie est difficile \u00e0 pr\u00e9voir."))
  # 5. Prévision
  fut <- seq(x[n], by = pas_date(freq), length.out = h + 1)[-1]; P <- data.frame(periode = vapply(seq_len(h), function(i) L(fut[i]), ""), prevision = as.numeric(inv(f$mean)), bas80 = as.numeric(inv(f$lower[, 1])), haut80 = as.numeric(inv(f$upper[, 1])), bas95 = as.numeric(inv(f$lower[, 2])), haut95 = as.numeric(inv(f$upper[, 2])))
  q <- utils::tail(seq_len(n), if (m > 1) 8 * m else n); H <- cbind(P, x = fut)
  garder(ggplot2::ggplot() + ggplot2::geom_ribbon(data = H, aes(.data$x, ymin = .data$bas95, ymax = .data$haut95, fill = "Intervalle \u00e0 95 %"), alpha = .35) + ggplot2::geom_ribbon(data = H, aes(.data$x, ymin = .data$bas80, ymax = .data$haut80, fill = "Intervalle \u00e0 80 %"), alpha = .5) +
    ggplot2::geom_line(data = G[q, ], aes(.data$x, .data$y, colour = "Observ\u00e9"), linewidth = .5) + ggplot2::geom_line(data = H, aes(.data$x, .data$prevision, colour = "Pr\u00e9vision"), linewidth = .8) + ggplot2::scale_colour_manual(values = stats::setNames(c(BLEU, ROUGE), c("Observ\u00e9", "Pr\u00e9vision"))) +
    ggplot2::scale_fill_manual(values = stats::setNames(c("#e08a80", "#f0c4be"), c("Intervalle \u00e0 80 %", "Intervalle \u00e0 95 %"))) + lab(paste("Pr\u00e9vision :", titre)) + th, "prevision", paste0("Pr\u00e9vision \u00e0 ", h, " p\u00e9riode(s), mod\u00e8le ", no))
  v <- P[h, ]; res <- ajout_texte(res, "Pr\u00e9vision", paste0("R\u00e9estim\u00e9 sur toute la s\u00e9rie, le mod\u00e8le ", no, " pr\u00e9voit ", fr(v$prevision, dec), u, " en ", v$periode, ", avec un intervalle \u00e0 95", pc, " de ", fr(v$bas95, dec), " \u00e0 ", fr(v$haut95, dec), u, ". Cette pr\u00e9vision prolonge les r\u00e9gularit\u00e9s pass\u00e9es : elle n'anticipe ni choc ni changement de politique."))
  r <- as.numeric(stats::na.omit(stats::residuals(f))); np <- if (b$cle == "ARIMA" && m <= 24) sum(forecast::arimaorder(f$model)[c(1, 3, 4, 6)], na.rm = TRUE) else 0; nl <- max(min(if (m > 1) 2 * m else 10, length(r) %/% 5), np + 1)
  pl <- stats::Box.test(r, nl, "Ljung-Box", np)$p.value; pj <- tseries::jarque.bera.test(r)$p.value
  res <- ajout_texte(res, "Validit\u00e9 du mod\u00e8le", paste0("Test de Ljung-Box sur les r\u00e9sidus : ", fr_p(pl), ". ", if (pl >= .05) "Aucune autocorr\u00e9lation r\u00e9siduelle n'est d\u00e9tect\u00e9e." else "Il reste de l'autocorr\u00e9lation : le mod\u00e8le n'exploite pas toute l'information.", " Test de normalit\u00e9 de Jarque-Bera : ", fr_p(pj), if (pj >= .05) "." else " ; les r\u00e9sidus ne sont pas normaux, les intervalles sont donc approximatifs."))
  if (n < 50) res <- alerte(res, "S\u00e9rie de ", n, " p\u00e9riodes seulement : les tests ont peu de puissance et le choix du mod\u00e8le est fragile.")
  if (pl < .05) res <- alerte(res, "R\u00e9sidus autocorr\u00e9l\u00e9s : les intervalles de pr\u00e9vision peuvent \u00eatre trop \u00e9troits."); if (any(utils::tail(trous, m))) res <- alerte(res, "Des valeurs r\u00e9centes sont interpol\u00e9es : la pr\u00e9vision en d\u00e9pend directement.")
  res <- ajout_tab(res, "Comparaison des mod\u00e8les hors \u00e9chantillon", stats::setNames(data.frame(C$modele, fr(C$rmse, 2), fr(C$mae, 2), fr(C$mape, 2), fr(C$mase, 2)), c("Mod\u00e8le", "RMSE", "MAE", "MAPE (%)", "MASE")))
  iv <- function(a, b) paste(fr(a, dec), "\u2013", fr(b, dec)); res <- ajout_tab(res, "Pr\u00e9visions", stats::setNames(data.frame(P$periode, fr(P$prevision, dec), iv(P$bas80, P$haut80), iv(P$bas95, P$haut95)), c("P\u00e9riode", "Pr\u00e9vision", "Intervalle \u00e0 80 %", "Intervalle \u00e0 95 %")))
  ecrire_csv(P, paste0(base, "_previsions.csv")); res$table <- data.frame(periode = vapply(seq_len(n), function(i) L(x[i]), ""), debut = format(x), valeur = y, interpolee = trous); ecrire_csv(res$table, paste0(base, "_serie.csv"))
  res$valeurs <- c(res$valeurs, list(n = n, frequence = freq, manquantes = nt, modele = no, comparaison = C, previsions = P, croissance = tc, force_tendance = FT, force_saison = FS, adf_p = pa, kpss_p = pk, ljung_box_p = pl, moyenne = mean(y)))
  res
}
