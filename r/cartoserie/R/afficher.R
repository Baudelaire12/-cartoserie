# Affichage : figures dans l'onglet Plots, rapport dans Word, dossier des résultats.
figures_de <- function(x) { f <- unlist(lapply(x, function(r) vapply(r$figures, `[`, "", 1))); f[file.exists(f)] }

dessiner <- function(f) {
  for (i in f) dessiner_une(i)
  # RStudio laisse parfois un autre onglet devant les graphiques : on fait passer Plots au premier plan.
  if (length(f) && rstudioapi::isAvailable()) try(rstudioapi::executeCommand("activatePlots", quiet = TRUE), silent = TRUE)
}

dessiner_une <- function(i) {
  im <- png::readPNG(i, native = TRUE); grid::grid.newpage(); grid::grid.raster(im)
}

ouvrir_fichier <- function(f) {
  f <- normalizePath(f, mustWork = TRUE)
  ok <- tryCatch({
    if (.Platform$OS.type == "windows") shell.exec(f)
    else if (system2(if (Sys.info()[["sysname"]] == "Darwin") "open" else "xdg-open", shQuote(f), stdout = FALSE, stderr = FALSE) != 0) stop("ouverture")
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) message("Ouvrez ce fichier vous-m\u00eame : ", f)
  invisible(ok)
}

# Un rapport resté ouvert dans Word est verrouillé : on écrit alors à côté, sans rien perdre.
chemin_libre <- function(f) {
  libre <- function(p) !file.exists(p) || suppressWarnings(tryCatch({ con <- file(p, "ab"); close(con); TRUE }, error = function(e) FALSE))
  if (libre(f)) return(f)
  i <- 2; g <- function(i) sub("(\\.[a-z]+)$", paste0("_", i, "\\1"), f); while (!libre(g(i))) i <- i + 1
  message(basename(f), " est ouvert dans un autre logiciel : le nouveau rapport est enregistr\u00e9 sous ", basename(g(i)), ".")
  g(i)
}

#' Affiche les cartes et les graphiques, et ouvre le rapport
#'
#' Les figures s'affichent dans la fenêtre graphique (l'onglet « Plots » de RStudio, où les flèches
#' passent de l'une à l'autre) et le rapport s'ouvre dans Word ou, à défaut, dans le navigateur.
#' Dans une session interactive, [lancer_config()] le fait de lui-même.
#'
#' @param x résultat de [lancer_config()], de [carte_auto()] ou de [serie_auto()].
#' @param rapport ouvrir aussi le rapport, s'il y en a un ?
#' @param dossier ouvrir aussi le dossier des résultats ?
#' @return `x`, de façon invisible.
#' @examples
#' d <- data.frame(dep = c("Borgou", "Zou", "Mono", "Littoral"), taux = c(51.2, 36.5, 25.9, 4.2))
#' r <- carte_auto(d, "dep", "taux", fond = "benin_departements", source = "EDS 2017-2018",
#'                 agrandissement = "aucun", spatial = FALSE, sortie = tempdir())
#' afficher(r)
#' @export
afficher <- function(x, rapport = TRUE, dossier = FALSE) {
  projet <- inherits(x, "cartoserie_projet")
  if (!projet && !inherits(x, "cartoserie")) stop("afficher() attend le r\u00e9sultat de lancer_config(), carte_auto() ou serie_auto(). Exemple : r <- lancer_config(p), puis afficher(r).", call. = FALSE)
  f <- figures_de(if (projet) x$resultats else list(x)); r <- if (projet) x$rapports[file.exists(x$rapports)] else character()
  if (!length(f) && !length(r)) stop("Les fichiers de ce r\u00e9sultat n'existent plus : relancez l'analyse.", call. = FALSE)
  dessiner(rev(f))   # la première carte est tracée en dernier : c'est elle qui reste à l'écran
  if (rapport && length(r)) { w <- grep("\\.docx$", r, value = TRUE); ouvrir_fichier(if (length(w)) w[1] else r[1]) }
  if (dossier) ouvrir_fichier(dirname(c(f, r)[1]))
  invisible(x)
}

#' @rdname afficher
#' @param ... ignoré.
#' @export
plot.cartoserie <- function(x, ...) afficher(x)

#' @rdname afficher
#' @export
plot.cartoserie_projet <- function(x, ...) afficher(x, rapport = FALSE)

#' @rdname afficher
#' @export
print.cartoserie_projet <- function(x, ...) {
  f <- c(x$rapports, figures_de(x$resultats)); cat("R\u00e9sultats dans : ", normalizePath(dirname(f[1]), "/", mustWork = FALSE), "\n", paste0("  ", basename(f), "\n"),
    "Pour tout revoir : afficher(r), o\u00f9 r est le nom donn\u00e9 au r\u00e9sultat.\n", sep = ""); invisible(x)
}
