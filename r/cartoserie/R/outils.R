# Fonctions communes : lecture, nombres et dates à la française, contrôles.
NBSP <- "\u00a0"

lire <- function(donnees, feuille = 1) {
  if (is.data.frame(donnees)) return(as.data.frame(donnees))
  if (!file.exists(donnees)) stop("Fichier introuvable : ", donnees, call. = FALSE)
  ext <- tolower(tools::file_ext(donnees))
  besoin <- function(p) if (!requireNamespace(p, quietly = TRUE)) stop("Installez le package ", p, " pour lire ce fichier.", call. = FALSE)
  if (ext %in% c("xlsx", "xls")) { besoin("readxl"); return(as.data.frame(readxl::read_excel(donnees, sheet = feuille))) }
  if (ext == "dta") { besoin("haven"); return(as.data.frame(haven::zap_labels(haven::read_dta(donnees)))) }
  if (!ext %in% c("csv", "tsv", "txt")) stop("Format non pris en charge : .", ext, call. = FALSE)
  brut <- readLines(donnees, warn = FALSE, encoding = "UTF-8")
  if (!all(validUTF8(brut))) brut <- iconv(brut, "CP1252", "UTF-8")
  brut <- sub("^\ufeff", "", brut)
  seps <- c(";", "\t", ",", "|"); sep <- seps[which.max(stringi::stri_count_fixed(brut[1], seps))]
  utils::read.table(text = brut, sep = sep, header = TRUE, quote = "\"", comment.char = "", check.names = FALSE,
                    stringsAsFactors = FALSE, fill = TRUE, na.strings = c("", "NA", "NaN"), encoding = "UTF-8")
}

verifier_colonnes <- function(df, cols) {
  manque <- setdiff(cols, names(df))
  if (length(manque)) stop("Colonne(s) absente(s) : ", paste(manque, collapse = ", "), ". Colonnes disponibles : ",
                           paste(names(df), collapse = ", "), call. = FALSE)
}

en_nombre <- function(x) {
  if (!is.numeric(x)) {
    t <- gsub("[\\s\u00a0\u202f]", "", as.character(x), perl = TRUE)
    v <- !is.na(t) & grepl(",", t) & !grepl(".", t, fixed = TRUE); t[v] <- gsub(",", ".", t[v], fixed = TRUE)
    x <- suppressWarnings(as.numeric(t))
  }
  x <- as.numeric(x); x[!is.finite(x)] <- NA; x
}

en_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(format(x, "%Y-%m-%d")))
  t <- sub("[T ]\\d{2}:\\d{2}.*$", "", trimws(as.character(x))); out <- rep(as.Date(NA), length(t))
  essai <- function(motif, fmt, pre = "", post = "") {
    m <- !is.na(t) & grepl(paste0("^", motif, "$"), t); if (any(m)) out[m] <<- as.Date(paste0(pre, t[m], post), format = fmt)
  }
  essai("\\d{4}-\\d{1,2}-\\d{1,2}", "%Y-%m-%d"); essai("\\d{1,2}/\\d{1,2}/\\d{4}", "%d/%m/%Y")
  essai("\\d{1,2}-\\d{1,2}-\\d{4}", "%d-%m-%Y"); essai("\\d{4}/\\d{1,2}/\\d{1,2}", "%Y/%m/%d")
  essai("\\d{4}-\\d{1,2}", "%Y-%m-%d", post = "-01"); essai("\\d{1,2}/\\d{4}", "%d/%m/%Y", pre = "01/")
  essai("\\d{4}", "%Y-%m-%d", post = "-01-01"); out
}

norm <- function(s) gsub("[^a-z0-9]", "", tolower(stringi::stri_trans_general(as.character(s), "Latin-ASCII")))

fr <- function(x, d = 1) {
  s <- ifelse(is.finite(x), formatC(x, format = "f", digits = d, big.mark = NBSP, decimal.mark = ","), "n.d.")
  ifelse(grepl("^-", s) & !grepl("[1-9]", s), sub("^-", "", s), s)
}
fr_p <- function(p) if (!is.finite(p)) "n.d." else if (p < .001) "p < 0,001" else paste("p =", fr(p, 3))
decimales <- function(v) {
  v <- abs(v[is.finite(v) & v != 0]); if (!length(v)) return(0)
  m <- stats::median(v); if (m >= 100) 0 else if (m >= 1) 1 else if (m >= .1) 2 else 3
}
enumerer <- function(x, maxi = 12) {
  n <- length(x); if (!n) return("")
  if (n > maxi) return(paste0(paste(x[1:maxi], collapse = ", "), " et ", n - maxi, if (n - maxi > 1) " autres" else " autre"))
  if (n == 1) as.character(x) else paste(paste(x[-n], collapse = ", "), "et", x[n])
}
preparer_sortie <- function(sortie, nom) {
  if (is.null(sortie)) { sortie <- tempdir(); message("Fichiers \u00e9crits dans un dossier temporaire ; pr\u00e9cisez \u00ab sortie \u00bb pour les conserver : ", sortie) }
  if (!grepl("^[[:alnum:]_-]+$", nom)) stop("nom : lettres, chiffres, - et _ uniquement.", call. = FALSE)
  dir.create(sortie, showWarnings = FALSE, recursive = TRUE); file.path(sortie, nom)
}
ecrire_csv <- function(d, f) {
  con <- file(f, "wb"); on.exit(close(con)); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeLines(enc2utf8(utils::capture.output(utils::write.csv(d, row.names = FALSE, na = ""))), con, useBytes = TRUE)
}
sans_point <- function(x) sub("\\.+$", "", x)
nouveau <- function(titre, genre) structure(list(titre = titre, genre = genre, valeurs = list(), textes = list(), figures = list(),
                                                 tableaux = list(), alertes = character(), table = NULL), class = "cartoserie")
ajout_texte <- function(r, t, p) { r$textes[[length(r$textes) + 1]] <- c(t, p); r }
ajout_fig <- function(r, f, l) { r$figures[[length(r$figures) + 1]] <- c(f, l); r }
ajout_tab <- function(r, t, d) { r$tableaux[[length(r$tableaux) + 1]] <- list(titre = t, donnees = d); r }
alerte <- function(r, ...) { r$alertes <- c(r$alertes, paste0(...)); r }

#' Affiche le résumé d'un résultat
#'
#' @param x un objet `cartoserie`.
#' @param ... ignoré.
#' @return `x`, de façon invisible.
#' @export
print.cartoserie <- function(x, ...) {
  cat(x$titre, "\n"); for (t in x$textes) cat("\n", t[1], " : ", t[2], "\n", sep = "")
  if (length(x$alertes)) cat("\nPoints \u00e0 v\u00e9rifier :\n", paste0("- ", x$alertes, "\n"), sep = "")
  f <- figures_de(list(x)); if (length(f)) { cat("\nFichiers dans : ", normalizePath(dirname(f[1]), "/", mustWork = FALSE), "\n", sep = ""); if (interactive() || isTRUE(getOption("knitr.in.progress"))) dessiner(rev(f)) }
  invisible(x)
}
