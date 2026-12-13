# Les séries de ce fichier sont fabriquées : elles servent à vérifier le code, jamais à un rapport.
T0 <- tempdir(); fond <- system.file("fonds", "benin_communes.geojson", package = "cartoserie"); communes <- sf::st_read(fond, quiet = TRUE)$nom
serie <- function(pas, n, m, bruit = 1) { set.seed(1); t <- seq_len(n) - 1; data.frame(d = seq(as.Date("2015-01-01"), by = pas, length.out = n), v = 100 + .2 * t + 10 * sin(2 * pi * t / max(m, 2)) + rnorm(n, 0, bruit)) }
test_that("nombres et dates", {
  expect_equal(cartoserie:::en_nombre(c("1 234,5", "12.5", "x")), c(1234.5, 12.5, NA))
  expect_equal(as.character(cartoserie:::en_date(c("05/03/2020", "2020-03", "2020", "2020-03-05T00:00:00", "31/02/2020", "abc"))), c("2020-03-05", "2020-03-01", "2020-01-01", "2020-03-05", NA, NA))
  expect_equal(cartoserie:::fr(1234.5), "1 234,5") })
test_that("classes", { v <- c(1, 2, 3, 10, 11, 12, 50, 51); C <- cartoserie:::classer(v, "jenks", 3); expect_equal(C$b, c(3, 12, 51)); expect_equal(tabulate(C$cl), c(3, 3, 2))
  expect_equal(cartoserie:::classer(v, bornes = c(5, 20))$cl, c(1, 1, 1, 2, 2, 2, 3, 3)); expect_error(cartoserie:::classer(rep(1, 5))) })
test_that("carte : noms inconnus, manquants, poids", {
  df <- data.frame(c = c(communes[1:40], "Parakoo", "Lagos"), v = as.character(c("1,5", 1:39, 5, 5))); df$v[4] <- ""; r <- carte_auto(df, "c", "v", sortie = T0, source = "essai")
  expect_equal(r$valeurs$n, 39); expect_equal(r$valeurs$inconnus$proposition, c("Parakou", "")); expect_true(all(file.size(vapply(r$figures, `[`, "", 1)) > 10000))
  r <- carte_auto(data.frame(c = communes[c(1, 1, 2)], v = c(10, 20, 5), w = c(3, 1, 1)), "c", "v", poids = "w", fond = fond, nom_fond = "nom", sortie = T0); expect_equal(max(r$table$valeur, na.rm = TRUE), 12.5)
  expect_error(carte_auto(df, "commune", "v", sortie = T0), "absente"); expect_error(carte_auto(transform(df, c = "inconnu"), "c", "v", sortie = T0), "Aucun nom") })
test_that("toutes les fréquences", { for (k in list(list("day", 120, 7, "journaliere"), list("week", 170, 52, "hebdomadaire"), list("month", 72, 12, "mensuelle"), list("quarter", 40, 4, "trimestrielle"), list("year", 25, 1, "annuelle"))) {
  r <- serie_auto(serie(k[[1]], k[[2]], k[[3]]), "d", "v", sortie = T0, source = "essai"); P <- r$valeurs$previsions; expect_equal(r$valeurs$frequence, k[[4]]); expect_equal(r$valeurs$n, k[[2]])
  expect_true(all(P$bas95 < P$bas80 & P$bas80 < P$prevision & P$prevision < P$haut80 & P$haut80 < P$haut95)) } })
test_that("saison retrouvée, trous, erreurs", { r <- serie_auto(serie("month", 96, 12), "d", "v", sortie = T0, source = "x"); t <- 96:107; expect_equal(r$valeurs$saison_haut, "avril")
  expect_lt(max(abs(r$valeurs$previsions$prevision - (100 + .2 * t + 10 * sin(2 * pi * t / 12)))), 4); d <- serie("month", 60, 12); d$v <- d$v - 105; d <- d[-(21:22), ]
  expect_equal(serie_auto(d, "d", "v", sortie = T0, source = "x")$valeurs$manquantes, 2); expect_error(serie_auto(d[1:8, ], "d", "v", sortie = T0), "trop courte"); expect_error(serie_auto(transform(d, v = 3), "d", "v", sortie = T0), "constante"); expect_error(serie_auto(d, "d", "v", log = TRUE, sortie = T0), "log") })
test_that("rapport", { r <- serie_auto(serie("year", 25, 1), "d", "v", titre = "A & <B>", sortie = T0, source = "x"); f <- rapport_auto(r, titre = "T", introduction = "Intro", conclusion = "Fin", sortie = T0)
  expect_true(all(file.exists(f))); expect_true(any(grepl("A &amp; &lt;B&gt;", readLines(f[2], encoding = "UTF-8"), fixed = TRUE))); expect_error(rapport_auto(r, formats = "pdf", sortie = T0), "inconnu") })
test_that("Afrique : codes ISO et noms", { r <- carte_auto(data.frame(p = c("BEN", "Togo", "Ivory Coast", "Congo, Dem. Rep.", "Égypte", "Atlantide"), v = 0:5), "p", "v", fond = "afrique_pays", sortie = T0, source = "essai", spatial = FALSE)
  expect_equal(r$valeurs$n, 5); expect_equal(r$valeurs$inconnus$nom, "Atlantide") })
test_that("creer_projet", { p <- creer_projet(tempfile("projet"), "mobile_money_afrique"); L <- lancer_config(p)
  expect_equal(L$resultats[[1]]$valeurs$n, 37); expect_equal(nrow(L$resultats[[1]]$valeurs$inconnus), 0); expect_true(all(file.exists(L$rapports)))
  d <- tempfile("modele"); expect_true(file.exists(creer_projet(d))); expect_error(creer_projet(d), "pr\u00e9sent") })
test_that("foyers locaux", { g <- sf::st_transform(sf::st_read(fond, quiet = TRUE), 32631); y <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(g)))[, 2])
  t <- carte_auto(data.frame(c = g$nom, v = (y - min(y)) / 1e4), "c", "v", sortie = T0, source = "essai")$table
  expect_true(all(t$lisa_p >= 1e-4 & t$lisa_p <= .5001)); expect_match(t$lisa[1], "^Haut-Haut"); expect_match(t$lisa[nrow(t)], "^Bas-Bas") })
test_that("fond par pays, sans Internet", { for (a in list(c("S\u00e9n\u00e9gal", "SEN"), c("ivory coast", "CIV"))) expect_equal(cartoserie:::code_pays(a[1]), a[2]); expect_null(cartoserie:::code_pays("Narnia"))
  s <- tempfile("pays"); d <- file.path(s, "fonds"); dir.create(d, recursive = TRUE); x <- lapply(0:4, function(i) sf::st_polygon(list(cbind(c(i, i + 1, i + 1, i, i), c(0, 0, 1, 1, 0)))))
  sf::st_write(sf::st_sf(shapeName = c("Nord", "Sud", "Centre", "Bassa", "Bassa"), geometry = sf::st_sfc(x, crs = 4326)), file.path(d, "TGO_ADM2.geojson"), quiet = TRUE)
  writeLines('{"pays":"TGO","niveau":2,"annee":"2020","source":"S","licence":"L"}', file.path(d, "TGO_ADM2.json"))
  r <- carte_auto(data.frame(c = c("Nord", "Sud", "Centre", "Bassa"), v = 1:4), "c", "v", fond = "Togo", niveau = 2, sortie = s, source = "essai")
  expect_equal(r$valeurs$n, 3); expect_equal(nrow(r$valeurs$inconnus), 0); expect_true(any(grepl("plusieurs unit", r$alertes)))
  expect_error(telecharger_fond("Narnia"), "Pays inconnu"); expect_error(carte_auto(data.frame(c = "a", v = 1), "c", "v", fond = "Narnia", sortie = s), "introuvable") })

test_that("afficher", {
  vus <- character(); local_mocked_bindings(ouvrir_fichier = function(f) vus <<- c(vus, basename(f)))
  f0 <- tempfile(fileext = ".pdf"); grDevices::pdf(f0); on.exit({ grDevices::dev.off(); unlink(f0) })
  p <- creer_projet(tempfile("projet"), "mobile_money_afrique"); r <- suppressMessages(lancer_config(p, ouvrir = FALSE)); expect_length(vus, 0)
  r <- suppressMessages(lancer_config(p, ouvrir = TRUE)); expect_equal(vus, "rapport_mobile_money.docx")
  afficher(r, dossier = TRUE); expect_equal(vus[3], "sorties"); plot(r$resultats[[1]]); expect_length(vus, 3)
  expect_output(print(r), "afficher\\(r\\)"); expect_output(print(r$resultats[[1]]), "Fichiers dans"); expect_error(afficher(p), "lancer_config")
  f <- r$rapports[1]; expect_equal(cartoserie:::chemin_libre(f), f); expect_gt(file.size(f), 1000)
})

test_that("m\u00e9ridien 180", {
  bo <- function(a, b, c, d) sf::st_polygon(list(cbind(c(a, c, c, a, a), c(b, b, d, d, b))))
  g <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(bo(177, -19, 180, -16), bo(-180, -19, -178, -16), crs = 4326)); p <- cartoserie:::projeter(g, "auto"); b <- sf::st_bbox(p$g)
  expect_match(p$nom, "zone 60S"); expect_lt(b[[3]] - b[[1]], 7e5)
  g <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(bo(27, 45, 180, 75), bo(-180, 62, -170, 70), crs = 4326)); expect_match(cartoserie:::projeter(g, "auto")$nom, "108,5")
})
