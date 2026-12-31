# Moteur de calcul d'« Anatomie d'une série ».
# Fonctions sans dépendance à Shiny : construction d'une série par composantes,
# décompositions, forces de tendance et de saisonnalité, stabilisation de la variance,
# anomalies et ruptures. Paquets : stats, forecast, strucchange; seasonal (X-13) si présent.

if (!exists("%||%", envir = baseenv(), inherits = FALSE)) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

# ---------------------------------------------------------------------------
# Mise en forme (virgule décimale, vrai signe moins)
# ---------------------------------------------------------------------------
fr <- function(x, d = 2) {
  x <- as.numeric(x)
  out <- formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " ")
  out <- ifelse(grepl("^-[0,. ]*$", out), sub("^-", "", out), out) # pas de « −0,00 »
  out <- sub("^-", "\u2212", out)
  out[!is.finite(x)] <- "—"
  out
}
frc <- function(x) sub(",?0+$", "", fr(x, 2))
pval <- function(p) if (!is.finite(p)) "—" else if (p < 0.001) "< 0,001" else fr(p, 3)

noms_periodes <- function(f) {
  if (f == 12) c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")
  else if (f == 4) paste0("T", 1:4)
  else paste("Période", seq_len(f))
}
# Date lisible à partir du temps décimal d'un objet ts
date_ts <- function(t, f) {
  annee <- floor(t + 1e-8)
  k <- round((t - annee) * f) + 1L
  if (f == 1) as.character(annee) else paste(noms_periodes(f)[k], annee)
}
nom_frequence <- function(f) switch(as.character(f), "1" = "annuelle", "4" = "trimestrielle", "12" = "mensuelle",
                                    "52" = "hebdomadaire", "7" = "quotidienne (cycle hebdomadaire)", paste("de période", f))

# ---------------------------------------------------------------------------
# Construire une série par composantes
# ---------------------------------------------------------------------------
param_defaut <- list(
  annees = 10, f = 12, debut = 2010, niveau = 100,
  tendance = "lineaire", pente = 3, courbure = 0,
  rupture = "aucune", rupture_position = 6, rupture_taille = -15,
  saison_forme = "sinus", saison_amp = 10, mode = "additif",
  cycle_periode = 4, cycle_amp = 0,
  bruit_sigma = 2, bruit_phi = 0,
  n_aberrantes = 0, taille_aberrantes = 5,
  graine = 2026
)

profil_saisonnier <- function(forme, f) {
  k <- seq_len(f)
  v <- switch(forme,
    sinus = sin(2 * pi * (k - 1) / f),
    pic = exp(-((k - f)^2) / (2 * max(1, f / 8)^2)),
    deux = cos(4 * pi * (k - 1) / f),
    rep(0, f)
  )
  v <- v - mean(v)
  if (max(abs(v)) > 0) v / max(abs(v)) else v
}

construire_serie <- function(p) {
  p <- utils::modifyList(param_defaut, p)
  f <- as.integer(p$f)
  n <- as.integer(round(p$annees * f))
  tt <- (seq_len(n) - 1) / f
  set.seed(p$graine)
  # Tendance
  tend <- switch(p$tendance,
    aucune = rep(p$niveau, n),
    lineaire = p$niveau + p$pente * tt,
    quadratique = p$niveau + p$pente * tt + p$courbure * tt^2,
    exponentielle = p$niveau * exp(p$pente / 100 * tt)
  )
  if (p$rupture == "niveau") tend <- tend + p$rupture_taille * (tt >= p$rupture_position)
  if (p$rupture == "pente") tend <- tend + p$rupture_taille * pmax(0, tt - p$rupture_position)
  # Saisonnalité et cycle
  prof <- if (f > 1) profil_saisonnier(p$saison_forme, f) else 0
  sais <- rep(prof, length.out = n) * p$saison_amp
  cyc <- if (p$cycle_amp != 0) p$cycle_amp * sin(2 * pi * tt / p$cycle_periode) else rep(0, n)
  # Bruit, éventuellement autocorrélé (AR(1))
  e <- stats::rnorm(n + 100L, sd = p$bruit_sigma)
  if (p$bruit_phi != 0) e <- as.numeric(stats::filter(e, p$bruit_phi, method = "recursive"))
  bruit <- e[100L + seq_len(n)]
  if (p$mode == "multiplicatif") {
    # Amplitudes de la saison, du cycle et du bruit en pourcentage du niveau de tendance
    y <- tend * (1 + sais / 100) * (1 + cyc / 100) * (1 + bruit / 100)
    comp_s <- tend * (sais / 100)
    comp_c <- tend * (1 + sais / 100) * (cyc / 100)
    comp_e <- y - tend - comp_s - comp_c
  } else {
    y <- tend + sais + cyc + bruit
    comp_s <- sais; comp_c <- cyc; comp_e <- bruit
  }
  # Valeurs aberrantes : sauts isolés de taille fixée en écarts-types du bruit
  ab <- integer(0)
  if (p$n_aberrantes > 0) {
    ab <- sort(sample(seq.int(3L, n - 2L), min(p$n_aberrantes, n - 4L)))
    echelle <- max(stats::sd(comp_e), 1e-6)
    saut <- sample(c(-1, 1), length(ab), replace = TRUE) * p$taille_aberrantes * echelle
    y[ab] <- y[ab] + saut
    comp_e[ab] <- comp_e[ab] + saut
  }
  debut <- c(p$debut, 1)
  mk <- function(v) stats::ts(v, start = debut, frequency = f)
  list(
    y = mk(y), tendance = mk(tend), saison = mk(comp_s), cycle = mk(comp_c), irregulier = mk(comp_e),
    aberrantes = ab, mode = p$mode, params = p
  )
}

# ---------------------------------------------------------------------------
# Transformations
# ---------------------------------------------------------------------------
lambda_guerrero <- function(y) {
  if (any(y <= 0, na.rm = TRUE) || frequency(y) < 2) return(NA_real_)
  suppressWarnings(forecast::BoxCox.lambda(y, method = "guerrero"))
}
transformer <- function(y, type = "aucune") {
  if (type == "log") {
    if (any(y <= 0, na.rm = TRUE)) stop("Le logarithme exige des valeurs strictement positives.", call. = FALSE)
    return(log(y))
  }
  if (type == "boxcox") {
    if (any(y <= 0, na.rm = TRUE)) stop("La transformation de Box-Cox exige ici des valeurs strictement positives.", call. = FALSE)
    lam <- lambda_guerrero(y)
    if (!is.finite(lam)) lam <- forecast::BoxCox.lambda(y)
    out <- forecast::BoxCox(y, lam)
    attr(out, "lambda") <- lam
    return(out)
  }
  y
}

# Amplitude saisonnière en fonction du niveau, année par année.
# On mesure l'écart-type des écarts à une moyenne mobile centrée (et non de la série
# brute), sinon la tendance à l'intérieur de l'année gonfle l'écart-type.
amplitude_niveau <- function(y) {
  f <- frequency(y)
  if (f < 2) return(NULL)
  w <- if (f %% 2 == 0) c(0.5, rep(1, f - 1), 0.5) / f else rep(1, f) / f
  tr <- stats::filter(y, w, sides = 2)
  d <- y - tr
  g <- floor(time(y) + 1e-8)
  cnt <- tapply(!is.na(d), g, sum)
  annees <- as.numeric(names(cnt)[cnt == f])
  if (length(annees) < 4L) return(NULL)
  sel <- g %in% annees
  tab <- data.frame(
    annee = annees,
    niveau = as.numeric(tapply(y[sel], g[sel], mean)),
    amplitude = as.numeric(tapply(d[sel], g[sel], stats::sd))
  )
  ok <- all(tab$niveau > 0) && all(tab$amplitude > 0)
  pente <- if (ok) unname(stats::coef(stats::lm(log(amplitude) ~ log(niveau), data = tab))[2]) else NA_real_
  list(tableau = tab, pente = pente, ratio_niveau = max(tab$niveau) / min(tab$niveau), positif = ok)
}

# ---------------------------------------------------------------------------
# Décompositions
# ---------------------------------------------------------------------------
x13_disponible <- local({
  etat <- NULL
  function() {
    if (is.null(etat)) {
      etat <<- requireNamespace("seasonal", quietly = TRUE) &&
        isTRUE(tryCatch({ seasonal::seas(datasets::AirPassengers); TRUE }, error = function(e) FALSE))
    }
    etat
  }
})

# Renvoie tendance, saison, résidu (même longueur que y; NA aux bords pour la méthode classique)
decomposer <- function(y, methode = "stl", type = "additif", s_window = "periodic", robuste = TRUE) {
  f <- frequency(y)
  tps <- as.numeric(time(y))
  if (f < 2) {
    lo <- stats::loess(as.numeric(y) ~ tps, span = 0.3)
    tend <- stats::ts(stats::fitted(lo), start = start(y), frequency = f)
    return(list(tendance = tend, saison = y * 0, residu = y - tend, methode = "Lissage loess (série annuelle)", type = "additif"))
  }
  if (methode == "classique") {
    d <- stats::decompose(y, type = if (type == "multiplicatif") "multiplicative" else "additive")
    return(list(tendance = d$trend, saison = d$seasonal, residu = d$random,
                methode = sprintf("Classique (%s)", type), type = type))
  }
  if (methode == "x13") {
    if (!x13_disponible()) stop("X-13-ARIMA-SEATS n'est pas disponible sur ce serveur.", call. = FALSE)
    m <- seasonal::seas(y)
    sa <- seasonal::final(m)
    tend <- seasonal::trend(m)
    return(list(tendance = tend, saison = y - sa, residu = sa - tend,
                methode = "X-13-ARIMA-SEATS (composantes exprimées en écarts additifs)", type = "additif"))
  }
  sw <- if (identical(s_window, "periodic")) "periodic" else as.integer(s_window)
  s <- stats::stl(y, s.window = sw, robust = robuste)$time.series
  list(tendance = s[, "trend"], saison = s[, "seasonal"], residu = s[, "remainder"],
       methode = sprintf("STL (fenêtre saisonnière %s%s)", if (identical(sw, "periodic")) "périodique" else sw,
                         if (robuste) ", robuste" else ""), type = "additif")
}

# Forces de tendance et de saisonnalité (Wang, Smith et Hyndman, 2006), entre 0 et 1,
# calculées sur une décomposition STL de la série étudiée.
forces <- function(y) {
  f <- frequency(y)
  if (f < 2) {
    d <- decomposer(y)
    r <- d$residu; tr <- d$tendance
    return(c(tendance = max(0, 1 - stats::var(r) / stats::var(tr + r)), saison = NA_real_))
  }
  s <- stats::stl(y, s.window = "periodic", robust = TRUE)$time.series
  r <- s[, "remainder"]
  c(tendance = max(0, 1 - stats::var(r) / stats::var(s[, "trend"] + r)),
    saison = max(0, 1 - stats::var(r) / stats::var(s[, "seasonal"] + r)))
}

indices_saisonniers <- function(dec, f) {
  v <- tapply(as.numeric(dec$saison), as.integer(cycle(dec$saison)), mean, na.rm = TRUE)
  data.frame(periode = noms_periodes(f)[as.integer(names(v))], indice = as.numeric(v))
}

# ---------------------------------------------------------------------------
# Anomalies et ruptures
# ---------------------------------------------------------------------------
anomalies <- function(y) {
  o <- tryCatch(forecast::tsoutliers(y), error = function(e) list(index = integer(0), replacements = numeric(0)))
  if (!length(o$index)) return(data.frame(index = integer(0), date = character(0), valeur = numeric(0), remplacement = numeric(0)))
  data.frame(index = o$index, date = date_ts(as.numeric(time(y))[o$index], frequency(y)),
             valeur = as.numeric(y)[o$index], remplacement = as.numeric(o$replacements))
}

# Ruptures sur la série désaisonnalisée (STL). Deux modèles par segment :
#   « niveau » : moyenne constante;  « pente » : droite (niveau et pente peuvent changer).
# Le nombre de ruptures est choisi par le BIC; chaque segment couvre au moins h × n observations.
desaisonnaliser <- function(y) {
  f <- frequency(y)
  adj <- if (f >= 2) y - stats::stl(y, s.window = "periodic", robust = TRUE)$time.series[, "seasonal"] else y
  stats::ts(as.numeric(adj), start = start(y), frequency = f)
}
ruptures <- function(y, modele = "pente", h = 0.1) {
  f <- frequency(y)
  adj <- desaisonnaliser(y)
  tt <- seq_along(adj)
  v <- as.numeric(adj)
  bp <- if (modele == "pente") strucchange::breakpoints(v ~ tt, h = h) else strucchange::breakpoints(v ~ 1, h = h)
  idx <- bp$breakpoints
  if (length(idx) == 1L && is.na(idx)) idx <- integer(0)
  seg <- findInterval(tt, idx + 1L) + 1L
  ajuste <- numeric(length(v))
  for (k in unique(seg)) {
    i <- seg == k
    ajuste[i] <- if (modele == "pente" && sum(i) > 2L) stats::fitted(stats::lm(v[i] ~ tt[i])) else mean(v[i])
  }
  list(serie = adj, index = idx, modele = modele,
       debut_regime = if (length(idx)) date_ts(as.numeric(time(y))[idx + 1L], f) else character(0),
       ajuste = ajuste, desaisonnalisee = f >= 2, h = h)
}
# Test de Chow à une date fixée à l'avance (i = première observation du nouveau régime)
chow <- function(y, i, modele = "pente") {
  adj <- desaisonnaliser(y)
  v <- as.numeric(adj); tt <- seq_along(v)
  if (i < 4L || i > length(v) - 3L) stop("Choisissez une date qui laisse au moins trois observations de chaque côté.", call. = FALSE)
  t <- if (modele == "pente") strucchange::sctest(v ~ tt, type = "Chow", point = i - 1L) else strucchange::sctest(v ~ 1, type = "Chow", point = i - 1L)
  list(stat = unname(t$statistic), p = t$p.value)
}

# ---------------------------------------------------------------------------
# Le résidu est-il du hasard ?
# ---------------------------------------------------------------------------
analyse_residu <- function(r, f) {
  r <- as.numeric(stats::na.omit(r))
  k <- if (f >= 2) min(2L * f, floor(length(r) / 5)) else min(10L, floor(length(r) / 5))
  lb <- stats::Box.test(r, lag = k, type = "Ljung-Box")
  list(residu = r, lag = k, stat = unname(lb$statistic), p = lb$p.value,
       acf1 = stats::acf(r, 1, plot = FALSE)$acf[2])
}

# ---------------------------------------------------------------------------
# Import d'un fichier
# ---------------------------------------------------------------------------
lire_csv <- function(fichier, sep = ",", dec = ".") {
  tryCatch(
    utils::read.table(fichier, header = TRUE, sep = sep, dec = dec, quote = '"',
                      na.strings = c("", "NA", "NaN"), check.names = TRUE,
                      stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM"),
    error = function(e) stop("Lecture du CSV impossible. Vérifiez le séparateur et l'encodage.", call. = FALSE)
  )
}
serie_importee <- function(v, f, annee, periode) {
  if (!is.numeric(v)) stop("Choisissez une colonne numérique.", call. = FALSE)
  if (length(v) < 2L * max(f, 4L)) stop("La série est trop courte : il faut au moins deux années complètes (ou 8 valeurs pour une série annuelle).", call. = FALSE)
  y <- stats::ts(v, start = c(annee, periode), frequency = f)
  manquants <- sum(is.na(y))
  if (manquants > 0) y <- forecast::na.interp(y)
  attr(y, "manquants") <- manquants
  y
}
