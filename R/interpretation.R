# Textes de lecture d'« Anatomie d'une série ». Chaque fonction renvoie un vecteur de
# phrases. Elles décrivent et nuancent; elles ne remplacent pas le regard de l'étudiant.

niveau_force <- function(x) {
  if (!is.finite(x)) return("—")
  if (x < 0.3) "faible" else if (x < 0.6) "modérée" else "forte"
}

# Comparer la grille d'observation de l'étudiant à la lecture experte
comparer_observation <- function(coches, verite, explications) {
  lapply(names(caracteristiques), function(k) {
    vu <- k %in% coches
    v <- verite[[k]]
    expl <- if (!is.na(explications[k]) && !is.null(explications[k])) unname(explications[k]) else NULL
    statut <- if (is.na(v)) "discutable" else if (vu == v) "juste" else if (vu) "en_trop" else "manque"
    titre <- switch(statut,
      juste = if (v) "Bien vu" else "Bien vu : absent",
      en_trop = "Pas vraiment",
      manque = "À revoir : présent",
      discutable = "Discutable"
    )
    texte <- expl %||% switch(statut,
      juste = if (v) "Présent dans cette série." else "Absent de cette série.",
      en_trop = "Cette caractéristique n'est pas présente dans cette série.",
      manque = "Cette caractéristique est présente : regardez à nouveau la trajectoire.",
      discutable = "Les deux réponses se défendent."
    )
    list(cle = k, libelle = caracteristiques[[k]], statut = statut, titre = titre, texte = texte)
  })
}

lecture_decomposition <- function(dec, y, fo, construite = NULL) {
  f <- frequency(y)
  out <- sprintf("Méthode : %s. La série est %s.", dec$methode, nom_frequence(f))
  if (f < 2) {
    return(c(out,
      "Une série annuelle ne peut pas avoir de saisonnalité au sens strict : on sépare seulement une tendance lissée et un résidu.",
      sprintf("Force de la tendance : %s (%s).", fr(fo["tendance"]), niveau_force(fo["tendance"]))))
  }
  out <- c(out, sprintf("Force de la tendance : %s (%s). Force de la saisonnalité : %s (%s). Ces mesures vont de 0 (absente) à 1 (elle explique toute la variation hors résidu); elles sont calculées par STL.",
                        fr(fo["tendance"]), niveau_force(fo["tendance"]), fr(fo["saison"]), niveau_force(fo["saison"])))
  if (grepl("^Classique", dec$methode)) {
    out <- c(out, sprintf("La décomposition classique estime la tendance par une moyenne mobile sur une année : elle n'existe pas pour les %d premières et les %d dernières observations. Le motif saisonnier est le même chaque année.", f %/% 2, f %/% 2))
    if (dec$type == "multiplicatif") out <- c(out, "En mode multiplicatif, la saison et le résidu sont des facteurs autour de 1 : 1,10 signifie 10 % au-dessus de la tendance.")
  } else if (grepl("^STL", dec$methode)) {
    out <- c(out, if (grepl("périodique", dec$methode)) {
      "Fenêtre saisonnière périodique : le motif saisonnier est imposé identique chaque année. Choisissez une fenêtre numérique (7, 13…) pour le laisser évoluer lentement."
    } else {
      "Fenêtre saisonnière numérique : le motif saisonnier peut évoluer d'une année à l'autre; plus la fenêtre est petite, plus il change vite."
    })
  } else if (grepl("^X-13", dec$methode)) {
    out <- c(out, "X-13-ARIMA-SEATS est la méthode officielle de nombreux instituts statistiques. Elle choisit elle-même un modèle et, au besoin, une transformation logarithmique.")
  }
  if (!is.null(construite)) {
    ok <- stats::complete.cases(dec$saison, construite$saison)
    if (sum(ok) > 5 && stats::sd(construite$saison) > 0 && dec$type == "additif") {
      out <- c(out, sprintf("Série construite : la saison estimée et la vraie saison sont corrélées à %s (tirets sur le graphique).",
                            fr(stats::cor(dec$saison[ok], construite$saison[ok]), 3)))
    }
  }
  out
}

lecture_saison <- function(ind, unite) {
  if (is.null(ind) || !nrow(ind)) return(NULL)
  haut <- ind$periode[which.max(ind$indice)]
  bas <- ind$periode[which.min(ind$indice)]
  c(
    sprintf("La période la plus haute est %s (%s %s au-dessus de la tendance, en moyenne); la plus basse est %s (%s %s).",
            haut, fr(max(ind$indice), 2), unite, bas, fr(min(ind$indice), 2), unite),
    sprintf("Écart entre ces deux périodes : %s %s. Les indices s'additionnent à environ 0 sur une année : la saisonnalité redistribue le niveau à l'intérieur de l'année sans le changer.",
            fr(max(ind$indice) - min(ind$indice), 2), unite)
  )
}

lecture_amplitude <- function(a, lambda) {
  if (is.null(a)) {
    return("Ce diagnostic demande une série saisonnière d'au moins quatre années complètes.")
  }
  if (!a$positif) return("Le diagnostic exige des valeurs positives.")
  base <- sprintf("Chaque point est une année : en abscisse le niveau moyen, en ordonnée l'amplitude des écarts à la tendance (échelles logarithmiques). Pente de la droite : %s.", fr(a$pente, 2))
  if (a$ratio_niveau < 1.5) {
    return(c(base, sprintf("Le niveau ne varie que d'un facteur %s sur la période : trop peu pour trancher. Modèles additif et multiplicatif donnent ici des décompositions très proches.", fr(a$ratio_niveau, 2))))
  }
  verdict <- if (a$pente < 0.3) {
    "Pente proche de 0 : l'amplitude ne dépend pas du niveau. Une décomposition additive convient, sans transformation."
  } else if (a$pente < 0.7) {
    "Pente intermédiaire : l'amplitude grandit moins vite que le niveau. Une transformation douce (racine carrée, Box-Cox avec λ ≈ 0,5) peut suffire."
  } else {
    "Pente proche de 1 ou plus : l'amplitude grandit proportionnellement au niveau. La saisonnalité est multiplicative : prenez le logarithme (ou une décomposition multiplicative)."
  }
  c(base, sprintf("Le niveau varie d'un facteur %s : le diagnostic est interprétable.", fr(a$ratio_niveau, 2)), verdict,
    if (is.finite(lambda)) sprintf("Pour comparaison, la méthode de Guerrero propose λ = %s pour Box-Cox (λ = 1 : aucune transformation; λ = 0 : logarithme).", fr(lambda, 2)))
}

lecture_anomalies <- function(tab, transformation) {
  n <- nrow(tab)
  c(
    "Méthode : on décompose la série (STL robuste, ou lissage pour une série annuelle), puis on signale les résidus situés à plus de 3 écarts interquartiles au-delà des quartiles.",
    if (n == 0) "Aucune valeur n'est signalée." else sprintf("%d valeur%s signalée%s. Chacune doit être vérifiée : erreur de saisie, événement réel (grève, catastrophe, changement de définition) ?", n, if (n > 1) "s" else "", if (n > 1) "s" else ""),
    if (n > 5 && transformation == "aucune") "Beaucoup de valeurs signalées sur l'échelle d'origine : si la saisonnalité grandit avec le niveau, les résidus de la fin de série sont gonflés. Essayez le logarithme dans la barre latérale." else NULL,
    "On ne retire jamais une valeur seulement parce qu'un algorithme la signale; la colonne « Remplacement » montre seulement ce qu'une interpolation proposerait."
  )
}

lecture_ruptures <- function(r) {
  k <- length(r$index)
  c(
    sprintf("Recherche automatique sur la série %s, modèle « %s » par segment, nombre de ruptures choisi par le critère BIC, segments d'au moins %s %% de la série.",
            if (r$desaisonnalisee) "désaisonnalisée" else "", if (r$modele == "pente") "niveau et pente" else "niveau seulement", fr(100 * r$h, 0)),
    if (k == 0) "Aucune rupture retenue." else sprintf("%d rupture%s retenue%s; nouveau régime à partir de : %s.", k, if (k > 1) "s" else "", if (k > 1) "s" else "", paste(r$debut_regime, collapse = ", ")),
    "Attention : la recherche suppose des écarts indépendants. Si la série erre (écarts autocorrélés, comme pour le CO₂ ou le lac Huron), elle trouve souvent des « ruptures » qui n'en sont pas. Une rupture est crédible si elle correspond à un événement connu et si on peut la nommer.",
    if (r$modele == "niveau") "Avec le modèle « niveau seulement », une simple tendance est découpée en marches d'escalier : réservez-le aux séries sans tendance."
  )
}

lecture_chow <- function(ch, date) {
  c(
    sprintf("Test de Chow à la date fixée (%s) : F = %s, valeur p %s.", date, fr(ch$stat, 2), pval(ch$p)),
    if (ch$p < 0.05) "Les deux segments diffèrent significativement au seuil de 5 %." else "Pas de différence significative entre les deux segments au seuil de 5 %.",
    "Ce test est valide pour une date choisie AVANT de regarder les données (une loi, un événement). Choisir la date qui maximise F, puis la tester, rend la valeur p trompeuse. Il suppose lui aussi des écarts indépendants : essayez une date quelconque sur une série qui erre."
  )
}

lecture_residu <- function(ar) {
  c(
    sprintf("Autocorrélation du résidu au retard 1 : %s. Test de Ljung-Box jusqu'au retard %d : valeur p %s.", fr(ar$acf1, 2), ar$lag, pval(ar$p)),
    if (ar$p < 0.05) {
      "Le résidu n'est pas un bruit blanc : il reste une dépendance dans le temps que la décomposition ne décrit pas. Ce n'est pas un échec : c'est précisément ce que modélisent les processus aléatoires (AR, MA, ARIMA)."
    } else {
      "Le résidu est compatible avec un bruit blanc : tendance et saisonnalité semblent avoir capté toute la structure. Cela ne prouve pas l'absence de dépendance, surtout pour une série courte."
    },
    "Pour comprendre ces dépendances, poursuivez avec l'application « Processus aléatoires »."
  )
}
