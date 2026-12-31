# Missions (prédire, puis observer) et défi « série mystère ».

missions <- list(
  m1 = list(
    titre = "1. Une série annuelle peut-elle être saisonnière ?",
    contexte = "Le débit du Nil a été mesuré une fois par an, de 1871 à 1970.",
    question = "Peut-on y observer une saisonnalité (crue d'été, étiage d'hiver) ?",
    choix = c("Oui, si on regarde bien", "Non : une valeur par an ne montre rien de ce qui se passe à l'intérieur de l'année", "Oui, tous les dix ans"),
    bonne = 2L,
    explication = "La saisonnalité est un motif à l'intérieur de l'année; avec une seule mesure par an, elle est invisible, même si la crue du Nil est bien réelle. La fréquence d'observation détermine ce que l'on peut voir. Le Nil montre en revanche une rupture nette vers 1898.",
    cible = list(source = "catalogue", serie = "nil", onglet = "observer")
  ),
  m2 = list(
    titre = "2. Saison ou cycle ?",
    contexte = "Les captures de lynx au Canada montent puis s'effondrent régulièrement.",
    question = "Ces pics réguliers sont-ils une saisonnalité ?",
    choix = c("Oui, car ils reviennent régulièrement", "Non : ce sont des cycles de plusieurs années, dont la durée n'est pas fixée par le calendrier", "On ne peut pas le savoir"),
    bonne = 2L,
    explication = "Les pics reviennent environ tous les 10 ans, une durée qui varie d'un cycle à l'autre et qui n'est liée à aucun calendrier (c'est un cycle proie-prédateur). Une saisonnalité a une période fixe : 12 mois, 4 trimestres, 7 jours. La distinction compte : on ne « désaisonnalise » pas un cycle.",
    cible = list(source = "catalogue", serie = "lynx", onglet = "observer")
  ),
  m3 = list(
    titre = "3. Pourquoi les pics grandissent-ils ?",
    contexte = "Passagers aériens, 1949-1960 : le pic de l'été devient chaque année plus haut.",
    question = "Si le trafic double, comment change l'écart entre l'été et l'hiver ?",
    choix = c("Il reste le même", "Il double aussi", "Il diminue"),
    bonne = 2L,
    explication = "L'écart saisonnier est proportionnel au niveau : saisonnalité multiplicative. Dans l'onglet « Stabiliser la variance », la pente amplitude-niveau est proche de 1. Choisissez ensuite le logarithme dans la barre latérale : l'amplitude devient à peu près constante et une décomposition additive convient.",
    cible = list(source = "catalogue", serie = "passagers", onglet = "variance")
  ),
  m4 = list(
    titre = "4. Additif ou multiplicatif : construisez-le",
    contexte = "Dans l'onglet Construire, choisissez une tendance exponentielle, puis passez de la saisonnalité additive à multiplicative.",
    question = "Avec une saisonnalité additive d'amplitude 10, que devient l'écart saisonnier quand le niveau passe de 100 à 300 ?",
    choix = c("Il reste d'environ 10 de part et d'autre de la tendance", "Il triple", "Il disparaît"),
    bonne = 1L,
    explication = "En mode additif, la saison s'ajoute à la tendance avec une amplitude fixe, quel que soit le niveau. En mode multiplicatif, l'amplitude est un pourcentage du niveau : elle triple quand le niveau triple. Comparez les deux graphiques de composantes.",
    cible = list(source = "construite", params = list(tendance = "exponentielle", pente = 11, saison_amp = 10, mode = "additif", bruit_sigma = 1.5), onglet = "construire")
  ),
  m5 = list(
    titre = "5. La ceinture de sécurité",
    contexte = "Au Royaume-Uni, la ceinture devient obligatoire à l'avant le 31 janvier 1983. Série : conducteurs tués ou gravement blessés, échelle logarithmique.",
    question = "La recherche automatique de ruptures devrait-elle trouver février 1983 ?",
    choix = c("Oui, parmi les ruptures retenues", "Non, l'effet est trop faible", "Elle ne trouvera aucune rupture"),
    bonne = 1L,
    explication = "La recherche retient février 1983, mais aussi deux ruptures dans les années 1970, dont l'une coïncide avec le choc pétrolier de 1973. Seule la date de 1983 était connue d'avance : c'est elle qu'on peut tester rigoureusement avec le test de Chow (case « Tester une date précise »).",
    cible = list(source = "catalogue", serie = "routes", transformation = "log", onglet = "ruptures")
  ),
  m6 = list(
    titre = "6. Des ruptures qui n'existent pas",
    contexte = "Série construite sans aucune rupture : une tendance, une saison et un bruit autocorrélé (φ = 0,8), comme une série qui « erre ».",
    question = "Que trouve la recherche automatique de ruptures ?",
    choix = c("Aucune rupture, puisqu'il n'y en a pas", "Souvent une ou plusieurs ruptures, qui n'existent pas", "Une rupture à chaque année"),
    bonne = 2L,
    explication = "La recherche suppose des écarts indépendants. Avec un bruit autocorrélé, les longues excursions au-dessus ou au-dessous de la tendance ressemblent à des changements de régime. Changez la graine : les « ruptures » changent de place. Remettez φ à 0 : elles disparaissent en général.",
    cible = list(source = "construite", params = list(tendance = "lineaire", pente = 3, saison_amp = 8, bruit_sigma = 3, bruit_phi = 0.8, graine = 31), onglet = "ruptures")
  ),
  m7 = list(
    titre = "7. Le résidu est-il du hasard ?",
    contexte = "CO₂ à Mauna Loa : la décomposition STL capte presque toute la variation (forces de tendance et de saisonnalité proches de 1).",
    question = "Le résidu qui reste est-il un bruit blanc ?",
    choix = c("Oui, il ne reste que du hasard", "Non, il garde une dépendance d'un mois à l'autre", "Il n'y a pas de résidu"),
    bonne = 2L,
    explication = "Même minuscule, le résidu reste autocorrélé (environ 0,4 au retard 1) et le test de Ljung-Box rejette nettement le bruit blanc. Décomposer ne suffit pas toujours : cette dépendance est le sujet de l'application « Processus aléatoires ».",
    cible = list(source = "catalogue", serie = "co2", onglet = "residu")
  ),
  m8 = list(
    titre = "8. Valeurs aberrantes et échelle",
    contexte = "Consommation de gaz au Royaume-Uni : la saisonnalité grandit fortement avec le niveau.",
    question = "Sur l'échelle d'origine, la recherche de valeurs aberrantes en trouvera-t-elle beaucoup ?",
    choix = c("Aucune", "Beaucoup, surtout en fin de série", "Une seule"),
    bonne = 2L,
    explication = "Sur l'échelle d'origine, une vingtaine de trimestres récents sont signalés : la décomposition additive sous-estime l'amplitude saisonnière de la fin de série, et ses résidus gonflent. Passez au logarithme : il n'en reste que quelques-uns. Une « anomalie » dépend toujours du modèle qui définit le normal.",
    cible = list(source = "catalogue", serie = "gaz", onglet = "anomalies")
  )
)

# ---------------------------------------------------------------------------
# Défi : une série construite au hasard, dont l'étudiant identifie les composantes
# ---------------------------------------------------------------------------
generer_mystere <- function(graine) {
  set.seed(graine)
  a_tend <- stats::runif(1) < 0.7
  a_saison <- stats::runif(1) < 0.7
  a_mult <- a_tend && a_saison && stats::runif(1) < 0.5
  a_cycle <- stats::runif(1) < 0.3
  a_rupt <- stats::runif(1) < 0.35
  a_ab <- stats::runif(1) < 0.35
  p <- list(
    annees = 12, f = 12, niveau = 100, graine = graine,
    tendance = if (!a_tend) "aucune" else if (a_mult) "exponentielle" else sample(c("lineaire", "quadratique"), 1),
    pente = if (a_mult) round(stats::runif(1, 9, 13), 1) else sample(c(-1, 1), 1) * round(stats::runif(1, 2.5, 5), 1),
    courbure = round(stats::runif(1, 0.2, 0.5), 2),
    saison_forme = sample(c("sinus", "pic", "deux"), 1),
    saison_amp = if (a_saison) (if (a_mult) round(stats::runif(1, 15, 25)) else round(stats::runif(1, 8, 14))) else 0,
    mode = if (a_mult) "multiplicatif" else "additif",
    cycle_periode = round(stats::runif(1, 3, 5), 1), cycle_amp = if (a_cycle) (if (a_mult) 12 else 10) else 0,
    rupture = if (a_rupt) "niveau" else "aucune", rupture_position = round(stats::runif(1, 4, 8)),
    rupture_taille = sample(c(-1, 1), 1) * 25,
    bruit_sigma = if (a_mult) 2 else 2.5, bruit_phi = 0,
    n_aberrantes = if (a_ab) sample(2:3, 1) else 0, taille_aberrantes = 7
  )
  verite <- c(tendance = a_tend, saison = a_saison, amplitude = a_mult, cycle = a_cycle, rupture = a_rupt, aberrante = a_ab)
  list(params = p, verite = verite)
}

explications_mystere <- function(m) {
  p <- m$params
  c(
    tendance = if (m$verite[["tendance"]]) sprintf("Tendance %s.", switch(p$tendance, lineaire = "linéaire", quadratique = "quadratique (courbée)", exponentielle = "exponentielle")) else "Aucune tendance : le niveau de base est constant.",
    saison = if (m$verite[["saison"]]) sprintf("Saisonnalité de forme « %s ».", switch(p$saison_forme, sinus = "sinusoïdale", pic = "pic de fin d'année", deux = "deux pics par an")) else "Aucune saisonnalité.",
    amplitude = if (m$verite[["amplitude"]]) "Saisonnalité multiplicative : son amplitude est un pourcentage du niveau." else "L'amplitude des variations ne dépend pas du niveau.",
    cycle = if (m$verite[["cycle"]]) sprintf("Cycle d'environ %s ans.", fr(p$cycle_periode, 1)) else "Aucun cycle pluriannuel.",
    rupture = if (m$verite[["rupture"]]) sprintf("Saut de niveau de %s au début de l'année %d.", fr(p$rupture_taille, 0), (p$debut %||% 2010) + p$rupture_position) else "Aucune rupture.",
    aberrante = if (m$verite[["aberrante"]]) sprintf("%d valeurs isolées anormales.", p$n_aberrantes) else "Aucune valeur aberrante ajoutée."
  )
}
