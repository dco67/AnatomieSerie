# Catalogue des séries réelles (toutes fournies avec R, paquet datasets).
# Chaque série garde sa vraie fréquence : 1 = annuelle, 4 = trimestrielle, 12 = mensuelle.
# « verite » donne, pour la grille d'observation, ce qu'un analyste expérimenté y voit :
# TRUE (présent), FALSE (absent) ou NA (discutable : les deux réponses se défendent).

caracteristiques <- c(
  tendance = "Une tendance (hausse ou baisse durable)",
  saison = "Une saisonnalité (motif qui se répète chaque année)",
  amplitude = "Des variations qui grandissent avec le niveau",
  cycle = "Des oscillations de plusieurs années (cycles)",
  rupture = "Une rupture (changement brusque de niveau)",
  aberrante = "Des valeurs isolées anormales"
)

serie_annuelle_absente <- "Les données sont annuelles : un motif qui se répète à l'intérieur de l'année est impossible à observer."

catalogue <- list(
  passagers = list(
    court = "Passagers aériens",
    nom = "Passagers aériens (1949-1960)",
    y = datasets::AirPassengers, unite = "milliers de passagers",
    description = "Nombre mensuel de passagers des lignes aériennes internationales.",
    verite = c(tendance = TRUE, saison = TRUE, amplitude = TRUE, cycle = FALSE, rupture = FALSE, aberrante = FALSE),
    explications = c(
      tendance = "Le trafic croît sur toute la période, d'environ 100 à 600 milliers de passagers par mois.",
      saison = "Pic chaque été (juillet), creux en novembre.",
      amplitude = "L'écart entre le mois le plus haut et le plus bas passe d'environ 40 milliers en 1949 à plus de 200 milliers en 1960 : la saisonnalité est multiplicative. Un logarithme la rend à peu près constante."
    )
  ),
  co2 = list(
    court = "CO₂ à Mauna Loa",
    nom = "CO₂ atmosphérique à Mauna Loa (1959-1997)",
    y = datasets::co2, unite = "ppm",
    description = "Concentration mensuelle de dioxyde de carbone dans l'atmosphère, observatoire de Mauna Loa (Hawaï).",
    verite = c(tendance = TRUE, saison = TRUE, amplitude = NA, cycle = FALSE, rupture = FALSE, aberrante = FALSE),
    explications = c(
      tendance = "Hausse continue, de 313 à 367 ppm, qui s'accélère légèrement.",
      saison = "Maximum en mai, minimum en octobre : la végétation de l'hémisphère nord absorbe du CO₂ pendant la saison de croissance.",
      amplitude = "L'amplitude saisonnière augmente un peu au fil des décennies, mais le niveau ne varie que d'environ 15 % : les modèles additif et multiplicatif donnent ici presque la même décomposition."
    )
  ),
  nottingham = list(
    court = "Températures à Nottingham",
    nom = "Températures à Nottingham (1920-1939)",
    y = (datasets::nottem - 32) * 5 / 9, unite = "°C",
    description = "Température moyenne mensuelle de l'air au château de Nottingham (convertie des degrés Fahrenheit en degrés Celsius).",
    verite = c(tendance = FALSE, saison = TRUE, amplitude = FALSE, cycle = FALSE, rupture = FALSE, aberrante = FALSE),
    explications = c(
      tendance = "Aucune tendance sur 20 ans : les moyennes annuelles restent entre 8,5 et 10,4 °C.",
      saison = "Froid en hiver (minimum en février), chaud en juillet : le motif saisonnier domine tout le reste."
    )
  ),
  routes = list(
    court = "Accidents de la route (R.-U.)",
    nom = "Tués et blessés graves sur les routes britanniques (1969-1984)",
    y = datasets::UKDriverDeaths, unite = "conducteurs",
    description = "Nombre mensuel de conducteurs tués ou gravement blessés au Royaume-Uni.",
    verite = c(tendance = NA, saison = TRUE, amplitude = FALSE, cycle = FALSE, rupture = TRUE, aberrante = FALSE),
    explications = c(
      tendance = "Légère baisse au cours des années 1970 (environ 12 % entre le début et la fin de la décennie) : visible, mais peu marquée.",
      saison = "Pic chaque mois de décembre, creux au printemps (avril).",
      rupture = "Baisse brusque début 1983 : le port de la ceinture de sécurité devient obligatoire pour les occupants des sièges avant le 31 janvier 1983. La moyenne passe d'environ 1 620 en 1982 à 1 320 ensuite."
    )
  ),
  nil = list(
    court = "Débit du Nil",
    nom = "Débit annuel du Nil (1871-1970)",
    y = datasets::Nile, unite = "10⁸ m³",
    description = "Débit annuel du Nil à Assouan.",
    verite = c(tendance = FALSE, saison = FALSE, amplitude = FALSE, cycle = FALSE, rupture = TRUE, aberrante = NA),
    explications = c(
      tendance = "Pas de hausse ou de baisse progressive : la série change de niveau d'un coup, puis reste stable.",
      saison = serie_annuelle_absente,
      rupture = "Le débit moyen passe d'environ 1 100 à 850 vers 1898, changement souvent attribué au premier barrage d'Assouan, commencé cette année-là.",
      aberrante = "1913 est une année exceptionnellement sèche (456) : une valeur extrême, mais réelle."
    )
  ),
  lynx = list(
    court = "Captures de lynx",
    nom = "Captures de lynx au Canada (1821-1934)",
    y = datasets::lynx, unite = "captures",
    description = "Nombre annuel de lynx capturés dans le district de la rivière Mackenzie.",
    verite = c(tendance = FALSE, saison = FALSE, amplitude = NA, cycle = TRUE, rupture = FALSE, aberrante = FALSE),
    explications = c(
      saison = serie_annuelle_absente,
      amplitude = "La hauteur des pics varie beaucoup d'un cycle à l'autre.",
      cycle = "Les captures montent puis s'effondrent environ tous les 10 ans (cycle proie-prédateur avec le lièvre d'Amérique). Ce n'est pas une saisonnalité : la période n'est pas fixée par le calendrier et sa durée varie."
    )
  ),
  gaz = list(
    court = "Gaz au Royaume-Uni",
    nom = "Consommation de gaz au Royaume-Uni (1960-1986)",
    y = datasets::UKgas, unite = "millions de therms (unité britannique)",
    description = "Consommation trimestrielle de gaz au Royaume-Uni.",
    verite = c(tendance = TRUE, saison = TRUE, amplitude = TRUE, cycle = FALSE, rupture = NA, aberrante = FALSE),
    explications = c(
      tendance = "Forte hausse, surtout à partir de 1970 : la moyenne annuelle passe d'environ 200 à plus de 700.",
      saison = "Consommation maximale en hiver (1er trimestre), minimale en été (3e trimestre).",
      amplitude = "L'écart hiver-été grandit énormément avec le niveau : saisonnalité multiplicative. Sur l'échelle logarithmique, elle devient à peu près constante.",
      rupture = "Vers 1970, la pente change nettement : c'est un changement de rythme plutôt qu'un saut brusque de niveau."
    )
  ),
  huron = list(
    court = "Niveau du lac Huron",
    nom = "Niveau du lac Huron (1875-1972)",
    y = datasets::LakeHuron * 0.3048, unite = "m",
    description = "Niveau annuel du lac Huron (converti des pieds en mètres).",
    verite = c(tendance = NA, saison = FALSE, amplitude = FALSE, cycle = NA, rupture = FALSE, aberrante = FALSE),
    explications = c(
      tendance = "Légère baisse sur la période (environ 0,7 m par siècle), mais le niveau erre beaucoup autour de cette pente.",
      saison = serie_annuelle_absente,
      cycle = "Des périodes hautes et basses de plusieurs années alternent, sans régularité : la série erre plutôt qu'elle ne cycle. C'est le comportement qu'étudie l'application « Processus aléatoires »."
    )
  )
)
