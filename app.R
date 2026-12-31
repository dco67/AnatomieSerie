source("global.R", local = TRUE, encoding = "UTF-8")

# ---------------------------------------------------------------------------
# Éléments d'interface (mêmes conventions que Processus aléatoires et l'Atelier SARIMA)
# ---------------------------------------------------------------------------
bloc <- function(titre, ...) card(card_header(titre), ...)
note <- function(...) tags$div(class = "atelier-note", ...)
instruction <- function(...) tags$p(class = "atelier-instruction", ...)
boutons <- function(...) tags$div(class = "atelier-actions", ...)
tableau <- function(id) tags$div(class = "atelier-table", tableOutput(id))
figure <- function(id, hauteur = "340px") plotOutput(id, height = hauteur, fill = FALSE)
lecture <- function(titre, textes) {
  textes <- Filter(Negate(is.null), textes)
  if (!length(textes)) return(NULL)
  tags$section(class = "atelier-lecture", tags$h5(titre), tags$ul(lapply(textes, tags$li)))
}
curseur <- function(id, titre, min, max, valeur, pas = 1) sliderInput(id, titre, min = min, max = max, value = valeur, step = pas, ticks = FALSE)
choix_series <- setNames(names(catalogue), vapply(catalogue, `[[`, "", "nom"))
lien <- function(texte, url) tags$a(tags$strong(texte), href = url, target = "_blank")

ui <- page_navbar(
  title = "Anatomie d'une série", id = "navigation", selected = "intro",
  theme = bs_theme(
    version = 5, primary = "#166861", bg = "#f3f6f8", fg = "#15273b",
    base_font = font_collection("Inter", "system-ui", "sans-serif")
  ),
  fillable = c("construire", "analyser"),
  header = tags$head(
    tags$link(rel = "stylesheet", href = "anatomie.css"),
    tags$script(HTML("
      $(document).on('shiny:sessioninitialized', function() {
        $('.js-range-slider').each(function() {
          var s = $(this).data('ionRangeSlider');
          if (s) s.update({prettify_enabled: true, prettify: function(n) {
            return String(n).replace('.', ',').replace('-', '\\u2212');
          }});
        });
      });
    "))
  ),

  # --- Introduction -----------------------------------------------------------
  nav_panel("Introduction",
    value = "intro",
    tags$main(
      class = "intro-panel",
      tags$section(
        class = "intro-hero",
        tags$h1("Lire une série temporelle"),
        tags$p("Une série temporelle raconte une histoire : une tendance de fond, un rythme qui revient chaque année, des cycles plus longs, des chocs, du hasard. Apprenez d'abord à les voir, puis à les séparer et à les mesurer."),
        tags$div(
          class = "intro-actions",
          actionButton("ouvrir_observer", "Commencer par observer", class = "btn-primary"),
          actionButton("ouvrir_construire", "Construire une série", class = "btn-outline-light"),
          actionButton("ouvrir_analyser", "Analyser une série", class = "btn-outline-light"),
          actionButton("ouvrir_missions", "Faire une mission", class = "btn-outline-light")
        )
      ),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        bloc("1. Observer", "Huit séries réelles. Pour chacune, notez ce que vous voyez, puis comparez avec une lecture experte."),
        bloc("2. Construire", "Fabriquez une série en dosant tendance, saisonnalité, cycle, bruit, rupture et valeurs aberrantes. Vous savez alors exactement ce qu'elle contient."),
        bloc("3. Analyser", "Décomposez, examinez la saisonnalité, stabilisez la variance, repérez anomalies et ruptures, puis interrogez le résidu."),
        bloc("4. Vérifier", "Les missions vous demandent de prédire avant d'observer; le défi vous propose des séries mystères.")
      ),
      layout_columns(
        col_widths = c(6, 6),
        bloc(
          "Le parcours des séries temporelles",
          tags$ol(
            tags$li(tags$strong("Anatomie d'une série"), " (vous êtes ici) : tendance, saisonnalité, cycles, ruptures, résidu."),
            tags$li(lien("Processus aléatoires", "https://shiny.dcstats.org/ProcessusAleatoires/"), " : ce qui reste dans le résidu; stationnarité, ACF, PACF, différenciation."),
            tags$li(lien("SimSmooth", "https://shiny.dcstats.org/SimSmooth/"), " : lissage et prévision sans modèle stochastique."),
            tags$li(lien("Atelier SARIMA", "https://shiny.dcstats.org/sarima"), " : ajuster, diagnostiquer et évaluer un modèle sur des données réelles.")
          ),
          tags$p(class = "mt-2", "Le manuel ", tags$a(tags$strong("Séries temporelles : lire, comprendre et prévoir"), href = "https://dcstats.org/TimeSeries/partie-1.html", target = "_blank"),
                 " accompagne tout le parcours; sa partie I correspond à cette application.")
        ),
        bloc(
          "Vocabulaire",
          tags$ul(
            tags$li(tags$strong("Tendance"), " : évolution de fond, sur plusieurs années."),
            tags$li(tags$strong("Saisonnalité"), " : motif qui revient avec une période fixe (12 mois, 4 trimestres, 7 jours)."),
            tags$li(tags$strong("Cycle"), " : oscillation de plusieurs années, de durée variable, sans lien avec le calendrier."),
            tags$li(tags$strong("Résidu"), " : ce qui reste quand on a retiré tendance et saisonnalité."),
            tags$li(tags$strong("Additif / multiplicatif"), " : la saisonnalité s'ajoute au niveau avec une amplitude fixe, ou elle en est un pourcentage.")
          )
        )
      )
    )
  ),

  # --- Observer -----------------------------------------------------------------
  nav_panel("Observer",
    value = "observer",
    tags$main(
      class = "atelier-observer",
      bloc("Huit séries d'un coup d'œil",
           instruction("Avant tout calcul, regardez. Ces séries viennent d'économie, de climat, d'écologie et de santé publique. Lesquelles montent ? Lesquelles répètent un motif ? Lesquelles changent brusquement ?"),
           figure("galerie", "470px")),
      layout_columns(
        col_widths = c(4, 8),
        bloc(
          "Votre lecture",
          selectInput("serie_obs", "Série", choices = choix_series, width = "100%"),
          tags$p(tags$strong("Que voyez-vous dans cette série ?")),
          checkboxGroupInput("coches", NULL, choices = setNames(names(caracteristiques), unname(caracteristiques)), width = "100%"),
          boutons(actionButton("comparer_obs", "Comparer à une lecture experte", class = "btn-primary"))
        ),
        bloc(
          "La série",
          uiOutput("fiche_obs"),
          checkboxInput("reperes_obs", "Repères en début d'année", TRUE),
          figure("serie_obs_plot", "360px"),
          uiOutput("verdict_obs")
        )
      )
    )
  ),

  # --- Construire -----------------------------------------------------------------
  nav_panel("Construire",
    value = "construire",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330, title = "Ingrédients",
        accordion(
          open = c("Tendance", "Saisonnalité", "Bruit"),
          accordion_panel("Durée et fréquence",
            curseur("c_annees", "Nombre d'années", 4, 20, 10),
            radioButtons("c_f", "Observations par an", c("12 (mois)" = 12, "4 (trimestres)" = 4), inline = TRUE)
          ),
          accordion_panel("Tendance",
            selectInput("c_tendance", "Forme", c("Aucune" = "aucune", "Linéaire" = "lineaire", "Quadratique" = "quadratique", "Exponentielle" = "exponentielle"), selected = "lineaire"),
            numericInput("c_niveau", "Niveau de départ", 100, min = 1, max = 10000),
            curseur("c_pente", "Pente (unités par an)", -20, 20, 3, 0.5),
            conditionalPanel("input.c_tendance == 'quadratique'", curseur("c_courbure", "Courbure", -2, 2, 0.3, 0.05))
          ),
          accordion_panel("Rupture",
            selectInput("c_rupture", "Type", c("Aucune" = "aucune", "Saut de niveau" = "niveau", "Changement de pente" = "pente")),
            conditionalPanel("input.c_rupture != 'aucune'",
              curseur("c_rupture_position", "Moment (années après le début)", 1, 19, 6),
              curseur("c_rupture_taille", "Taille (saut, ou variation de pente par an)", -40, 40, -15)
            )
          ),
          accordion_panel("Saisonnalité",
            selectInput("c_saison_forme", "Forme", c("Aucune" = "aucune", "Sinusoïdale" = "sinus", "Pic de fin d'année" = "pic", "Deux pics par an" = "deux"), selected = "sinus"),
            radioButtons("c_mode", "Mode", c("Additif" = "additif", "Multiplicatif" = "multiplicatif"), inline = TRUE),
            curseur("c_saison_amp", "Amplitude (unités)", 0, 50, 10)
          ),
          accordion_panel("Cycle",
            curseur("c_cycle_amp", "Amplitude", 0, 30, 0),
            curseur("c_cycle_periode", "Durée d'un cycle (années)", 2, 8, 4, 0.5)
          ),
          accordion_panel("Bruit",
            curseur("c_bruit_sigma", "Écart-type", 0, 15, 2, 0.5),
            curseur("c_bruit_phi", "Mémoire du bruit φ (0 = hasard pur)", 0, 0.95, 0, 0.05)
          ),
          accordion_panel("Valeurs aberrantes",
            curseur("c_n_aberrantes", "Nombre", 0, 5, 0),
            curseur("c_taille_aberrantes", "Taille (en écarts-types du bruit)", 3, 10, 6)
          )
        ),
        numericInput("c_graine", "Graine", 2026, min = 1, step = 1),
        actionButton("c_nouveau", "Nouveau tirage du hasard", class = "w-100"),
        actionButton("c_analyser", "Analyser cette série", class = "btn-primary w-100 mt-2")
      ),
      card(fill = FALSE, card_header("La série construite"), figure("construite_plot", "330px"), uiOutput("lecture_construite")),
      card(fill = FALSE, card_header("Ses composantes"), figure("composantes_plot", "520px"))
    )
  ),

  # --- Analyser ---------------------------------------------------------------------
  nav_panel("Analyser",
    value = "analyser",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330, title = "Série étudiée",
        radioButtons("source", "Source", c("Série réelle" = "catalogue", "Série construite" = "construite", "Fichier CSV" = "fichier")),
        conditionalPanel("input.source == 'catalogue'", selectInput("serie", NULL, choices = choix_series, width = "100%")),
        conditionalPanel("input.source == 'construite'", instruction("La série de l'onglet Construire, avec ses vraies composantes.")),
        conditionalPanel("input.source == 'fichier'",
          fileInput("csv", "Fichier CSV", accept = ".csv"),
          selectInput("sep", "Séparateur", c("Virgule" = ",", "Point-virgule" = ";", "Tabulation" = "\t")),
          selectInput("dec", "Décimales", c("Point" = ".", "Virgule" = ",")),
          uiOutput("choix_colonne"),
          selectInput("csv_f", "Fréquence", c("Mensuelle (12)" = 12, "Trimestrielle (4)" = 4, "Annuelle (1)" = 1, "Hebdomadaire (52)" = 52, "Quotidienne, cycle hebdomadaire (7)" = 7)),
          numericInput("csv_annee", "Année de la première valeur", 2000, step = 1),
          numericInput("csv_periode", "Période de la première valeur (mois, trimestre…)", 1, min = 1, step = 1)
        ),
        radioButtons("transformation", "Transformation", c("Aucune" = "aucune", "Logarithme" = "log", "Box-Cox (λ de Guerrero)" = "boxcox")),
        uiOutput("fiche_analyse")
      ),
      navset_card_tab(
        id = "onglet_analyse",
        nav_panel("Décomposer",
          value = "decomposer",
          boutons(
            selectInput("methode", "Méthode", c("STL" = "stl", "Classique" = "classique"), width = "14rem"),
            conditionalPanel("input.methode == 'classique'", radioButtons("type_dec", "Type", c("Additif" = "additif", "Multiplicatif" = "multiplicatif"), inline = TRUE)),
            conditionalPanel("input.methode == 'stl'",
              selectInput("s_window", "Fenêtre saisonnière", c("Périodique (motif fixe)" = "periodic", "7 (évolue vite)" = "7", "13" = "13", "21 (évolue lentement)" = "21"), width = "14rem"),
              checkboxInput("robuste", "Robuste aux valeurs aberrantes", TRUE))
          ),
          figure("decomposition_plot", "620px"),
          uiOutput("lecture_decomposition")
        ),
        nav_panel("Saisonnalité",
          value = "saison",
          boutons(
            radioButtons("vue_saison", NULL, inline = TRUE, choices = c(
              "Une courbe par année" = "annees", "Sous-séries par période" = "sousseries",
              "Boîtes par période" = "boites", "Carte de chaleur" = "chaleur")),
            checkboxInput("sans_tendance", "Retirer la tendance d'abord", TRUE)
          ),
          figure("saison_plot", "420px"),
          tableau("indices_table"),
          uiOutput("lecture_saison")
        ),
        nav_panel("Stabiliser la variance",
          value = "variance",
          instruction("La saisonnalité grandit-elle avec le niveau ? Si oui, une transformation (barre latérale) la rend constante, et les méthodes additives redeviennent valides."),
          layout_columns(col_widths = c(6, 6), figure("amplitude_plot", "340px"), figure("transformee_plot", "340px")),
          uiOutput("lecture_amplitude")
        ),
        nav_panel("Anomalies",
          value = "anomalies",
          figure("anomalies_plot", "360px"),
          tableau("anomalies_table"),
          uiOutput("lecture_anomalies")
        ),
        nav_panel("Ruptures",
          value = "ruptures",
          boutons(
            radioButtons("modele_rupture", "Modèle par segment", c("Niveau et pente" = "pente", "Niveau seulement" = "niveau"), inline = TRUE),
            checkboxInput("tester_date", "Tester une date précise (test de Chow)", FALSE)
          ),
          conditionalPanel("input.tester_date", uiOutput("choix_date_chow")),
          figure("ruptures_plot", "380px"),
          uiOutput("lecture_ruptures"),
          uiOutput("lecture_chow")
        ),
        nav_panel("Le résidu",
          value = "residu",
          instruction("Ce qui reste après la décomposition (onglet « Décomposer »). Est-ce du hasard pur ?"),
          layout_columns(col_widths = c(7, 5), figure("residu_plot", "320px"), figure("residu_acf", "320px")),
          uiOutput("lecture_residu")
        )
      )
    )
  ),

  # --- Missions -----------------------------------------------------------------------
  nav_panel("Missions",
    value = "missions",
    tags$main(
      class = "atelier-mission",
      bloc(
        "Prédire, puis observer",
        instruction("Chaque mission pose une question à laquelle vous répondez avant de regarder. Elles supposent que vous avez parcouru les onglets Observer et Construire."),
        selectInput("mission", "Mission", choices = setNames(names(missions), vapply(missions, `[[`, "", "titre")), width = "100%"),
        uiOutput("mission_contenu"),
        boutons(
          actionButton("verifier_mission", "Vérifier ma prédiction"),
          actionButton("charger_mission", "Ouvrir la mission dans l'application", class = "btn-primary"),
          actionButton("mission_suivante", "Mission suivante")
        ),
        uiOutput("mission_verdict")
      )
    )
  ),

  # --- Défi ---------------------------------------------------------------------------
  nav_panel("Défi",
    value = "defi",
    layout_columns(
      col_widths = c(4, 8),
      bloc(
        "Série mystère",
        instruction("Cette série a été construite au hasard. Cochez les ingrédients qu'elle contient."),
        checkboxGroupInput("coches_defi", NULL, choices = setNames(names(caracteristiques), unname(caracteristiques)), width = "100%"),
        boutons(
          actionButton("verifier_defi", "Vérifier", class = "btn-primary"),
          actionButton("nouveau_defi", "Nouvelle série")
        ),
        uiOutput("score_defi")
      ),
      card(
        card_header("La série"),
        figure("defi_plot", "330px"),
        uiOutput("verdict_defi"),
        conditionalPanel("output.defi_revele", figure("defi_composantes", "460px"))
      )
    )
  )
)

# ---------------------------------------------------------------------------
# Graphiques (R de base, virgule décimale)
# ---------------------------------------------------------------------------
COUL <- list(serie = "#166861", vrai = "#ac592a", bande = "#61798d", repere = "#c7d5dc", alerte = "#c0392b", ajuste = "#1F5E9A")
virgule <- function() options(OutDec = ",")
marges <- function(bas = 3.6) {
  taille <- grDevices::dev.size("in")
  req(taille[1L] >= 2, taille[2L] >= 1.5)
  par(mar = c(bas, 5.2, 2.4, 1), mgp = c(3.4, .65, 0), las = 1, cex = 1.05,
      cex.main = if (taille[1L] < 3.5) .95 else 1.05)
}
reperes_annees <- function(y) if (frequency(y) > 1) abline(v = unique(floor(time(y))), col = COUL$repere, lty = 3)

tracer_ts <- function(y, titre = "", ylab = "", reperes = TRUE, marquer = NULL, ajuste = NULL) {
  op <- virgule(); on.exit(options(op))
  marges()
  plot(y, type = "n", xlab = "Temps", ylab = ylab, main = titre)
  grid(col = "#e6ebef")
  if (reperes) reperes_annees(y)
  lines(y, col = COUL$serie, lwd = 1.6)
  if (!is.null(ajuste)) lines(as.numeric(time(y)), ajuste, col = COUL$ajuste, lwd = 2.4)
  if (length(marquer)) points(as.numeric(time(y))[marquer], as.numeric(y)[marquer], pch = 21, bg = COUL$alerte, col = "white", cex = 1.6)
}

tracer_composantes <- function(comp, vraies = NULL, titre_bas = "Résidu") {
  op <- virgule(); on.exit(options(op))
  taille <- grDevices::dev.size("in")
  req(taille[1L] >= 2, taille[2L] >= 3)
  k <- length(comp)
  par(mfrow = c(k, 1), mar = c(1.6, 4.6, 1.8, 1), oma = c(2.4, 0, 0, 0), mgp = c(2.6, .6, 0), las = 1, cex = 1)
  for (i in seq_len(k)) {
    v <- comp[[i]]
    lim <- range(c(v, if (!is.null(vraies[[names(comp)[i]]])) vraies[[names(comp)[i]]]), na.rm = TRUE)
    if (diff(lim) == 0) lim <- lim + c(-1, 1)
    plot(v, type = "n", ylim = lim, xlab = "", ylab = "", main = names(comp)[i], cex.main = .95)
    grid(col = "#e6ebef")
    if (!is.null(vraies[[names(comp)[i]]])) lines(vraies[[names(comp)[i]]], col = COUL$vrai, lty = 2, lwd = 1.8)
    lines(v, col = if (i == 1) "#33485d" else COUL$serie, lwd = 1.5)
  }
  mtext("Temps", side = 1, outer = TRUE, line = 1)
}

tracer_acf <- function(r, lag_max, s = NULL, titre = "ACF du résidu") {
  op <- virgule(); on.exit(options(op))
  marges()
  r <- as.numeric(stats::na.omit(r))
  lag_max <- min(lag_max, length(r) - 2L)
  v <- as.numeric(stats::acf(r, lag.max = lag_max, plot = FALSE)$acf)[-1]
  b <- 1.96 / sqrt(length(r))
  plot(seq_len(lag_max), v, type = "h", lwd = 3, col = COUL$serie, ylim = range(c(-b, b, v, -0.2, 0.2)),
       xlab = "Retard", ylab = "ACF", main = titre)
  abline(h = 0, col = "#33485d"); abline(h = c(-b, b), col = COUL$bande, lty = 2)
  if (!is.null(s) && s > 1 && lag_max >= s) abline(v = seq(s, lag_max, by = s), col = "#cb672c", lty = 3)
}

matrice_saison <- function(y) {
  f <- frequency(y)
  an <- floor(time(y) + 1e-8)
  k <- as.integer(cycle(y))
  annees <- sort(unique(an))
  m <- matrix(NA_real_, length(annees), f, dimnames = list(annees, noms_periodes(f)))
  m[cbind(match(an, annees), k)] <- as.numeric(y)
  m
}

tracer_saison <- function(y, vue) {
  op <- virgule(); on.exit(options(op))
  marges()
  f <- frequency(y)
  noms <- noms_periodes(f)
  if (vue == "annees") {
    m <- matrice_saison(y)
    coul <- grDevices::hcl.colors(nrow(m), "Teal", rev = TRUE)
    matplot(seq_len(f), t(m), type = "l", lty = 1, lwd = 1.6, col = coul, xaxt = "n", xlab = "", ylab = "Valeur",
            main = "Une courbe par année (de clair à foncé)")
    axis(1, at = seq_len(f), labels = noms)
    legend("topleft", c(rownames(m)[1], rownames(m)[nrow(m)]), col = coul[c(1, nrow(m))], lwd = 2, bty = "n", cex = .85)
  } else if (vue == "sousseries") {
    m <- matrice_saison(y)
    na <- nrow(m)
    plot(NA, xlim = c(0.5, f + 0.5), ylim = range(m, na.rm = TRUE), xaxt = "n", xlab = "", ylab = "Valeur",
         main = "Sous-séries par période (trait horizontal : moyenne)")
    grid(col = "#e6ebef")
    axis(1, at = seq_len(f), labels = noms)
    for (k in seq_len(f)) {
      x <- k - 0.38 + 0.76 * (seq_len(na) - 1) / max(1, na - 1)
      lines(x, m[, k], col = COUL$serie, lwd = 1.6)
      segments(k - 0.4, mean(m[, k], na.rm = TRUE), k + 0.4, mean(m[, k], na.rm = TRUE), col = COUL$vrai, lwd = 2.5)
    }
  } else if (vue == "boites") {
    graphics::boxplot(as.numeric(y) ~ factor(cycle(y), levels = seq_len(f), labels = noms), col = "#dcefe9", border = "#33485d",
                      xlab = "", ylab = "Valeur", main = "Boîtes à moustaches par période")
  } else {
    m <- matrice_saison(y)
    par(mar = c(3.6, 4.6, 2.4, 1))
    image(seq_len(f), seq_len(nrow(m)), t(m), col = grDevices::hcl.colors(30, "YlGnBu", rev = TRUE), xaxt = "n", yaxt = "n",
          xlab = "", ylab = "", main = "Carte de chaleur : années en lignes, périodes en colonnes")
    axis(1, at = seq_len(f), labels = noms)
    pas <- max(1L, nrow(m) %/% 10L)
    axis(2, at = seq(1, nrow(m), by = pas), labels = rownames(m)[seq(1, nrow(m), by = pas)])
  }
}

tracer_galerie <- function() {
  op <- virgule(); on.exit(options(op))
  taille <- grDevices::dev.size("in")
  req(taille[1L] >= 4, taille[2L] >= 3)
  par(mfrow = c(2, 4), mar = c(2.4, 3.4, 2.6, .6), mgp = c(2, .55, 0), las = 1, cex = .9)
  for (k in names(catalogue)) {
    y <- catalogue[[k]]$y
    plot(y, col = COUL$serie, xlab = "", ylab = "", main = catalogue[[k]]$court, cex.main = .92)
  }
}

# ---------------------------------------------------------------------------
# Serveur
# ---------------------------------------------------------------------------
server <- function(input, output, session) {
  aller <- function(onglet, sous = NULL) {
    nav_select("navigation", onglet)
    if (!is.null(sous)) nav_select("onglet_analyse", sous)
  }
  observeEvent(input$ouvrir_observer, aller("observer"))
  observeEvent(input$ouvrir_construire, aller("construire"))
  observeEvent(input$ouvrir_analyser, aller("analyser"))
  observeEvent(input$ouvrir_missions, aller("missions"))

  # --- Observer ---
  output$galerie <- renderPlot(tracer_galerie(), res = 96)
  serie_choisie <- reactive(catalogue[[input$serie_obs]])
  etat_obs <- reactiveValues(revele = FALSE)
  observeEvent(input$serie_obs, {
    etat_obs$revele <- FALSE
    updateCheckboxGroupInput(session, "coches", selected = character(0))
  })
  observeEvent(input$comparer_obs, etat_obs$revele <- TRUE)
  output$fiche_obs <- renderUI({
    s <- serie_choisie()
    tags$p(class = "atelier-fiche", s$description, sprintf(" Série %s, en %s.", nom_frequence(frequency(s$y)), s$unite))
  })
  output$serie_obs_plot <- renderPlot(tracer_ts(serie_choisie()$y, serie_choisie()$nom, serie_choisie()$unite, isTRUE(input$reperes_obs)), res = 96)
  grille_verdict <- function(res) {
    tags$ul(class = "atelier-grille-obs", lapply(res, function(r) {
      tags$li(class = r$statut, tags$span(class = "titre", paste0(r$titre, " — ", r$libelle, ".")), r$texte)
    }))
  }
  output$verdict_obs <- renderUI({
    req(etat_obs$revele)
    s <- serie_choisie()
    res <- comparer_observation(input$coches %||% character(0), s$verite, s$explications)
    n_ok <- sum(vapply(res, function(r) r$statut %in% c("juste", "discutable"), logical(1)))
    tagList(
      tags$p(tags$strong(sprintf("%d caractéristiques sur %d en accord avec la lecture experte.", n_ok, length(res)))),
      grille_verdict(res)
    )
  })

  # --- Construire ---
  observeEvent(input$c_tendance, {
    updateSliderInput(session, "c_pente", label = if (input$c_tendance == "exponentielle") "Croissance (% par an)" else "Pente (unités par an)")
  })
  observeEvent(input$c_mode, {
    updateSliderInput(session, "c_saison_amp", label = if (input$c_mode == "multiplicatif") "Amplitude (% du niveau)" else "Amplitude (unités)")
    updateSliderInput(session, "c_cycle_amp", label = if (input$c_mode == "multiplicatif") "Amplitude (% du niveau)" else "Amplitude")
    updateSliderInput(session, "c_bruit_sigma", label = if (input$c_mode == "multiplicatif") "Écart-type (% du niveau)" else "Écart-type")
  })
  observeEvent(input$c_annees, updateSliderInput(session, "c_rupture_position", max = max(1, input$c_annees - 1)))
  observeEvent(input$c_nouveau, updateNumericInput(session, "c_graine", value = sample.int(99999, 1)))
  params_construits <- reactive({
    list(
      annees = input$c_annees, f = as.integer(input$c_f), niveau = input$c_niveau %||% 100,
      tendance = input$c_tendance, pente = input$c_pente, courbure = input$c_courbure %||% 0,
      rupture = input$c_rupture, rupture_position = input$c_rupture_position %||% 6, rupture_taille = input$c_rupture_taille %||% 0,
      saison_forme = input$c_saison_forme, saison_amp = if (input$c_saison_forme == "aucune") 0 else input$c_saison_amp,
      mode = input$c_mode, cycle_periode = input$c_cycle_periode, cycle_amp = input$c_cycle_amp,
      bruit_sigma = input$c_bruit_sigma, bruit_phi = input$c_bruit_phi,
      n_aberrantes = input$c_n_aberrantes, taille_aberrantes = input$c_taille_aberrantes,
      graine = as.integer(input$c_graine %||% 1)
    )
  })
  construite <- reactive({
    p <- params_construits()
    validate(need(is.finite(p$niveau), "Indiquez un niveau de départ."))
    s <- construire_serie(p)
    if (p$mode == "multiplicatif") validate(need(all(s$tendance > 0), "En mode multiplicatif, la tendance doit rester positive : augmentez le niveau de départ ou réduisez la baisse."))
    s
  })
  output$construite_plot <- renderPlot({
    s <- construite()
    tracer_ts(s$y, "Série construite", "Valeur", TRUE, marquer = s$aberrantes)
  }, res = 96)
  output$composantes_plot <- renderPlot({
    s <- construite()
    comp <- list(Tendance = s$tendance, `Saisonnalité` = s$saison, Cycle = s$cycle, `Irrégulier (bruit et aberrantes)` = s$irregulier)
    tracer_composantes(comp)
  }, res = 96)
  output$lecture_construite <- renderUI({
    p <- params_construits(); s <- construite()
    textes <- c(
      sprintf("Série %s de %d années, soit %d observations.", nom_frequence(p$f), p$annees, length(s$y)),
      if (p$mode == "multiplicatif") "Mode multiplicatif : la saison, le cycle et le bruit sont des pourcentages du niveau de tendance; ils grandissent quand la tendance monte." else "Mode additif : la saison, le cycle et le bruit s'ajoutent à la tendance avec une amplitude fixe.",
      if (p$bruit_phi > 0) sprintf("Le bruit a une mémoire (φ = %s) : il s'écarte de 0 pendant plusieurs périodes, ce qui peut imiter une tendance ou une rupture.", fr(p$bruit_phi, 2)),
      if (length(s$aberrantes)) sprintf("Valeurs aberrantes (points rouges) : %s.", paste(date_ts(as.numeric(time(s$y))[s$aberrantes], p$f), collapse = ", ")),
      "Cliquez sur « Analyser cette série » : vous pourrez comparer ce que les méthodes retrouvent à ce que vous avez mis."
    )
    lecture("Ce que vous avez construit", textes)
  })
  observeEvent(input$c_analyser, {
    updateRadioButtons(session, "source", selected = "construite")
    aller("analyser", "decomposer")
  })

  # --- Série analysée ---
  donnees_csv <- reactive({
    req(input$csv)
    lire_csv(input$csv$datapath, input$sep, input$dec)
  })
  output$choix_colonne <- renderUI({
    d <- tryCatch(donnees_csv(), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    num <- names(d)[vapply(d, is.numeric, logical(1))]
    selectInput("csv_colonne", "Colonne des valeurs", choices = num)
  })
  serie_fichier <- reactive({
    d <- donnees_csv(); req(input$csv_colonne)
    tryCatch(serie_importee(d[[input$csv_colonne]], as.integer(input$csv_f), input$csv_annee, input$csv_periode),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  serie_brute <- reactive({
    switch(input$source,
      catalogue = catalogue[[input$serie]]$y,
      construite = construite()$y,
      fichier = {
        validate(need(!is.null(input$csv), "Choisissez un fichier CSV dans la barre latérale."))
        serie_fichier()
      }
    )
  })
  unite <- reactive(switch(input$source, catalogue = catalogue[[input$serie]]$unite, "unités"))
  serie_an <- reactive({
    y <- serie_brute()
    tryCatch(transformer(y, input$transformation), error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  unite_an <- reactive(if (input$transformation == "aucune") unite() else "unités transformées")
  vraies <- reactive({
    if (input$source != "construite" || input$transformation != "aucune") return(NULL)
    s <- construite()
    if (s$mode != "additif") return(NULL)
    s
  })
  output$fiche_analyse <- renderUI({
    y <- serie_brute()
    f <- frequency(y)
    tagList(
      tags$p(class = "atelier-fiche",
        sprintf("%d observations, série %s, de %s à %s.", length(y), nom_frequence(f), date_ts(time(y)[1], f), date_ts(time(y)[length(y)], f)),
        if (!is.null(attr(y, "manquants")) && attr(y, "manquants") > 0) sprintf(" %d valeur(s) manquante(s) remplacée(s) par interpolation.", attr(y, "manquants"))),
      if (input$transformation == "boxcox") tags$p(class = "atelier-fiche", sprintf("λ de Box-Cox : %s.", fr(attr(serie_an(), "lambda"), 2)))
    )
  })

  # Méthode X-13 proposée seulement si elle fonctionne sur ce serveur
  observe({
    ch <- c("STL" = "stl", "Classique" = "classique")
    if (x13_disponible()) ch <- c(ch, "X-13-ARIMA-SEATS" = "x13")
    updateSelectInput(session, "methode", choices = ch, selected = isolate(input$methode) %||% "stl")
  })

  # --- Décomposer ---
  dec <- reactive({
    y <- serie_an()
    tryCatch(decomposer(y, input$methode, input$type_dec, input$s_window, isTRUE(input$robuste)),
             error = function(e) validate(need(FALSE, paste("Décomposition impossible :", conditionMessage(e)))))
  })
  fo <- reactive(forces(serie_an()))
  output$decomposition_plot <- renderPlot({
    d <- dec(); y <- serie_an()
    comp <- list(`Série étudiée` = y, Tendance = d$tendance, `Saisonnalité` = d$saison, `Résidu` = d$residu)
    if (frequency(y) < 2) comp[["Saisonnalité"]] <- NULL
    v <- vraies()
    vr <- if (!is.null(v)) list(Tendance = v$tendance + v$cycle, `Saisonnalité` = v$saison, `Résidu` = v$irregulier) else NULL
    tracer_composantes(comp, vr)
    if (!is.null(vr)) legend("topright", c("Estimé", "Vraie composante"), col = c(COUL$serie, COUL$vrai), lty = c(1, 2), lwd = 2, bty = "o", bg = "white", box.col = "#c5d2dc", cex = .8, inset = .01)
  }, res = 96)
  output$lecture_decomposition <- renderUI({
    v <- vraies()
    textes <- lecture_decomposition(dec(), serie_an(), fo(), v)
    if (!is.null(v) && construite()$params$cycle_amp != 0) textes <- c(textes, "Le cycle construit n'a pas de composante propre : la décomposition le range dans la tendance (comparez avec la vraie tendance + cycle, en tirets).")
    lecture("Lire la décomposition", textes)
  })

  # --- Saisonnalité ---
  serie_saison <- reactive({
    y <- serie_an()
    validate(need(frequency(y) >= 2, "Série annuelle : il n'y a pas de saisonnalité à examiner. Choisissez une série mensuelle ou trimestrielle."))
    if (isTRUE(input$sans_tendance)) y - stats::stl(y, "periodic", robust = TRUE)$time.series[, "trend"] else y
  })
  output$saison_plot <- renderPlot(tracer_saison(serie_saison(), input$vue_saison), res = 96)
  indices <- reactive({
    y <- serie_an(); req(frequency(y) >= 2)
    indices_saisonniers(decomposer(y, "stl"), frequency(y))
  })
  output$indices_table <- renderTable({
    ind <- indices()
    m <- matrix(fr(ind$indice, 2), nrow = 1, dimnames = list(NULL, ind$periode))
    data.frame(` ` = "Indice saisonnier (STL)", m, check.names = FALSE)
  }, align = "l", striped = TRUE)
  output$lecture_saison <- renderUI({
    txt <- lecture_saison(indices(), unite_an())
    txt <- c(txt, sprintf("Force de la saisonnalité : %s (%s).", fr(fo()["saison"]), niveau_force(fo()["saison"])),
             if (input$vue_saison == "chaleur") "Carte de chaleur : une colonne toujours foncée signale une période systématiquement haute; un dégradé du haut vers le bas signale une tendance.")
    lecture("Lire la saisonnalité", txt)
  })

  # --- Variance ---
  amp <- reactive(amplitude_niveau(serie_brute()))
  output$amplitude_plot <- renderPlot({
    a <- amp()
    op <- virgule(); on.exit(options(op))
    marges(4)
    validate(need(!is.null(a) && a$positif, "Diagnostic disponible pour une série saisonnière positive d'au moins quatre années."))
    plot(a$tableau$niveau, a$tableau$amplitude, log = "xy", pch = 21, bg = COUL$serie, col = "white", cex = 1.5,
         xlab = "Niveau moyen de l'année", ylab = "Amplitude des écarts", main = "Amplitude selon le niveau (série d'origine)")
    grid(col = "#e6ebef")
    abline(stats::lm(log10(amplitude) ~ log10(niveau), data = a$tableau), col = COUL$vrai, lwd = 2)
  }, res = 96)
  output$transformee_plot <- renderPlot({
    titre <- switch(input$transformation, aucune = "Série sans transformation", log = "Série en logarithme", boxcox = sprintf("Série après Box-Cox (λ = %s)", fr(attr(serie_an(), "lambda"), 2)))
    tracer_ts(serie_an(), titre, "")
  }, res = 96)
  output$lecture_amplitude <- renderUI({
    y <- serie_brute()
    txt <- lecture_amplitude(amp(), lambda_guerrero(y))
    if (input$transformation != "aucune") {
      txt <- c(txt, "La transformation choisie s'applique à toutes les analyses (décomposition, anomalies, ruptures, résidu).")
    }
    lecture("Faut-il transformer ?", txt)
  })

  # --- Anomalies ---
  anom <- reactive(anomalies(serie_an()))
  output$anomalies_plot <- renderPlot(tracer_ts(serie_an(), "Valeurs signalées (points rouges)", unite_an(), TRUE, marquer = anom()$index), res = 96)
  output$anomalies_table <- renderTable({
    a <- anom()
    req(nrow(a) > 0)
    data.frame(Date = a$date, Valeur = fr(a$valeur, 2), Remplacement = fr(a$remplacement, 2), check.names = FALSE)
  }, align = "lrr", striped = TRUE)
  output$lecture_anomalies <- renderUI({
    txt <- lecture_anomalies(anom(), input$transformation)
    if (!is.null(vraies()) || input$source == "construite") {
      s <- construite()
      if (length(s$aberrantes)) txt <- c(txt, sprintf("Série construite : %d valeur(s) aberrante(s) ajoutée(s); %d retrouvée(s).", length(s$aberrantes), sum(s$aberrantes %in% anom()$index)))
    }
    lecture("Lire les anomalies", txt)
  })

  # --- Ruptures ---
  rupt <- reactive({
    y <- serie_an()
    validate(need(length(y) >= 30, "Série trop courte pour rechercher des ruptures (au moins 30 observations)."))
    tryCatch(ruptures(y, input$modele_rupture), error = function(e) validate(need(FALSE, paste("Recherche impossible :", conditionMessage(e)))))
  })
  date_voulue <- reactiveVal(NULL)
  observeEvent(input$date_chow, date_voulue(input$date_chow), ignoreInit = TRUE)
  output$choix_date_chow <- renderUI({
    y <- serie_an(); n <- length(y); f <- frequency(y)
    idx <- 4:(n - 3)
    voulue <- suppressWarnings(as.integer(isolate(date_voulue())))
    sel <- if (length(voulue) == 1L && !is.na(voulue) && voulue %in% idx) voulue else idx[length(idx) %/% 2]
    selectInput("date_chow", "Date fixée à l'avance (première période du nouveau régime)",
                choices = setNames(idx, date_ts(as.numeric(time(y))[idx], f)), selected = sel)
  })
  output$ruptures_plot <- renderPlot({
    r <- rupt()
    tracer_ts(r$serie, if (r$desaisonnalisee) "Série désaisonnalisée et segments retenus" else "Série et segments retenus", unite_an(), FALSE, ajuste = r$ajuste)
    if (length(r$index)) abline(v = as.numeric(time(r$serie))[r$index + 1L], col = COUL$alerte, lty = 2, lwd = 1.5)
    if (isTRUE(input$tester_date) && !is.null(input$date_chow)) abline(v = as.numeric(time(r$serie))[as.integer(input$date_chow)], col = COUL$vrai, lwd = 2.5)
    teste <- isTRUE(input$tester_date) && !is.null(input$date_chow)
    legend("bottomleft", c("Segments ajustés", "Rupture trouvée", if (teste) "Date testée (Chow)"),
           col = c(COUL$ajuste, COUL$alerte, if (teste) COUL$vrai), lty = c(1, 2, if (teste) 1), lwd = c(2.4, 1.5, if (teste) 2.5),
           bty = "o", bg = "white", box.col = "#c5d2dc", cex = .8)
  }, res = 96)
  output$lecture_ruptures <- renderUI(lecture("Lire la recherche automatique", lecture_ruptures(rupt())))
  output$lecture_chow <- renderUI({
    req(isTRUE(input$tester_date), input$date_chow)
    y <- serie_an(); i <- as.integer(input$date_chow)
    ch <- tryCatch(chow(y, i, input$modele_rupture), error = function(e) NULL)
    req(ch)
    lecture("Tester une date fixée à l'avance", lecture_chow(ch, date_ts(as.numeric(time(y))[i], frequency(y))))
  })

  # --- Résidu ---
  res_an <- reactive(analyse_residu(dec()$residu, frequency(serie_an())))
  output$residu_plot <- renderPlot({
    r <- dec()$residu
    tracer_ts(r, "Résidu de la décomposition", unite_an(), TRUE)
    abline(h = if (dec()$type == "multiplicatif") 1 else 0, col = "#33485d")
  }, res = 96)
  output$residu_acf <- renderPlot({
    f <- frequency(serie_an())
    tracer_acf(dec()$residu, if (f >= 2) 3L * f else 20L, if (f >= 2) f else NULL)
  }, res = 96)
  output$lecture_residu <- renderUI(tagList(
    lecture("Le résidu est-il du hasard ?", lecture_residu(res_an())),
    boutons(tags$a(class = "btn btn-primary", href = "https://shiny.dcstats.org/ProcessusAleatoires/", target = "_blank", "Ouvrir Processus aléatoires"))
  ))

  # --- Missions ---
  etat_mission <- reactiveValues(revele = FALSE)
  observeEvent(input$mission, etat_mission$revele <- FALSE)
  mission <- reactive(missions[[input$mission]])
  output$mission_contenu <- renderUI({
    m <- mission()
    tagList(
      note(m$contexte),
      tags$p(tags$strong(m$question)),
      radioButtons("prediction", NULL, choices = setNames(seq_along(m$choix), m$choix), selected = character(0), width = "100%")
    )
  })
  observeEvent(input$verifier_mission, etat_mission$revele <- TRUE)
  output$mission_verdict <- renderUI({
    req(etat_mission$revele)
    m <- mission()
    if (is.null(input$prediction) || !nzchar(input$prediction)) {
      return(tags$div(class = "atelier-verdict", "Choisissez d'abord une réponse : la prédiction écrite avant l'observation est le cœur de l'exercice."))
    }
    juste <- as.integer(input$prediction) == m$bonne
    tags$div(class = paste("atelier-verdict", if (juste) "juste"),
      tags$p(tags$strong(if (juste) "Bonne prédiction." else sprintf("Pas tout à fait : la réponse attendue est « %s ».", m$choix[m$bonne]))),
      tags$p(m$explication))
  })
  appliquer_construction <- function(p) {
    p <- utils::modifyList(param_defaut, p)
    ids <- c("c_annees", "c_pente", "c_courbure", "c_rupture_position", "c_rupture_taille", "c_saison_amp", "c_cycle_amp",
             "c_cycle_periode", "c_bruit_sigma", "c_bruit_phi", "c_n_aberrantes", "c_taille_aberrantes")
    for (id in ids) updateSliderInput(session, id, value = p[[sub("^c_", "", id)]])
    updateRadioButtons(session, "c_f", selected = p$f)
    updateSelectInput(session, "c_tendance", selected = p$tendance)
    updateSelectInput(session, "c_rupture", selected = p$rupture)
    updateSelectInput(session, "c_saison_forme", selected = if (p$saison_amp == 0) "aucune" else p$saison_forme)
    updateRadioButtons(session, "c_mode", selected = p$mode)
    updateNumericInput(session, "c_niveau", value = p$niveau)
    updateNumericInput(session, "c_graine", value = p$graine)
  }
  observeEvent(input$charger_mission, {
    cb <- mission()$cible
    updateRadioButtons(session, "transformation", selected = cb$transformation %||% "aucune")
    if (cb$source == "construite") {
      appliquer_construction(cb$params)
      updateRadioButtons(session, "source", selected = "construite")
    } else {
      updateSelectInput(session, "serie", selected = cb$serie)
      updateRadioButtons(session, "source", selected = "catalogue")
    }
    if (cb$onglet == "observer") {
      updateSelectInput(session, "serie_obs", selected = cb$serie)
      aller("observer")
    } else if (cb$onglet == "construire") {
      aller("construire")
    } else {
      if (cb$onglet == "ruptures" && identical(cb$serie, "routes")) {
        updateCheckboxInput(session, "tester_date", value = TRUE)
        y <- log(catalogue$routes$y)
        i83 <- which(abs(as.numeric(time(y)) - (1983 + 1 / 12)) < 1e-6)
        date_voulue(i83)
        updateSelectInput(session, "date_chow", selected = i83)
      }
      aller("analyser", cb$onglet)
    }
  })
  observeEvent(input$mission_suivante, {
    i <- match(input$mission, names(missions))
    updateSelectInput(session, "mission", selected = names(missions)[if (i < length(missions)) i + 1L else 1L])
  })

  # --- Défi ---
  defi <- reactiveValues(m = generer_mystere(sample.int(1e6, 1)), revele = FALSE, score = 0L, essais = 0L)
  serie_defi <- reactive(construire_serie(defi$m$params))
  observeEvent(input$nouveau_defi, {
    defi$m <- generer_mystere(sample.int(1e6, 1)); defi$revele <- FALSE
    updateCheckboxGroupInput(session, "coches_defi", selected = character(0))
  })
  observeEvent(input$verifier_defi, {
    req(!defi$revele)
    defi$revele <- TRUE
    res <- comparer_observation(input$coches_defi %||% character(0), as.list(defi$m$verite), explications_mystere(defi$m))
    defi$essais <- defi$essais + 1L
    if (all(vapply(res, function(r) r$statut == "juste", logical(1)))) defi$score <- defi$score + 1L
  })
  output$defi_revele <- reactive(defi$revele)
  outputOptions(output, "defi_revele", suspendWhenHidden = FALSE)
  output$defi_plot <- renderPlot(tracer_ts(serie_defi()$y, "Série mystère", "Valeur"), res = 96)
  output$score_defi <- renderUI(if (defi$essais > 0L) tags$p(class = "atelier-score", sprintf("Séries entièrement identifiées : %d sur %d", defi$score, defi$essais)))
  output$verdict_defi <- renderUI({
    req(defi$revele)
    res <- comparer_observation(isolate(input$coches_defi) %||% character(0), as.list(defi$m$verite), explications_mystere(defi$m))
    tagList(grille_verdict(res), tags$p("Ci-dessous, les vraies composantes de la série."))
  })
  output$defi_composantes <- renderPlot({
    req(defi$revele)
    s <- serie_defi()
    tracer_composantes(list(Tendance = s$tendance, `Saisonnalité` = s$saison, Cycle = s$cycle, `Irrégulier` = s$irregulier))
  }, res = 96)
}

shinyApp(ui, server)
