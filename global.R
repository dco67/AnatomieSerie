# Anatomie d'une série — chargement des paquets et des modules.
# Le dossier R/ contient _disable_autoload.R : Shiny ne le charge donc pas une
# seconde fois automatiquement; tout passe par les source() ci-dessous.
library(shiny)
library(bslib)
source(file.path("R", "moteur.R"), local = TRUE, encoding = "UTF-8")
source(file.path("R", "series.R"), local = TRUE, encoding = "UTF-8")
source(file.path("R", "interpretation.R"), local = TRUE, encoding = "UTF-8")
source(file.path("R", "missions.R"), local = TRUE, encoding = "UTF-8")
