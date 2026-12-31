# Anatomie d'une série

**Lire et comprendre une série temporelle.**

Cette application Shiny, entièrement en français, fait partie de [DCStats](https://dcstats.org), un ensemble gratuit d'applications et de manuels pour apprendre les statistiques.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/AnatomieSerie/)
- [Consulter le manuel pédagogique](https://dcstats.org/TimeSeries/partie-1.html)

## Dans l'application

- Introduction
- Observer
- Construire
- Analyser
- Décomposer
- Saisonnalité
- Stabiliser la variance
- Anomalies
- Ruptures
- Le résidu
- Missions
- Défi

## Exécuter l'application localement

Installez R, puis les paquets nécessaires :

```r
install.packages(c("shiny", "bslib", "forecast", "seasonal", "strucchange"))
```

Depuis le dossier du dépôt :

```r
shiny::runApp()
```

## Licence

Code de l'application : GPL-3.0. Voir le fichier `LICENSE`.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
