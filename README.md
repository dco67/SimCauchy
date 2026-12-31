# SimCauchy — La distribution de Cauchy

**Découvrir la distribution de Cauchy, une loi en cloche sans moyenne ni variance : présentation, simulation, calcul de probabilités et de quantiles.**

SimCauchy est une application pédagogique **R/Shiny**, en français. On règle le paramètre de localisation x₀ (la médiane) et le paramètre d'échelle γ, puis on simule des observations ou calcule des probabilités et des rangs centiles. Des exercices appliqués complètent l'application.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/SimCauchy/)

## Fonctionnalités

- **Introduction** : densité, fonction de répartition et fonction quantile; rôle des paramètres; lien avec la loi de Student à un degré de liberté;
- **Simuler** : génération d'observations, avec téléchargement;
- **Calcul** : probabilité associée à une valeur de X, valeur associée à un rang centile;
- **Exercices** : problèmes appliqués (durée de vie de batteries, temps de réponse), avec solutions.

## Exécuter l'application localement

```r
install.packages(c("shiny", "shinyWidgets", "ggplot2", "DT", "latex2exp", "pracma"))
shiny::runApp("SimCauchy")
```

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
