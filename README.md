# SimJohnson — Le système de distributions de Johnson

**Transformer une loi normale pour obtenir presque n'importe quelle asymétrie et n'importe quel aplatissement.**

SimJohnson est une application pédagogique **R/Shiny**, en français. Le système de Johnson transforme une variable normale standard à l'aide de quatre paramètres. On les règle au curseur et l'on voit la distribution changer de forme, puis on génère des données pour comparer leurs statistiques aux valeurs théoriques.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/simJohnson/)
- [Consulter le manuel pédagogique](https://dcstats.org/simJohnson/)

## Fonctionnalités

- quatre paramètres : γ (asymétrie), δ (importance de l'asymétrie ou de l'aplatissement), ξ (position) et λ (échelle);
- quatre familles : SN (symétrique), SL (lognormale, asymétrie positive), SU (non bornée) et SB (bornée);
- graphiques de la distribution théorique et des données générées;
- statistiques des données générées comparées aux paramètres théoriques, avec téléchargement des données.

Utile pour simuler des données non normales dans une étude de robustesse.

## Exécuter l'application localement

```r
install.packages(c("shiny", "shinyWidgets", "ggplot2", "DT", "SuppDists"))
shiny::runApp("SimJohnson")
```

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
