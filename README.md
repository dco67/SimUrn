# SimUrn — Probabilités discrètes : explorer une urne

**Tirer des billes de couleur avec ou sans remise : lois binomiale, multinomiale, hypergéométrique et hypergéométrique multivariée, probabilités conditionnelles et simulation.**

SimUrn est une application pédagogique **R/Shiny**, en français. On compose une urne (nombre de couleurs et de billes de chaque couleur), on fixe la composition recherchée et la règle de remise; l'application calcule la probabilité exacte, construit l'arbre des tirages et vérifie le résultat par simulation.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/SimUrn/)
- [Consulter le manuel pédagogique](https://dcstats.org/SimUrn/)

## Objectifs pédagogiques

- distinguer tirages avec remise (indépendants) et sans remise (dépendants);
- relier la probabilité d'une séquence ordonnée à celle d'une composition (coefficient multinomial);
- reconnaître les lois binomiale, multinomiale, hypergéométrique et hypergéométrique multivariée;
- calculer une probabilité conditionnelle et remonter du deuxième tirage au premier (théorème de Bayes);
- comparer probabilités théoriques et fréquences simulées.

## Fonctionnalités

| Onglet | Contenu |
| --- | --- |
| Introduction et théorie | Objectif, avec et sans remise, formules, espérance et variance. |
| Calculs | Composition exacte, probabilités cumulées, comparaison des deux règles de tirage. |
| Tirages successifs | Urne avant et après le premier tirage, arbre des deux tirages, probabilités conjointes et conditionnelles, tirages pas à pas. |
| Simulation | Répétition de l'expérience et comparaison avec les probabilités théoriques. |

Des situations prêtes à explorer se chargent en un clic.

## Exécuter l'application localement

```r
install.packages("shiny")
shiny::runApp("SimUrn")
```

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `Manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
