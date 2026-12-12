# Projet Gluglu™ : Mange la RAM jusqu'à ce qu'il n'y en ai plus (plus maintenant, merci l'opti)

**Version simplifiée de grep permettant de reconnaître un mot par une expression régulière.**

### Compilation

Compiler le programme avec `ocamlc main.ml -o mygrep`.

### Utilisation

`./mygrep regexp [fichier]`
avec `regexp` l'expression régulière en notation infixe (notation naturelle, les espaces sont considérés comme des caractères), les opérateurs doivent être explicités à l'exception de la concaténation qui est implicite :

- `|` pour l'union
- `*` pour répéter autant de fois qu'on veut (y compris zéro fois)
- `?` pour répéter zéro ou une fois
- `.` pour remplacer n'importe quel caractère

et `[fichier]` un fichier texte éventuel dans lequel rechercher un mot.
Si le fichier n'est pas fourni, les mots à reconnaître doivent être passés dans l'entrée standard.

Le programme va alors être exécuté ligne par ligne, et affichera les lignes qui contiennent un/des morceau(x) de texte qui satisfait/satisfont la regexp, affichés en rouge (même affichage que pour grep).

### ⚠️ Attention, warning, achtung : Note concernant la complexité de l'algorithme

Le choix qui a été fait est de déterminiser l'automate de Glushkov, ce qui permet de reconnaître un mot en temps linéaire une fois l'automate déterminisé, mais l'étape de déterminisation est dans le pire cas exponentielle en la taille de la regexp, en temps et en espace. Cela peut mener à une attente initiale longue et à une forte consommation de la mémoire pour les regexp longues, mais dans l'immense majorité des cas l'optimisation permet un temps de traitement largement raisonnable.

De plus, afin de pouvoir tester la regexp sur des morceaux de mots  seulement, à la manière de grep, le test d'appartenance au langage est effectué une fois pour chaque caractère dans le pire cas, ce qui peut donner un temps de recherche long (environ 2 secondes sur le ficher francais.txt).
