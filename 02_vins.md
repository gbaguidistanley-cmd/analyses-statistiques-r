Peut-on prédire la note d’un vin à partir de sa chimie ?
================
Stanley GBAGUIDI

**Question.** Des dégustateurs ont noté des vins portugais « Vinho Verde
». Onze mesures de laboratoire suffisent-elles à retrouver leur note ?

## 1. Les données

``` r
vins <- read.table("donnees/WineQuality.csv", header = TRUE, sep = ";", dec = ".")
dim(vins)
```

    #> [1] 6497   13

``` r
sum(is.na(vins))
```

    #> [1] 0

``` r
sum(duplicated(vins))
```

    #> [1] 1177

Le fichier contient 6 497 vins, sans valeur manquante, mais **1 177
lignes sont des copies exactes** d’une autre. On les retire : sinon, le
même vin pourrait servir à la fois à construire le modèle et à le
tester, et le résultat serait trop flatteur.

``` r
vins <- unique(vins)
vins$color <- factor(vins$color, levels = c(0, 1), labels = c("Blanc", "Rouge"))
table(vins$color)
```

    #> 
    #> Blanc Rouge 
    #>  3961  1359

## 2. Les notes

``` r
round(resume_quanti(vins$quality), 2)
```

    #>          n    moyenne    mediane ecart_type        min         Q1         Q3 
    #>    5320.00       5.80       6.00       0.88       3.00       5.00       6.00 
    #>        max 
    #>       9.00

``` r
round(100 * prop.table(table(vins$quality)), 1)
```

    #> 
    #>    3    4    5    6    7    8    9 
    #>  0.6  3.9 32.9 43.7 16.1  2.8  0.1

<img src="figures/02-graphique_notes-1.png" alt="Diagramme en barres du nombre de vins par note, séparé entre vins blancs et rouges"  />

Les notes extrêmes sont très rares : seulement 5 vins ont au moins 9. Un
modèle apprendra donc mal à les reconnaître.

## 3. Valeurs atypiques

``` r
mesures <- names(vins)[1:11]
part_atypique <- sapply(vins[mesures], function(x) 100 * mean(est_atypique(x)))
round(sort(part_atypique, decreasing = TRUE), 1)
```

    #>        fixed.acidity     volatile.acidity            chlorides 
    #>                  5.7                  5.2                  4.5 
    #>            sulphates          citric.acid       residual.sugar 
    #>                  3.1                  2.7                  2.7 
    #>                   pH  free.sulfur.dioxide total.sulfur.dioxide 
    #>                  0.9                  0.8                  0.2 
    #>              density              alcohol 
    #>                  0.1                  0.0

La règle de Tukey signale jusqu’à 6 % de valeurs atypiques selon la
mesure. Rien n’indique des erreurs de saisie : ce sont des vins
inhabituels, donc on les garde.

## 4. Quelles mesures vont avec la note ?

``` r
correlations <- sort(cor(vins[mesures], vins$quality)[, 1])
round(correlations, 2)
```

    #>              density     volatile.acidity            chlorides 
    #>                -0.33                -0.27                -0.20 
    #>        fixed.acidity       residual.sugar total.sulfur.dioxide 
    #>                -0.08                -0.06                -0.05 
    #>                   pH            sulphates  free.sulfur.dioxide 
    #>                 0.04                 0.04                 0.05 
    #>          citric.acid              alcohol 
    #>                 0.10                 0.47

<img src="figures/02-graphique_correlations-1.png" alt="Corrélation de chaque mesure avec la note : l'alcool arrive en tête, la densité et l'acidité volatile sont négatives"  />

L’alcool a la corrélation la plus forte (0,47), ce qui reste modéré. Une
corrélation n’est pas une cause : ajouter de l’alcool ne rendrait pas un
vin meilleur.

## 5. Régression linéaire

On construit les modèles sur 80 % des vins et on les juge sur les 20 %
restants, qu’ils n’ont jamais vus.

``` r
set.seed(2026)
apprentissage <- sample(nrow(vins), size = round(0.8 * nrow(vins)))
train <- vins[apprentissage, ]
test  <- vins[-apprentissage, ]
c(apprentissage = nrow(train), test = nrow(test))
```

    #> apprentissage          test 
    #>          4256          1064

``` r
modele_alcool  <- lm(quality ~ alcohol, data = train)
modele_complet <- lm(quality ~ ., data = train)

evaluer <- function(prevision) c(R2 = r2_test(test$quality, prevision, mean(train$quality)),
                                 RMSE = rmse(test$quality, prevision), MAE = mae(test$quality, prevision))
resultats <- rbind("Moyenne (référence)" = evaluer(rep(mean(train$quality), nrow(test))),
                   "Alcool seul"         = evaluer(predict(modele_alcool, test)),
                   "Toutes les mesures et la couleur" = evaluer(predict(modele_complet, test)))
round(resultats, 3)
```

    #>                                     R2  RMSE   MAE
    #> Moyenne (référence)              0.000 0.880 0.701
    #> Alcool seul                      0.265 0.755 0.600
    #> Toutes les mesures et la couleur 0.350 0.710 0.553

Avec toutes les mesures, le modèle explique **35 % de la variation des
notes**, et se trompe en moyenne de 0,55 point. Répondre toujours la
moyenne donnerait 0,70 point d’erreur : le gain existe, mais il est
modeste.

**Et si ce découpage était un coup de chance ?** On recommence dix fois,
chaque vin servant une fois de test (validation croisée).

``` r
set.seed(2026)
part <- sample(rep(1:10, length.out = nrow(vins)))
r2_parts <- sapply(1:10, function(k) {
  m <- lm(quality ~ ., data = vins[part != k, ])
  r2_test(vins$quality[part == k], predict(m, vins[part == k, ]), mean(vins$quality[part != k]))
})
round(c(moyenne = mean(r2_parts), min = min(r2_parts), max = max(r2_parts)), 2)
```

    #> moyenne     min     max 
    #>    0.31    0.26    0.34

Le découpage de départ était un peu favorable : le résultat à retenir
est un R² d’environ **0,31**.

<img src="figures/02-residus-1.png" alt="À gauche, notes prévues contre notes réelles. À droite, distribution des erreurs de prévision"  />

**Peut-on lire chaque coefficient séparément ?** Pas toujours :
certaines mesures se répètent entre elles.

``` r
round(sort(vif(train[mesures]), decreasing = TRUE)[1:4], 1)
```

    #>        density residual.sugar  fixed.acidity        alcohol 
    #>           14.5            6.3            4.7            4.4

La densité se déduit presque entièrement des autres mesures, surtout du
sucre et de l’alcool (facteur d’inflation de 14). Son coefficient n’a
donc pas de sens pris seul, même si la prévision globale reste valable.

## 6. Reconnaître un bon vin

Question plus utile en pratique : ce vin aura-t-il au moins 7 ? On
utilise une régression logistique.

``` r
train$bon <- train$quality >= 7
test$bon  <- test$quality >= 7
modele_bon <- glm(bon ~ . - quality, data = train, family = binomial)
score <- predict(modele_bon, test, type = "response")

seuil <- 0.5
table(prevu = ifelse(score >= seuil, "Bon", "Ordinaire"), reel = ifelse(test$bon, "Bon", "Ordinaire"))
```

    #>            reel
    #> prevu       Bon Ordinaire
    #>   Bon        70        28
    #>   Ordinaire 131       835

``` r
precision <- sum(score >= seuil & test$bon) / sum(score >= seuil)
rappel    <- sum(score >= seuil & test$bon) / sum(test$bon)
exactitude <- mean((score >= seuil) == test$bon)
reference  <- mean(!test$bon)
round(c(exactitude = exactitude, reference = reference, precision = precision, rappel = rappel, AUC = auc(test$bon, score)), 3)
```

    #> exactitude  reference  precision     rappel        AUC 
    #>      0.851      0.811      0.714      0.348      0.852

L’exactitude (85 %) paraît bonne, mais répondre toujours « ordinaire »
donnerait déjà 81 %. Le chiffre honnête est le rappel : au seuil de 50
%, le modèle ne retrouve que **35 % des bons vins**. Il classe tout de
même bien les vins entre eux (AUC de 0,85), donc un seuil plus bas en
retrouverait davantage, avec plus de fausses alertes :

``` r
t(sapply(c(0.5, 0.35, 0.2), function(s) round(c(seuil = s, precision = sum(score >= s & test$bon) / sum(score >= s),
                                                rappel = sum(score >= s & test$bon) / sum(test$bon)), 2)))
```

    #>      seuil precision rappel
    #> [1,]  0.50      0.71   0.35
    #> [2,]  0.35      0.55   0.55
    #> [3,]  0.20      0.44   0.80

## 7. Ce qu’il faut retenir

- La chimie explique **environ 30 %** de la variation des notes : le
  goût ne se résume pas à onze mesures.
- **Trois pièges évités :** les doublons, l’évaluation sur les données
  d’apprentissage, et une exactitude flatteuse sur des classes
  déséquilibrées.
- **Limites :** un seul type de vin, des notes concentrées sur 5 et 6,
  et des modèles linéaires. Une forêt aléatoire serait la prochaine
  étape logique.

## Source

P. Cortez, A. Cerdeira, F. Almeida, T. Matos, J. Reis. *Modeling wine
preferences by data mining from physicochemical properties*. Decision
Support Systems, 47(4), 547-553, 2009. Données : UCI Machine Learning
Repository, <https://doi.org/10.24432/C56S3T>, licence CC BY 4.0.
