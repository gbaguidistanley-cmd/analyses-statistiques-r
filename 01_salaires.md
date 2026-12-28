Un écart de salaire peut en cacher un autre
================
Stanley GBAGUIDI

**Question.** Dans cette entreprise, les femmes gagnent en moyenne moins
que les hommes. Est-ce encore vrai quand on compare des personnes qui
occupent le même type de poste ?

## 1. Les données

Le fichier décrit 130 salariés : sexe, salaire annuel (en milliers
d’euros), catégorie, âge et établissement.

``` r
salaires <- read.table("donnees/SalariesData.csv", header = TRUE, sep = ";", dec = ".")
salaires$Categorie <- factor(salaires$Categorie, levels = c("OE", "CM", "CS"),
                             labels = c("Ouvrier ou employé", "Cadre moyen", "Cadre supérieur"))
salaires$Sexe <- factor(salaires$Sexe, levels = c("F", "H"), labels = c("Femmes", "Hommes"))
str(salaires)
```

    #> 'data.frame':    130 obs. of  5 variables:
    #>  $ Sexe         : Factor w/ 2 levels "Femmes","Hommes": 2 1 2 2 2 2 2 2 1 2 ...
    #>  $ Salaire      : int  140 120 118 117 117 115 115 114 113 95 ...
    #>  $ Categorie    : Factor w/ 3 levels "Ouvrier ou employé",..: 3 3 3 3 3 3 3 3 3 3 ...
    #>  $ Age          : int  58 55 50 44 45 42 51 58 59 59 ...
    #>  $ Etablissement: chr  "A" "A" "C" "C" ...

``` r
sum(is.na(salaires))
```

    #> [1] 0

## 2. La moyenne raconte mal les salaires

``` r
round(resume_quanti(salaires$Salaire), 1)
```

    #>          n    moyenne    mediane ecart_type        min         Q1         Q3 
    #>      130.0       32.0       23.0       26.1       18.0       21.0       26.0 
    #>        max 
    #>      140.0

``` r
quantile(salaires$Salaire, c(0.1, 0.9))
```

    #>  10%  90% 
    #> 18.0 55.1

<img src="figures/01-distribution-1.png" alt="Histogramme des salaires, très étalé vers la droite, avec la médiane et la moyenne"  />

La moyenne (32,0 k€) dépasse nettement la médiane (23 k€). Quelques
salaires très élevés tirent la moyenne vers le haut : pour décrire un
salarié « typique », la médiane est plus honnête.

## 3. L’écart brut entre femmes et hommes

``` r
moyennes <- tapply(salaires$Salaire, salaires$Sexe, mean)
ecart_brut <- unname(moyennes["Femmes"] / moyennes["Hommes"] - 1)
round(moyennes, 1)
```

    #> Femmes Hommes 
    #>   27.4   34.0

En moyenne, les femmes gagnent **20 % de moins** que les hommes.

## 4. L’écart à poste comparable

``` r
round(tapply(salaires$Salaire, list(salaires$Categorie, salaires$Sexe), mean), 1)
```

    #>                    Femmes Hommes
    #> Ouvrier ou employé   20.6   22.3
    #> Cadre moyen          44.0   40.9
    #> Cadre supérieur     116.5  116.4

``` r
structure_postes <- prop.table(table(salaires$Categorie, salaires$Sexe), margin = 2)
round(100 * structure_postes)
```

    #>                     
    #>                      Femmes Hommes
    #>   Ouvrier ou employé     87     73
    #>   Cadre moyen             8     19
    #>   Cadre supérieur         5      9

<img src="figures/01-graphique_categorie-1.png" alt="À gauche, salaires moyens par catégorie et par sexe, presque égaux. À droite, répartition des femmes et des hommes entre les catégories"  />

À l’intérieur d’une catégorie, les salaires moyens sont proches. En
revanche, 87 % des femmes sont ouvrières ou employées, contre 73 % des
hommes.

**Quelle part de l’écart vient de cette répartition ?** On calcule le
salaire moyen qu’auraient les femmes si elles étaient réparties entre
les catégories comme les hommes, en gardant leurs salaires actuels dans
chaque catégorie.

``` r
par_cat <- tapply(salaires$Salaire, list(salaires$Categorie, salaires$Sexe), mean)
femmes_repartition_hommes <- sum(par_cat[, "Femmes"] * structure_postes[, "Hommes"])
part_expliquee <- unname((femmes_repartition_hommes - moyennes["Femmes"]) / (moyennes["Hommes"] - moyennes["Femmes"]))
c(femmes_a_repartition_egale = round(femmes_repartition_hommes, 1), hommes = round(unname(moyennes["Hommes"]), 1),
  part_expliquee = round(part_expliquee, 2))
```

    #> femmes_a_repartition_egale                     hommes 
    #>                      33.40                      34.00 
    #>             part_expliquee 
    #>                       0.91

La répartition des postes explique **91 % de l’écart brut**.

## 5. Vérification par une régression

La régression compare les salaires à catégorie et âge égaux.

``` r
modele <- lm(Salaire ~ Categorie + Age + Sexe, data = salaires)
round(summary(modele)$coefficients, 3)
```

    #>                          Estimate Std. Error t value Pr(>|t|)
    #> (Intercept)                17.918      1.774  10.098    0.000
    #> CategorieCadre moyen       17.513      1.704  10.279    0.000
    #> CategorieCadre supérieur   91.772      2.324  39.494    0.000
    #> Age                         0.121      0.059   2.046    0.043
    #> SexeHommes                  0.479      1.144   0.419    0.676

``` r
round(summary(modele)$r.squared, 3)
```

    #> [1] 0.954

``` r
round(confint(modele)["SexeHommes", ], 2)
```

    #>  2.5 % 97.5 % 
    #>  -1.79   2.74

À catégorie et âge égaux, l’écart estimé n’est plus que de 0,5 k€, avec
un intervalle de confiance à 95 % de -1,8 à 2,7 k€. Il contient zéro (p
= 0,68) : ces données ne permettent pas de conclure à un écart à poste
comparable.

## 6. Ce qu’il faut retenir

- L’écart brut de 20 % vient surtout de **l’accès aux postes de cadre**,
  pas d’un salaire différent pour un même poste.
- Cela ne prouve pas l’absence d’inégalité : la question se déplace vers
  le recrutement et les promotions.
- **Limites :** 130 salariés seulement, dont 2 femmes cadres supérieures
  ; ni le diplôme, ni l’ancienneté, ni le temps de travail ne sont
  connus ; il s’agit d’un jeu de données d’exercice.
