# Analyses statistiques en R

Deux questions concrètes, deux analyses documentées pas à pas, en R de base.

![Salaires moyens par catégorie et répartition des postes](figures/01-graphique_categorie-1.png)

## Ce que les données montrent

**[Un écart de salaire peut en cacher un autre](01_salaires.md)** (130 salariés)
- Les femmes gagnent en moyenne 20 % de moins que les hommes.
- 91 % de cet écart vient de la répartition des postes : 87 % des femmes sont ouvrières ou employées, contre 73 % des hommes.
- À catégorie et âge égaux, aucun écart n'est démontré (0,5 k€, p = 0,68).

**[Peut-on prédire la note d'un vin à partir de sa chimie ?](02_vins.md)** (6 497 vins, dont 1 177 doublons retirés)
- Onze mesures de laboratoire et la couleur expliquent environ 30 % de la variation des notes (R² = 0,31 en validation croisée).
- L'alcool est la mesure la plus liée à la note (corrélation de 0,47).
- Pour repérer les bons vins, le modèle classe bien (AUC = 0,85), mais au seuil habituel il n'en retrouve que 35 %.

## Méthodes utilisées

Statistiques descriptives, règle de Tukey, corrélation, standardisation, régression linéaire multiple, intervalles de
confiance, colinéarité (VIF), régression logistique, séparation apprentissage/test, validation croisée, courbe ROC (AUC).

## Relancer les analyses

1. Installer [R](https://cran.r-project.org/) et [RStudio](https://docs.posit.co/ide/user/download.html).
2. Dans RStudio : `install.packages("rmarkdown")`.
3. Ouvrir `02_vins.Rmd`, puis cliquer sur **Knit**. `01_salaires.Rmd` demande un fichier de TP que je ne peux pas
   redistribuer (voir [donnees/LISEZMOI.md](donnees/LISEZMOI.md)) ; ses résultats sont visibles dans [01_salaires.md](01_salaires.md).

Tests des fonctions : `Rscript tests/test_fonctions.R`

## Organisation

| Élément | Rôle |
|---|---|
| `01_salaires.Rmd`, `02_vins.Rmd` | Les analyses : texte, code et graphiques |
| `01_salaires.md`, `02_vins.md` | Les mêmes, déjà exécutées, lisibles sur GitHub |
| `R/fonctions.R` | Fonctions communes : résumé, valeurs atypiques, VIF, AUC, erreurs |
| `tests/` | Vérification de ces fonctions sur des cas calculés à la main |

## Suite possible

Comparer la régression à une forêt aléatoire, et traiter la note comme une variable ordonnée.

## À propos

Projet de Stanley GBAGUIDI, élève ingénieur en informatique à CY Tech. Point de départ : les TP de Data exploration de
1re année, approfondis et documentés avec l'aide d'un assistant IA (Claude).

Code sous licence MIT. Données sur les vins : Cortez et al. (2009), licence CC BY 4.0.

---

**In English.** Two documented analyses in base R. (1) A 20% gender pay gap in a 130-person dataset is mostly (91%) explained
by who holds which job; no gap is demonstrated at equal job category and age. (2) Chemistry explains about 30% of wine
ratings (cross-validated R² = 0.31), after removing 1,177 duplicate rows that would have inflated the results.
