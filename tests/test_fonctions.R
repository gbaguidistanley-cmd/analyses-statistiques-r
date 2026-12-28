# Lancer depuis la racine du projet : Rscript tests/test_fonctions.R
source("R/fonctions.R")
proche <- function(a, b, tol = 1e-9) all(abs(a - b) < tol)

# Mise en forme française
stopifnot(fmt(1234.5) == "1 234,5", fmt(0.456, 2) == "0,46", fmt(20, 0) == "20")

# Résumé : valeurs calculées à la main
r <- resume_quanti(c(1, 2, 3, 4, 100, NA))
stopifnot(r["n"] == 5, r["moyenne"] == 22, r["mediane"] == 3, r["max"] == 100)

# Règle de Tukey : seul 100 est atypique
stopifnot(identical(which(est_atypique(c(1, 2, 3, 4, 100))), 5L), !any(est_atypique(1:10)))

# Erreurs de prévision
stopifnot(proche(rmse(c(1, 2, 3), c(1, 2, 5)), sqrt(4 / 3)), proche(mae(c(1, 2, 3), c(1, 2, 5)), 2 / 3))
stopifnot(proche(r2_test(c(1, 2, 3), c(1, 2, 3), 2), 1), proche(r2_test(c(1, 2, 3), c(2, 2, 2), 2), 0))

# VIF : proche de 1 pour des variables indépendantes, énorme pour des variables liées
set.seed(1); a <- rnorm(500); b <- rnorm(500)
stopifnot(all(vif(data.frame(a, b)) < 1.05), vif(data.frame(a, b, c = a + b + rnorm(500, sd = 0.01)))["c"] > 1000)

# AUC : séparation parfaite, inversée, puis cas calculé à la main (3 paires gagnées sur 4)
stopifnot(auc(c(FALSE, FALSE, TRUE, TRUE), 1:4) == 1, auc(c(TRUE, TRUE, FALSE, FALSE), 1:4) == 0)
stopifnot(auc(c(FALSE, TRUE, FALSE, TRUE), 1:4) == 0.75)

cat("Tous les tests sont passés.\n")
