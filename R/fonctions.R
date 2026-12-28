# Fonctions utilisées dans les deux analyses.
# Tout est en R de base : aucune bibliothèque à installer.

# Couleurs communes aux graphiques
COULEURS <- c(bleu = "#0B6E99", gris = "#9AA5B1", rouge = "#8C2F39", blanc = "#C9A227", encre = "#1F2933")

# Écrit un nombre à la française : 1234.5 -> "1 234,5"
fmt <- function(x, decimales = 1) {
  trimws(format(round(x, decimales), nsmall = decimales, decimal.mark = ",", big.mark = " "))
}

# Résumé d'une variable quantitative : position et dispersion
resume_quanti <- function(x) {
  x <- x[!is.na(x)]
  c(n = length(x), moyenne = mean(x), mediane = median(x), ecart_type = sd(x),
    min = min(x), Q1 = unname(quantile(x, 0.25)), Q3 = unname(quantile(x, 0.75)), max = max(x))
}

# Règle de Tukey : une valeur est atypique si elle sort de [Q1 - 1,5 IQR ; Q3 + 1,5 IQR]
est_atypique <- function(x) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  marge <- 1.5 * (q[2] - q[1])
  x < q[1] - marge | x > q[2] + marge
}

# Erreur quadratique moyenne et erreur absolue moyenne d'une prévision
rmse <- function(reel, prevu) sqrt(mean((reel - prevu)^2))
mae  <- function(reel, prevu) mean(abs(reel - prevu))

# R² calculé sur des données que le modèle n'a pas vues
r2_test <- function(reel, prevu, moyenne_apprentissage) {
  1 - sum((reel - prevu)^2) / sum((reel - moyenne_apprentissage)^2)
}

# Facteur d'inflation de la variance : au-delà de 5 à 10, une variable est
# presque entièrement expliquée par les autres (colinéarité)
vif <- function(donnees) {
  sapply(names(donnees), function(v) {
    autres <- setdiff(names(donnees), v)
    r2 <- summary(lm(reformulate(sprintf("`%s`", autres), sprintf("`%s`", v)), data = donnees))$r.squared
    1 / (1 - r2)
  })
}

# Aire sous la courbe ROC : probabilité qu'un cas positif ait un score plus élevé
# qu'un cas négatif (0,5 = hasard, 1 = parfait). Calcul par les rangs.
auc <- function(positif, score) {
  r <- rank(score)
  n1 <- sum(positif); n0 <- sum(!positif)
  (sum(r[positif]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
