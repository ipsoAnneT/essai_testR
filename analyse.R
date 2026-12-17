# Petit exemple d'analyse en R
# - génère des données simulées (taille et poids de 100 personnes)
# - calcule quelques statistiques
# - ajuste une régression linéaire
# - enregistre un graphique dans graphique.png
#
# Lancer avec : Rscript analyse.R

set.seed(42)  # pour obtenir toujours les mêmes données

# 1. Données simulées
n <- 100
taille <- round(rnorm(n, mean = 170, sd = 10), 1)              # en cm
poids  <- round(0.9 * taille - 85 + rnorm(n, sd = 7), 1)        # en kg
donnees <- data.frame(taille, poids)

# 2. Statistiques descriptives
cat("=== Aperçu des données ===\n")
print(head(donnees))

cat("\n=== Résumé ===\n")
print(summary(donnees))

cat("\nCorrélation taille / poids :", round(cor(taille, poids), 3), "\n")

# 3. Régression linéaire : poids en fonction de la taille
modele <- lm(poids ~ taille, data = donnees)
cat("\n=== Régression linéaire ===\n")
print(summary(modele)$coefficients)
cat("R² :", round(summary(modele)$r.squared, 3), "\n")

# 4. Graphique
png("graphique.png", width = 800, height = 600)
plot(donnees$taille, donnees$poids,
     pch = 19, col = "steelblue",
     xlab = "Taille (cm)", ylab = "Poids (kg)",
     main = "Poids en fonction de la taille (données simulées)")
abline(modele, col = "firebrick", lwd = 2)
legend("topleft", legend = "Droite de régression",
       col = "firebrick", lwd = 2, bty = "n")
dev.off()

cat("\nGraphique enregistré dans graphique.png\n")
