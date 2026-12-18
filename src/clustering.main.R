# 1. Préparation des données : Centrer et réduire les variables quantitatives
donnees_quanti_propres <- na.omit(observation_quantitatives)
X_scaled <- scale(donnees_quanti_propres, center = TRUE, scale = TRUE)

# 2. Calcul de la CAH (Ward) et de la courbe du R² (K-means)
dist_individus <- dist(X_scaled, method = "euclidean")
cah_ward <- hclust(dist_individus, method = "ward.D2")

K_max <- 10
r2_valeurs <- numeric(K_max)
inertie_intra <- numeric(K_max)
n <- nrow(X_scaled)
inertie_totale <- sum(scale(X_scaled, scale = FALSE)^2) / n

set.seed(SEED)
for (k in 1:K_max) {
  km <- kmeans(X_scaled, centers = k, nstart = 25)
  inertie_intra[k] <- km$tot.withinss / n
  r2_valeurs[k] <- (km$betweenss / n) / inertie_totale
}

# Tableau 1 : Évolution du R²
tableau_r2 <- data.frame(
  K = 1:K_max,
  Inertie_Intra = round(inertie_intra, 3),
  R2 = round(r2_valeurs, 3),
  Gain_R2 = round(c(0, diff(r2_valeurs)), 3)
)

# 3. Calcul final des K-means et de l'ACP
K_CHOISI <- 3
set.seed(SEED)
modele_kmeans <- kmeans(X_scaled, centers = K_CHOISI, nstart = 25)
clusters_eleves <- modele_kmeans$cluster

# Tableau 2 : Effectifs + Moyennes réelles par cluster
effectifs <- as.numeric(table(clusters_eleves))
moyennes_reelles <- aggregate(donnees_quanti_propres, 
                              by = list(Cluster = clusters_eleves), 
                              FUN = mean)

tableau_profils <- data.frame(
  Cluster = paste0("C", moyennes_reelles$Cluster),
  Effectif = effectifs,
  round(moyennes_reelles[, -1], 1)
)
# Raccourcir légèrement les noms de colonnes pour qu'ils ne se chevauchent pas
colnames(tableau_profils) <- c("Cl.", "Eff.", "Heures_Etude", "Assiduite", 
                               "Sommeil", "Notes_Prec", "Tutorat", "Sport", "Note_Exam")

# Affichage aussi dans la console
print(tableau_r2)
print(tableau_profils)

acp <- prcomp(X_scaled, center = FALSE, scale. = FALSE)
var_expliquee <- round(100 * summary(acp)$importance[2, 1:2], 1)

# Fonction utilitaire pour dessiner un tableau propre dans une case graphique
dessiner_tableau <- function(df, titre, taille_texte = 0.85) {
  plot.new()
  plot.window(xlim = c(0, ncol(df)), ylim = c(0, nrow(df) + 1.5))
  title(main = titre, cex.main = 1.1)
  
  # Fond gris pour l'en-tête
  rect(0, nrow(df), ncol(df), nrow(df) + 1, col = "#264653", border = "white")
  for (j in 1:ncol(df)) {
    text(j - 0.5, nrow(df) + 0.5, labels = colnames(df)[j], 
         col = "white", font = 2, cex = taille_texte)
  }
  
  # Lignes du tableau avec alternance de couleurs
  for (i in 1:nrow(df)) {
    y_pos <- nrow(df) - i
    fond <- ifelse(i %% 2 == 0, "#F1FAEE", "#FFFFFF")
    rect(0, y_pos, ncol(df), y_pos + 1, col = fond, border = "gray85")
    for (j in 1:ncol(df)) {
      text(j - 0.5, y_pos + 0.5, labels = as.character(df[i, j]), 
           col = "black", cex = taille_texte)
    }
  }
}

couleurs <- c("#E63946", "#2A9D8F", "#264653", "#F4A261", "#8338EC")[1:K_CHOISI]

# Découpage en 3 lignes x 2 colonnes (les 2 premières lignes = schémas, la 3e = tableaux)
par(mfrow = c(3, 2), mar = c(4.5, 4.2, 2.5, 1), las = 1, cex.main = 1.05)

# --- LIGNE 1, GAUCHE : Dendrogramme CAH ---
arbre_epure <- cut(as.dendrogram(cah_ward), h = rev(cah_ward$height)[25])$upper
plot(arbre_epure, leaflab = "none",
     main = "1. Dendrogramme CAH (25 dernières fusions)",
     ylab = "Dissimilarité (Ward)")
hauteur_coupure <- mean(rev(cah_ward$height)[c(K_CHOISI - 1, K_CHOISI)])
abline(h = hauteur_coupure, col = "#E63946", lty = 2, lwd = 2)
legend("topright", legend = paste("Coupure K =", K_CHOISI),
       col = "#E63946", lty = 2, lwd = 2, bty = "n", cex = 0.85)

# --- LIGNE 1, DROITE : Courbe du R² ---
plot(1:K_max, r2_valeurs, type = "b", pch = 19, col = "#264653", lwd = 2,
     main = "2. Évolution du R² selon K",
     xlab = "Nombre de classes (K)", ylab = "R²",
     xaxt = "n", ylim = c(0, max(r2_valeurs) + 0.05))
axis(1, at = 1:K_max)
points(K_CHOISI, r2_valeurs[K_CHOISI], pch = 19, col = "#E63946", cex = 1.6)
grid(col = "lightgray", lty = "dotted")

# --- LIGNE 2, GAUCHE : Projection ACP ---
plot(acp$x[, 1], acp$x[, 2], col = couleurs[clusters_eleves], pch = 19, cex = 1,
     main = paste0("3. Projection ACP (K = ", K_CHOISI, " clusters)"),
     xlab = paste0("Axe 1 (", var_expliquee[1], "%)"),
     ylab = paste0("Axe 2 (", var_expliquee[2], "%)"))
abline(h = 0, v = 0, col = "gray80", lty = 2)
legend("topright", legend = paste("Cluster", 1:K_CHOISI),
       col = couleurs, pch = 19, bty = "n", cex = 0.85)

# --- LIGNE 2, DROITE : Profil moyen (centré-réduit) ---
centres <- modele_kmeans$centers
par(mar = c(5.5, 4.2, 2.5, 1)) # Marge du bas agrandie pour lire les noms entiers
matplot(t(centres), type = "b", pch = 19, lty = 1, lwd = 2, col = couleurs,
        main = "4. Profil moyen centré-réduit",
        xlab = "", ylab = "Écarts-types", xaxt = "n")
axis(1, at = 1:ncol(centres), labels = colnames(centres), las = 2, cex.axis = 0.75)
abline(h = 0, col = "gray50", lty = 2)
grid(col = "lightgray", lty = "dotted")

# --- LIGNE 3, GAUCHE : Tableau 1 (R²) ---
par(mar = c(0.5, 1, 2.5, 1))
dessiner_tableau(tableau_r2, "5. Tableau de choix de K (Inertie & R²)", taille_texte = 0.78)

# --- LIGNE 3, DROITE : Tableau 2 (Moyennes réelles par cluster) ---
dessiner_tableau(tableau_profils, "6. Moyennes réelles et effectifs par cluster", taille_texte = 0.72)

# Rétablir la configuration graphique par défaut
par(mfrow = c(1, 1), las = 0)