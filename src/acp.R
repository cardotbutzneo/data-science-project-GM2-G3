library(FactoMineR)

head(observations)
str(observations)

# Définition des variables quantitatives à étudier
vars_a_etudier <- c("Hours_Studied", "Attendance", "Sleep_Hours", "Previous_Scores", "Tutoring_Sessions", "Exam_Score")

# Nuage de points par paires
pairs(observations[, vars_a_etudier]) 

# Réalisation de l'ACP sur les observations
ACP <- PCA(observations[, vars_a_etudier], scale.unit = TRUE, ncp = 4, graph = TRUE, axes = c(1, 2))

# Afficher le diagramme des valeurs propres, le pourcentage de variance et le pourcentage cumulé
ACP$eig

# Tracer le diagramme des pourcentages de variance par axe (éboulis des valeurs propres)
barplot(ACP$eig[, 2], main = "Pourcentage de variance par axe", ylab = "Pourcentage (%)", col = c("#E3A15C", "#7FA7CF", "#2F5F8F"))

# Afficher pourcentage de la representation (projection) d'une variable sur les axes principaux
round(ACP$var$cos2, 3)

# Afficher les contributions des variables à la construction des axes
round(ACP$var$contrib, 3)

# Afficher la qualité de représentation (cos²) des individus (les 5 premières lignes par exemple)
round(ACP$ind$cos2[1:5, ], 3)

# Afficher les contributions des individus pour identifier les élèves atypiques (outliers)
sort(ACP$ind$contrib[, 1], decreasing = TRUE)
