### Analyse bivariée : facteurs sociaux et réussite scolaire
#
# Question : le revenu de la famille, l'implication des parents et l'accès
# aux ressources ont-ils un lien avec la note à l'examen (Exam_Score) ?
#
# Outils utilisés : boxplots, effectifs, fréquences, mode et diagrammes en barres.
#
# Plan :
#   1. Préparation des variables
#   2. Facteur social x note : statistiques par groupe + boxplots
#   3. Facteur social x niveau de note : effectifs, fréquences, mode + diagramme en barres
#   4. Facteurs sociaux entre eux : effectifs, fréquences, mode + diagrammes en barres


### 0. Chargement des données et des fonctions du projet

# main.R tire les 200 élèves au hasard (seed 42) et crée le tableau "observations".
# On ne le relance que s'il n'a pas déjà été exécuté.
if (!exists("observations")) {
  source("src/main.R")
}
# graphique.R contient la fonction sauvegarder_graphique() (affiche + enregistre en PNG)
if (!exists("sauvegarder_graphique")) {
  source("src/graphique.R")
}

# Affiche un graphique dans RStudio et l'enregistre dans plots/.
# Si le panneau Plots de RStudio est trop petit ("figure margins too large"),
# on n'arrête pas le script : on enregistre quand même le graphique en PNG.
sauver = function(nom_fichier, fonction_trace) {
  tryCatch(
    sauvegarder_graphique(nom_fichier, fonction_trace),
    error = function(e) {
      message("Panneau Plots trop petit pour afficher ", nom_fichier,
              " : agrandis-le pour le voir. Le fichier est quand même enregistré dans ", SAVE_DIR, "/")
      if (!dir.exists(SAVE_DIR)) dir.create(SAVE_DIR, recursive = TRUE)
      png(file.path(SAVE_DIR, nom_fichier), width = 1200, height = 800, res = 120)
      fonction_trace()
      dev.off()
    }
  )
}

# Mode : la valeur la plus fréquente (s'il y a égalité, on garde la première)
mode_valeur = function(x) {
  effectifs = table(x)
  return(names(effectifs)[which.max(effectifs)])
}


### 1. Préparation des variables

NIVEAUX = c("Low", "Medium", "High")
FACTEURS_SOCIAUX = c("Access_to_Resources", "Parental_Involvement", "Family_Income")
COULEURS = c("#E3A15C", "#7FA7CF", "#2F5F8F") # Low, Medium, High

# Dans le fichier, les modalités sont du texte. Sans précision, R les trierait par
# ordre alphabétique (High, Low, Medium). On en fait donc des facteurs ORDONNÉS
# (Low < Medium < High), pour que les tableaux et les graphiques respectent l'ordre naturel.
social = observations
for (variable in FACTEURS_SOCIAUX) {
  social[[variable]] = factor(social[[variable]], levels = NIVEAUX, ordered = TRUE)
}

# On découpe aussi la note en 3 niveaux, à partir des quartiles de l'échantillon
# (Q1 = 65, Q3 = 70) :
#   - "Faible" : 64 ou moins  -> le quart des élèves avec les notes les plus basses
#   - "Moyen"  : de 65 à 69   -> la moitié du milieu
#   - "Bon"    : 70 ou plus   -> le quart des meilleurs élèves
NIVEAUX_NOTE = c("Faible", "Moyen", "Bon")
social$niveau_note = cut(social$Exam_Score, breaks = c(-Inf, 64, 69, Inf), labels = NIVEAUX_NOTE)
COULEURS_NOTE = c("#D9534F", "#DDDDDD", "#4A9D5B") # rouge, gris, vert


### 2. Facteur social x note : statistiques par groupe + boxplots

statistiques_par_groupe = function(facteur) {
  x = social[[facteur]]   # facteur social (Low / Medium / High)
  y = social$Exam_Score   # note à l'examen
  data.frame(
    modalite = NIVEAUX,
    effectif = as.vector(table(x)),
    moyenne  = round(as.vector(tapply(y, x, mean)), 2),
    mediane  = as.vector(tapply(y, x, median)),
    Q1       = as.vector(tapply(y, x, quantile, 0.25)),
    Q3       = as.vector(tapply(y, x, quantile, 0.75)),
    mode     = as.vector(tapply(y, x, mode_valeur)),        # la note la plus fréquente
    ecart_type = round(as.vector(tapply(y, x, sd)), 2)
  )
}

for (facteur in FACTEURS_SOCIAUX) {
  cat("\n=== Exam_Score selon", facteur, "===\n")
  print(statistiques_par_groupe(facteur), row.names = FALSE)
}

sauver("bivariee_social_boxplots.png", function() {
  par(mfrow = c(1, 3),                # 3 graphiques côte à côte
      mar = c(5, 4, 3, 1))            # marges réduites (bas, gauche, haut, droite)
  for (facteur in FACTEURS_SOCIAUX) {
    x = social[[facteur]]
    boxplot(
      social$Exam_Score ~ x,
      main = facteur,
      xlab = "",
      ylab = "Exam_Score",
      ylim = c(55, 82),               # même échelle pour pouvoir comparer les 3 graphiques
      col  = COULEURS
    )
    # Moyenne de chaque groupe (losange rouge)
    points(1:3, tapply(social$Exam_Score, x, mean), pch = 18, col = "red", cex = 2)
  }
  par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1) # on remet les réglages par défaut
})


### 3. Facteur social x niveau de note : effectifs, fréquences, mode

for (facteur in FACTEURS_SOCIAUX) {
  effectifs = table(social[[facteur]], social$niveau_note, dnn = c(facteur, "niveau_note"))
  frequences = round(prop.table(effectifs, 1) * 100, 1) # % par ligne : chaque ligne fait 100 %
  modes = apply(effectifs, 1, function(ligne) names(ligne)[which.max(ligne)]) # niveau le plus fréquent

  cat("\n===", facteur, "x niveau de note ===\n")
  cat("Effectifs :\n");          print(effectifs)
  cat("Fréquences (% par ligne) :\n"); print(frequences)
  cat("Mode de chaque groupe :", paste(NIVEAUX, "=", modes, collapse = " | "), "\n")
}

# Diagramme en barres empilées : pour chaque groupe, la répartition des élèves
# entre note faible / moyenne / bonne (en % du groupe)
sauver("bivariee_social_niveaux_notes.png", function() {
  par(mfrow = c(1, 3), mar = c(5, 4, 3, 1))
  for (facteur in FACTEURS_SOCIAUX) {
    frequences = prop.table(table(social[[facteur]], social$niveau_note), 1) * 100
    positions = barplot(
      t(frequences),                  # une barre par modalité, empilée selon le niveau de note
      col = COULEURS_NOTE,
      main = facteur,
      ylab = "% des eleves du groupe",
      ylim = c(0, 115),               # de la place au-dessus pour la légende
      border = "white"
    )
    # On écrit les % de notes faibles (en bas) et de bonnes notes (en haut) sur les barres
    text(positions, frequences[, "Faible"] / 2, paste0(round(frequences[, "Faible"]), "%"), col = "white", font = 2)
    text(positions, 100 - frequences[, "Bon"] / 2, paste0(round(frequences[, "Bon"]), "%"), col = "white", font = 2)
    legend("top", legend = c("Faible (<= 64)", "Moyen", "Bon (>= 70)"), fill = COULEURS_NOTE,
           horiz = TRUE, bty = "n", cex = 0.8, border = "white")
  }
  par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
})


### 4. Facteurs sociaux entre eux : effectifs, fréquences, mode
#
# Si, par exemple, les familles riches avaient aussi plus de ressources, l'effet des
# ressources sur la note pourrait en réalité venir du revenu. On croise donc les facteurs 2 à 2.
# S'ils ne sont pas liés, la répartition (en %) est à peu près la même dans chaque ligne.

paires = combn(FACTEURS_SOCIAUX, 2, simplify = FALSE) # les 3 paires possibles

for (p in paires) {
  effectifs = table(social[[p[1]]], social[[p[2]]], dnn = c(p[1], p[2]))
  frequences = round(prop.table(effectifs, 1) * 100, 1)
  modes = apply(effectifs, 1, function(ligne) names(ligne)[which.max(ligne)])

  cat("\n===", p[1], "x", p[2], "===\n")
  cat("Effectifs :\n");          print(effectifs)
  cat("Fréquences (% par ligne) :\n"); print(frequences)
  cat("Mode de chaque ligne :", paste(NIVEAUX, "=", modes, collapse = " | "), "\n")
}

# Diagrammes en barres groupées : pour chaque modalité du 1er facteur,
# la répartition (en %) des modalités du 2e facteur
sauver("bivariee_social_barplots.png", function() {
  par(mfrow = c(1, 3), mar = c(5, 4, 4, 1))
  for (p in paires) {
    frequences = prop.table(table(social[[p[1]]], social[[p[2]]]), 1) * 100
    barplot(
      t(frequences),                  # groupes de barres = modalités du 1er facteur
      beside = TRUE,                  # barres côte à côte (et non empilées)
      col = COULEURS,
      main = paste(p[1], "\nx", p[2]),
      xlab = p[1],
      ylab = "% de la ligne",
      ylim = c(0, 80),
      legend.text = NIVEAUX,
      args.legend = list(title = p[2], cex = 0.8, bty = "n")
    )
  }
  par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
})
