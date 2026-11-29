# graphique.R
sauvegarder_graphique = function(nom_fichier, fonction) {
  
  # Affichage dans RStudio d'abord
  fonction()
  
  # Sauvegarde
  if (SAVE_PLOTS) {
    if (!dir.exists(SAVE_DIR)) {
      dir.create(SAVE_DIR, recursive = TRUE)
    }
    
    fichier = file.path(SAVE_DIR, nom_fichier)
    
    png(filename = fichier, width = 1200, height = 800, res = 120)
    tryCatch(
      fonction(),
      error = function(e) {
        message("Erreur pendant le tracé de ", nom_fichier, " : ", conditionMessage(e))
      },
      finally = dev.off()
    )
  }
}
# Histogrammes
sauvegarder_graphique("histogrammes.png", function() {
  
  par(mfrow = c(2, 4))
  
  for (variable in names(observation_quantitatives)) {
    hist(
      observation_quantitatives[[variable]],
      main = variable,
      xlab = variable,
      col = "steelblue",
      border = "white"
    )
  }
  
  par(mfrow = c(1, 1))
})

# Boxplots
sauvegarder_graphique("boxplots.png", function() {
  
  par(mfrow = c(2, 4))
  
  for (variable in names(observation_quantitatives)) {
    boxplot(
      observation_quantitatives[[variable]],
      main = variable,
      col = "steelblue",
      ylab = "Valeurs"
    )
  }
  
  par(mfrow = c(1, 1))
})

# Barplots
sauvegarder_graphique("barplots.png", function() {
  
  par(mfrow = c(2, 4))
  
  for (variable in names(frequences)) {
    barplot(
      frequences[[variable]],
      main = variable,
      col = "steelblue",
      ylab = "Valeurs"
    )
  }
  
  par(mfrow = c(1, 1))
})
