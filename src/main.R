FILE = "dataset/StudentPerformanceFactors.csv" # a modifier en fonction de votre dossier
MAX_OBSERVATION = 200
SEED = 42
SAVE_DIR = "plots" # Dossier de sauvegarde des graphiques
SAVE_PLOTS = TRUE # mettre en FALSE si vous ne voulez pas sauvegarder les graphiques

### Etapes 1: lire les données

graphics.off() # on ferme toutes les anciennes sessions de graphique pour eviter les erreurs
dataset = read.table(FILE, header = T, sep = ",", dec = ".", na.strings = c("", "NA"))

# Construction de la fenetre glissante des 200 observations
set.seed(SEED) # important si on veut de la reproductibilité pour les tirages

observations = dataset[sample.int(nrow(dataset), size = MAX_OBSERVATION), ]

observation_quantitatives = observations[
  , sapply(observations, is.numeric), drop = FALSE
]

variables_quali = setdiff(
  names(observations),
  names(observation_quantitatives)
)

observation_qualitatives = observations[, variables_quali, drop = FALSE]
  
if (ncol(observation_qualitatives) + ncol(observation_quantitatives) != ncol(observations)) {
  print("Probleme de dimenstion")
}
rm(variables_quali)


detecter_valeurs_aberrantes = function(x) {
  q1 = quantile(x, 0.25, na.rm = T)
  q3 = quantile(x, 0.75, na.rm = T)
  
  IQR = q3 - q1
  borne_inf = q1 - 1.5 * IQR
  borne_sup = q3 + 1.5 * IQR
  
  return(x < borne_inf | x > borne_sup)
}

valeurs_aberantes = apply( # matrice de boleen (True / False)
  observation_quantitatives,
  2,
  detecter_valeurs_aberrantes
)

source("src/statistiques.R")
source("src/graphique.R")

statistique = list(
  quartiles = as.list(quartiles),
  moyenne = as.list(moyennes),
  mediane = as.list(medianes),
  variance = as.list(variances),
  ecart_type = as.list(ecarts_types)
  #valeurs_aberrantes = as.list(as.data.frame(valeurs_aberantes))
)

  