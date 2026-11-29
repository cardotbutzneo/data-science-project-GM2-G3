### Fichier séparé pour pas que le main soit trop long

# Quartiles
quartiles = as.data.frame(
  apply(
    observation_quantitatives,
    2,
    quantile,
    probs = seq(0, 1, 0.25),
    na.rm = TRUE
  )
)

# Moyennes
moyennes <- as.data.frame(
  lapply(observation_quantitatives, mean, na.rm = TRUE)
)

# Médiane
medianes = as.data.frame(
  lapply(observation_quantitatives, median, na.rm = TRUE)
)

# Variance
variances = as.data.frame(
  lapply(observation_quantitatives, var, na.rm = TRUE)
)

# Ecart type
ecarts_types = as.data.frame(
  lapply(observation_quantitatives, sd, na.rm = TRUE)
)

# Effectifs
effectifs = lapply(observation_qualitatives, table, useNA = "ifany")

#Fréquence
frequences = lapply(effectifs, function(x) prop.table(x) * 100)

# modes
modes = lapply(
  effectifs,
  function(x) names(x)[which.max(x)]
)