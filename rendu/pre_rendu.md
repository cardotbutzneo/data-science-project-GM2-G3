# Compte rendu de la 1ere phase

1.  Présentation du dataset
2.  Explication du code produit

# 1. Présentation du dataset

Ce dataset traite de la performance d'un groupe d'étudiant (6.607 observations) par rapport à un examem. Il compte 7 variables quantitatives et 13 variables qualitatives pour un total de 20 variables. Nous avons séléctionné 5 variables quantitatives et 3 variables qualitatives et un échantillon de 200 personnes pour l'étude.

Nous nous interesserons uniquement a celles-là

Variables quantitatives 
- Exam_Scores : le score obtenu 
- Previous_Score : le score obtenu précédement 
- Hours_Studied : le nombre d'heure étudiée 
- Attendance : pourcentage de présence 
- Tutoring_Sessions : nombre de séances prise (0 à 5)

Variables qualitatives (ordinales) 
- Family_Income : le niveau de richesse de la famille (Low, Medium, High) 
- Parental_Involvement : le niveau d'investissement de la famille (Low, Medium, High) 
- Access_to_Ressorces : acces aux ressources (Low, Medium, High)

**Récapitulatif**\
Statistiques calculées sur un échantillon de 200 observations tirées au hasard (seed = 42).

| Variable          | Min |    Q1 | Médiane |  Q3 | Max | Moyenne | Variance | Écart-type |
|--------|-------:|-------:|-------:|-------:|-------:|-------:|-------:|-------:|
| Hours_Studied     |   3 |    16 |    20.5 |  25 |  39 |   20.39 |    43.05 |       6.56 |
| Attendance        |  60 |    71 |      79 |  88 | 100 |   79.85 |   126.33 |      11.24 |
| Sleep_Hours       |   4 |     6 |       7 |   8 |  10 |    6.97 |     2.18 |       1.48 |
| Previous_Scores   |  50 | 65.75 |      78 |  87 | 100 |   76.11 |   192.41 |      13.87 |
| Tutoring_Sessions |   0 |     0 |       1 |   2 |   5 |    1.35 |     1.33 |       1.15 |
| Physical_Activity |   1 |     2 |       3 |   4 |   6 |    3.10 |     0.99 |       1.00 |
| Exam_Score        |  58 |    65 |      67 |  70 |  80 |   67.30 |    11.68 |       3.42 |

| Variable                   | Modalité      | Effectif | Fréquence (%) |
|:---------------------------|:--------------|---------:|--------------:|
| Parental_Involvement       | High          |       53 |          26.5 |
| Parental_Involvement       | Low           |       38 |            19 |
| Parental_Involvement       | Medium        |      109 |          54.5 |
| Access_to_Resources        | High          |       57 |          28.5 |
| Access_to_Resources        | Low           |       31 |          15.5 |
| Access_to_Resources        | Medium        |      112 |            56 |
| Extracurricular_Activities | No            |       84 |            42 |
| Extracurricular_Activities | Yes           |      116 |            58 |
| Motivation_Level           | High          |       42 |            21 |
| Motivation_Level           | Low           |       62 |            31 |
| Motivation_Level           | Medium        |       96 |            48 |
| Internet_Access            | No            |       13 |           6.5 |
| Internet_Access            | Yes           |      187 |          93.5 |
| Family_Income              | High          |       44 |            22 |
| Family_Income              | Low           |       77 |          38.5 |
| Family_Income              | Medium        |       79 |          39.5 |
| Teacher_Quality            | Non renseigné |        1 |           0.5 |
| Teacher_Quality            | High          |       48 |            24 |
| Teacher_Quality            | Low           |       22 |            11 |
| Teacher_Quality            | Medium        |      129 |          64.5 |
| School_Type                | Private       |       60 |            30 |
| School_Type                | Public        |      140 |            70 |
| Peer_Influence             | Negative      |       37 |          18.5 |
| Peer_Influence             | Neutral       |       85 |          42.5 |
| Peer_Influence             | Positive      |       78 |            39 |
| Learning_Disabilities      | No            |      177 |          88.5 |
| Learning_Disabilities      | Yes           |       23 |          11.5 |
| Parental_Education_Level   | Non renseigné |        1 |           0.5 |
| Parental_Education_Level   | College       |       60 |            30 |
| Parental_Education_Level   | High School   |       92 |            46 |
| Parental_Education_Level   | Postgraduate  |       47 |          23.5 |
| Distance_from_Home         | Non renseigné |        1 |           0.5 |
| Distance_from_Home         | Far           |       23 |          11.5 |
| Distance_from_Home         | Moderate      |       60 |            30 |
| Distance_from_Home         | Near          |      116 |            58 |
| Gender                     | Female        |       86 |            43 |
| Gender                     | Male          |      114 |            57 |
