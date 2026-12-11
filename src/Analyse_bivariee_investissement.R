Dataset <- observations

dim(Dataset)
summary(Dataset)
colSums(is.na(Dataset))
Dataset$Family_Income <- factor(Dataset$Family_Income, levels = c("Low", "Medium", "High"))
Dataset$Parental_Involvement <- factor(Dataset$Parental_Involvement, levels = c("Low", "Medium", "High"))
Dataset$Access_to_Resources <- factor(Dataset$Access_to_Resources, levels = c("Low", "Medium", "High"))

# 1. Hours_Studied et Exam_Score
plot(Dataset$Hours_Studied, Dataset$Exam_Score,
     main = "Note finale et Heures de travail par semaine", xlab = "Heures de travail par semaine",
     ylab = "Note finale", col = "steelblue", pch = 19)
cor(Dataset$Hours_Studied, Dataset$Exam_Score)
modele1 <- lm(Exam_Score ~ Hours_Studied, data = Dataset)
print(modele1)
summary(modele1)
coefficient1 <- modele1$coefficients
abline(coefficient1[1], coefficient1[2], col = "red", lwd = 2)
summary(modele1)$r.squared
y.chapo1 <- modele1$fitted
ei1 <- modele1$residuals
restd1 <- rstandard(modele1)
plot(y.chapo1, restd1, ylim = range(-2, 2, restd1),
     main = "Residus : Hours_Studied", xlab = "Notes predites",
     ylab = "Residus standardises", pch = 19)
abline(h = c(-2, 2), col = "blue", lwd = 2)
abline(h = 0, col = "grey")
which(abs(restd1) > 2)
influence(modele1)$hat
cooks.distance(modele1)

# 2. Attendance et Exam_Score
plot(Dataset$Attendance, Dataset$Exam_Score,
     main = "Note finale et Taux de presence (%)", xlab = "Taux de presence (%)",
     ylab = "Note finale", col = "steelblue", pch = 19)
cor(Dataset$Attendance, Dataset$Exam_Score)
modele2 <- lm(Exam_Score ~ Attendance, data = Dataset)
print(modele2)
summary(modele2)
coefficient2 <- modele2$coefficients
abline(coefficient2[1], coefficient2[2], col = "red", lwd = 2)
summary(modele2)$r.squared
y.chapo2 <- modele2$fitted
ei2 <- modele2$residuals
restd2 <- rstandard(modele2)
plot(y.chapo2, restd2, ylim = range(-2, 2, restd2),
     main = "Residus : Attendance", xlab = "Notes predites",
     ylab = "Residus standardises", pch = 19)
abline(h = c(-2, 2), col = "blue", lwd = 2)
abline(h = 0, col = "grey")
which(abs(restd2) > 2)
influence(modele2)$hat
cooks.distance(modele2)

# 3. Previous_Scores et Exam_Score
plot(Dataset$Previous_Scores, Dataset$Exam_Score,
     main = "Note finale et Notes anterieures", xlab = "Notes anterieures",
     ylab = "Note finale", col = "steelblue", pch = 19)
cor(Dataset$Previous_Scores, Dataset$Exam_Score)
modele3 <- lm(Exam_Score ~ Previous_Scores, data = Dataset)
print(modele3)
summary(modele3)
coefficient3 <- modele3$coefficients
abline(coefficient3[1], coefficient3[2], col = "red", lwd = 2)
summary(modele3)$r.squared
y.chapo3 <- modele3$fitted
ei3 <- modele3$residuals
restd3 <- rstandard(modele3)
plot(y.chapo3, restd3, ylim = range(-2, 2, restd3),
     main = "Residus : Previous_Scores", xlab = "Notes predites",
     ylab = "Residus standardises", pch = 19)
abline(h = c(-2, 2), col = "blue", lwd = 2)
abline(h = 0, col = "grey")
which(abs(restd3) > 2)
influence(modele3)$hat
cooks.distance(modele3)

# 4. Tutoring_Sessions et Exam_Score
plot(Dataset$Tutoring_Sessions, Dataset$Exam_Score,
     main = "Note finale et Seances de soutien par mois", xlab = "Seances de soutien par mois",
     ylab = "Note finale", col = "steelblue", pch = 19)
cor(Dataset$Tutoring_Sessions, Dataset$Exam_Score)
modele4 <- lm(Exam_Score ~ Tutoring_Sessions, data = Dataset)
print(modele4)
summary(modele4)
coefficient4 <- modele4$coefficients
abline(coefficient4[1], coefficient4[2], col = "red", lwd = 2)
summary(modele4)$r.squared
y.chapo4 <- modele4$fitted
ei4 <- modele4$residuals
restd4 <- rstandard(modele4)
plot(y.chapo4, restd4, ylim = range(-2, 2, restd4),
     main = "Residus : Tutoring_Sessions", xlab = "Notes predites",
     ylab = "Residus standardises", pch = 19)
abline(h = c(-2, 2), col = "blue", lwd = 2)
abline(h = 0, col = "grey")
which(abs(restd4) > 2)
influence(modele4)$hat
cooks.distance(modele4)

# Matrice de correlation des cinq variables quantitatives
quanti <- Dataset[, c("Hours_Studied", "Attendance", "Previous_Scores",
                      "Tutoring_Sessions", "Exam_Score")]
round(cor(quanti), 3)

# 5. Family_Income et Tutoring_Sessions
boxplot(Dataset$Tutoring_Sessions ~ Dataset$Family_Income,
        main = "Tutoring_Sessions selon Family_Income",
        xlab = "Family_Income", ylab = "Tutoring_Sessions",
        col = c("lightblue", "skyblue", "steelblue"))
tapply(Dataset$Tutoring_Sessions, Dataset$Family_Income, mean)
tapply(Dataset$Tutoring_Sessions, Dataset$Family_Income, sd)
model5 <- lm(Tutoring_Sessions ~ as.factor(Family_Income), data = Dataset)
summary(model5)
ANOVA5 <- anova(model5)
print(ANOVA5)
var.inter5 <- ANOVA5$`Sum Sq`[1]/nobs(model5)
var.intra5 <- ANOVA5$`Sum Sq`[2]/nobs(model5)
var.total5 <- var.inter5 + var.intra5
rapport5 <- var.inter5/var.total5
rapport5
100 * rapport5

# 6. Family_Income et Hours_Studied
boxplot(Dataset$Hours_Studied ~ Dataset$Family_Income,
        main = "Hours_Studied selon Family_Income",
        xlab = "Family_Income", ylab = "Hours_Studied",
        col = c("lightblue", "skyblue", "steelblue"))
tapply(Dataset$Hours_Studied, Dataset$Family_Income, mean)
tapply(Dataset$Hours_Studied, Dataset$Family_Income, sd)
model6 <- lm(Hours_Studied ~ as.factor(Family_Income), data = Dataset)
summary(model6)
ANOVA6 <- anova(model6)
print(ANOVA6)
var.inter6 <- ANOVA6$`Sum Sq`[1]/nobs(model6)
var.intra6 <- ANOVA6$`Sum Sq`[2]/nobs(model6)
var.total6 <- var.inter6 + var.intra6
rapport6 <- var.inter6/var.total6
rapport6
100 * rapport6

# 7. Parental_Involvement et Hours_Studied
boxplot(Dataset$Hours_Studied ~ Dataset$Parental_Involvement,
        main = "Hours_Studied selon Parental_Involvement",
        xlab = "Parental_Involvement", ylab = "Hours_Studied",
        col = c("lightblue", "skyblue", "steelblue"))
tapply(Dataset$Hours_Studied, Dataset$Parental_Involvement, mean)
tapply(Dataset$Hours_Studied, Dataset$Parental_Involvement, sd)
model7 <- lm(Hours_Studied ~ as.factor(Parental_Involvement), data = Dataset)
summary(model7)
ANOVA7 <- anova(model7)
print(ANOVA7)
var.inter7 <- ANOVA7$`Sum Sq`[1]/nobs(model7)
var.intra7 <- ANOVA7$`Sum Sq`[2]/nobs(model7)
var.total7 <- var.inter7 + var.intra7
rapport7 <- var.inter7/var.total7
rapport7
100 * rapport7

# 8. Parental_Involvement et Attendance
boxplot(Dataset$Attendance ~ Dataset$Parental_Involvement,
        main = "Attendance selon Parental_Involvement",
        xlab = "Parental_Involvement", ylab = "Attendance",
        col = c("lightblue", "skyblue", "steelblue"))
tapply(Dataset$Attendance, Dataset$Parental_Involvement, mean)
tapply(Dataset$Attendance, Dataset$Parental_Involvement, sd)
model8 <- lm(Attendance ~ as.factor(Parental_Involvement), data = Dataset)
summary(model8)
ANOVA8 <- anova(model8)
print(ANOVA8)
var.inter8 <- ANOVA8$`Sum Sq`[1]/nobs(model8)
var.intra8 <- ANOVA8$`Sum Sq`[2]/nobs(model8)
var.total8 <- var.inter8 + var.intra8
rapport8 <- var.inter8/var.total8
rapport8
100 * rapport8

# Tableau recapitulatif
resultats.quanti <- data.frame(
  Variable = c("Hours_Studied", "Attendance", "Previous_Scores", "Tutoring_Sessions"),
  r = cor(quanti)[1:4, 5],
  R2 = c(summary(modele1)$r.squared, summary(modele2)$r.squared,
         summary(modele3)$r.squared, summary(modele4)$r.squared))
print(resultats.quanti)
resultats.mixtes <- data.frame(
  Croisement = c("Revenu / soutien", "Revenu / travail",
                 "Implication / travail", "Implication / presence"),
  eta2 = c(rapport5, rapport6, rapport7, rapport8))
resultats.mixtes$Pourcentage <- 100 * resultats.mixtes$eta2
print(resultats.mixtes)

