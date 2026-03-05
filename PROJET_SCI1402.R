demographic <- read.csv("demographic.csv")
diet <- read.csv("diet.csv")
examination <- read.csv("examination.csv")
dim(demographic)
dim(diet)
dim(examination)
"SEQN" %in% names(demographic)
"SEQN" %in% names(diet)
"SEQN" %in% names(examination)
View(demographic)
colSums(is.na(demographic))
colSums(is.na(diet))
colSums(is.na(examination))
names(demographic)
names(diet)
names(examination)
# demographic.csv
summary(demographic$RIDAGEYR)   # âge
summary(demographic$RIAGENDR)   # sexe
summary(demographic$RIDRETH1)   # ethnicité (version courte)
summary(demographic$RIDRETH3)   # ethnicité (version détaillée)
summary(demographic$INDHHIN2)   # revenu du ménage
summary(demographic$INDFMPIR)   # ratio revenu/pauvreté
# diet.csv
summary(diet$DR1TKCAL)          # calories totales
summary(diet$DR1TPROT)          # protéines
summary(diet$DR1TCARB)          # glucides
summary(diet$DR1TTFAT)          # lipides
# examination.csv
summary(examination$BMXBMI)     # IMC
summary(examination$BMXWAIST)   # tour de taille
str(demographic)
str(diet)
str(examination)
vars_demo <- c("RIDAGEYR", "RIAGENDR", "RIDRETH1", "RIDRETH3", "INDHHIN2", "INDFMPIR")
vars_diet <- c("DR1TKCAL", "DR1TPROT", "DR1TCARB", "DR1TTFAT")
vars_exam <- c("BMXBMI", "BMXWAIST", "BMXHT")
str(demographic[, vars_demo])
str(diet[, vars_diet])
str(examination[, vars_exam])
table(demographic$RIDAGEYR >= 18, useNA = "ifany")
# Mise en relation des données
donnees_combinees <- merge(demographic, diet, by = "SEQN")
donnees_combinees <- merge(donnees_combinees, examination, by = "SEQN")
head(donnees_combinees)
head(donnees_combinees, 10)
head(donnees_combinees, 1)
summary(donnees_combinees$RIDAGEYR)
# Sélection de l’échantillon selon les critères définis
echantillon_analyse <- subset(
  donnees_combinees,
  RIDAGEYR >= 18 &
    !is.na(DR1TKCAL) &
    !is.na(BMXBMI)
)
dim(echantillon_analyse)
colSums(is.na(echantillon_analyse[, c("RIDAGEYR", "DR1TKCAL", "BMXBMI")]))
summary(echantillon_analyse$DR1TKCAL)
summary(echantillon_analyse$DR1TPROT)
summary(echantillon_analyse$DR1TCARB)
summary(echantillon_analyse$DR1TTFAT)
colSums(is.na(
  echantillon_analyse[, c("DR1TKCAL", "DR1TPROT", "DR1TCARB", "DR1TTFAT")]
))
head(echantillon_analyse[, c("DR1TKCAL", "DR1TPROT", "DR1TCARB", "DR1TTFAT")])
summary(echantillon_analyse$BMXHT)
summary(examination$BMXHT)
summary(echantillon_analyse$BMXBMI)
summary(echantillon_analyse$BMXWAIST)
summary(echantillon_analyse$BMXHT)
# Mise en relation des données
donnees_combinees <- merge(demographic, diet, by = "SEQN")
donnees_combinees <- merge(donnees_combinees, examination, by = "SEQN")
summary(echantillon_analyse$BMXBMI)
summary(echantillon_analyse$BMXWAIST)
summary(echantillon_analyse$BMXHT)
# Sélection de l’échantillon selon les critères définis
echantillon_analyse <- subset(
  donnees_combinees,
  RIDAGEYR >= 18 &
    !is.na(DR1TKCAL) &
    !is.na(BMXBMI)
)
summary(echantillon_analyse$BMXBMI)
summary(echantillon_analyse$BMXBMI)
summary(echantillon_analyse$BMXWAIST)
summary(echantillon_analyse$BMXHT)
summary(echantillon_analyse$DR1TKCAL)
summary(echantillon_analyse$DR1TPROT)
summary(echantillon_analyse$DR1TCARB)
summary(echantillon_analyse$DR1TTFAT)
summary(echantillon_analyse$BMXBMI)
summary(echantillon_analyse$BMXWAIST)
summary(echantillon_analyse$BMXHT)
hist(
  echantillon_analyse$DR1TKCAL,
  main = "Distribution de l’apport énergétique total",
  xlab = "Apport énergétique (kilocalories)",
  ylab = "Fréquence",
  col = "lightblue",
  border = "white"
)
hist(
  echantillon_analyse$BMXBMI,
  main = "Distribution de l’indice de masse corporelle (IMC)",
  xlab = "IMC (kg/m²)",
  ylab = "Fréquence",
  col = "lightgreen",
  border = "white"
)
tmp <- merge(demographic, diet, by = "SEQN")
tmp <- merge(tmp, examination, by = "SEQN")
echantillon_test <- tmp[
     tmp$RIDAGEYR >= 18 &
     !is.na(tmp$DR1TKCAL) &
     !is.na(tmp$BMXBMI),
]
nrow(demographic)
nrow(echantillon_analyse)
nrow(demographic)
nrow(echantillon_test)
nrow(demographic)
nrow(echantillon_analyse)
nrow(echantillon_test)
summary(echantillon_analyse$RIDAGEYR)
summary(echantillon_test$RIDAGEYR)

# Activités pour le TN3

dim(echantillon_analyse)
hist(echantillon_analyse$RIDAGEYR,
     main = "Distribution de l’âge",
     xlab = "Âge (années)",
     ylab = "Fréquence",
     col = "lightblue",
     border = "white")
summary(echantillon_analyse$RIDAGEYR)
echantillon_analyse$SEXE <- factor(
  echantillon_analyse$RIAGENDR,
  levels = c(1,2),
  labels = c("Homme","Femme")
)
sd(echantillon_analyse$RIDAGEYR)
table(echantillon_analyse$SEXE)
prop.table(table(echantillon_analyse$SEXE))
summary(echantillon_analyse$INDFMPIR)
hist(
  echantillon_analyse$INDFMPIR,
  main = "Distribution du ratio revenu/pauvreté",
  xlab = "Ratio revenu/pauvreté (INDFMPIR)",
  ylab = "Fréquence",
  col = "lightblue",
  border = "white",
  breaks = 20
)
echantillon_analyse$PIR_CAT <- cut(
  echantillon_analyse$INDFMPIR,
  breaks = c(-Inf, 1, 2, 3, 5),
  labels = c("Sous seuil", "1-2x seuil", "2-3x seuil", "≥3x seuil")
)
prop.table(table(echantillon_analyse$PIR_CAT))
summary(echantillon_analyse[, c(
  "DR1TKCAL",
  "DR1TPROT",
  "DR1TCARB",
  "DR1TTFAT"
)])
sapply(
  echantillon_analyse[, c(
    "DR1TKCAL",
    "DR1TPROT",
    "DR1TCARB",
    "DR1TTFAT"
  )],
  sd,
  na.rm = TRUE
)
par(mfrow = c(2,2))

hist(echantillon_analyse$DR1TKCAL,
     main = "Calories",
     col = "#4E79A7",
     xlab = "Kilo calories",
     ylab = "Participants",
     border = "white")

hist(echantillon_analyse$DR1TPROT,
     main = "Protéines",
     col = "#59A14F",
     xlab = "Grammes",
     ylab = "Participants",
     border = "white")

hist(echantillon_analyse$DR1TCARB,
     main = "Glucides",
     col = "#F28E2B",
     xlab = "Grammes",
     ylab = "Participants",
     border = "white")

hist(echantillon_analyse$DR1TTFAT,
     main = "Lipides",
     col = "#E15759",
     xlab = "Grammes",
     ylab = "Participants",
     border = "white")

par(mfrow = c(1,1))
sd(echantillon_analyse$RIDAGEYR)
echantillon_analyse$WHtR <-
  echantillon_analyse$BMXWAIST /
  echantillon_analyse$BMXHT
summary(echantillon_analyse[, c(
  "BMXBMI",
  "BMXWAIST",
  "BMXHT",
  "WHtR"
)])
par(mfrow = c(2, 2))

hist(
  echantillon_analyse$BMXBMI,
  main = "Indice de masse corporelle (IMC)",
  xlab = "IMC (kg/m²)",
  ylab = "Fréquence",
  col = "#4E79A7",
  border = "white",
  breaks = 25
)

hist(
  echantillon_analyse$BMXWAIST,
  main = "Tour de taille",
  xlab = "Tour de taille (cm)",
  ylab = "Fréquence",
  col = "#F28E2B",
  border = "white",
  breaks = 25
)

hist(
  echantillon_analyse$BMXHT,
  main = "Grandeur",
  xlab = "Grandeur (cm)",
  ylab = "Fréquence",
  col = "#9C755F",
  border = "white",
  breaks = 25
)

hist(
  echantillon_analyse$WHtR,
  main = "Ratio tour de taille / grandeur",
  xlab = "Ratio",
  ylab = "Fréquence",
  col = "#59A14F",
  border = "white",
  breaks = 25
)

par(mfrow = c(1, 1))

plot(
  echantillon_analyse$BMXBMI,
  echantillon_analyse$DR1TKCAL,
  xlab = "IMC (kg/m²)",
  ylab = "Apport énergétique (kcal)",
  main = "Calories en fonction de l’IMC",
  pch = 16,
  col = rgb(0,0,0,0.2)
)

abline(
  lm(DR1TKCAL ~ BMXBMI, data = echantillon_analyse),
  col = "red",
  lwd = 2
)
tapply(
  echantillon_analyse$DR1TKCAL,
  cut(echantillon_analyse$BMXBMI,
      breaks = c(0, 20, 25, 30, 35, 40, 100)),
  median,
  na.rm = TRUE
)

tapply(
  echantillon_analyse$DR1TPROT,
  cut(echantillon_analyse$BMXBMI,
      breaks = c(0, 20, 25, 30, 35, 40, 100)),
  mean,
  na.rm = TRUE
)

tapply(
  echantillon_analyse$DR1TCARB,
  cut(echantillon_analyse$BMXBMI,
      breaks = c(0, 20, 25, 30, 35, 40, 100)),
  mean,
  na.rm = TRUE
)

tapply(
  echantillon_analyse$DR1TTFAT,
  cut(echantillon_analyse$BMXBMI,
      breaks = c(0, 20, 25, 30, 35, 40, 100)),
  mean,
  na.rm = TRUE
)
echantillon_analyse$Pct_Prot <-
  (echantillon_analyse$DR1TPROT * 4) /
  echantillon_analyse$DR1TKCAL * 100

echantillon_analyse$Pct_Gluc <-
  (echantillon_analyse$DR1TCARB * 4) /
  echantillon_analyse$DR1TKCAL * 100

echantillon_analyse$Pct_Lip <-
  (echantillon_analyse$DR1TTFAT * 9) /
  echantillon_analyse$DR1TKCAL * 100

tapply(
  echantillon_analyse$Pct_Lip,
  cut(echantillon_analyse$BMXBMI,
      breaks = c(0, 20, 25, 30, 35, 40, 100)),
  mean,
  na.rm = TRUE
)
tapply(
  echantillon_analyse$Pct_Gluc,
  cut(echantillon_analyse$BMXBMI,
      breaks = c(0, 20, 25, 30, 35, 40, 100)),
  mean,
  na.rm = TRUE
)
tapply(
  echantillon_analyse$Pct_Prot,
  cut(echantillon_analyse$BMXBMI,
      breaks = c(0, 20, 25, 30, 35, 40, 100)),
  mean,
  na.rm = TRUE
)
echantillon_analyse$IMC_CAT <- cut(
  echantillon_analyse$BMXBMI,
  breaks = c(0, 20, 25, 30, 35, 40, 100),
  labels = c("<20", "20-25", "25-30", "30-35", "35-40", "40+")
)
moyennes_pct <- aggregate(
  cbind(Pct_Gluc, Pct_Lip, Pct_Prot) ~ IMC_CAT,
  data = echantillon_analyse,
  mean,
  na.rm = TRUE
)
moyennes_pct
echantillon_analyse$WHtR_CAT <- cut(
  echantillon_analyse$WHtR,
  breaks = c(0, 0.5, 0.6, 0.7, 2),
  labels = c("<0.5", "0.5-0.6", "0.6-0.7", ">0.7")
)
table(echantillon_analyse$WHtR_CAT)
prop.table(table(echantillon_analyse$WHtR_CAT))
tapply(
  echantillon_analyse$DR1TKCAL,
  echantillon_analyse$WHtR_CAT,
  mean,
  na.rm = TRUE
)
cor(echantillon_analyse$DR1TKCAL,
    echantillon_analyse$WHtR,
    use = "complete.obs")
tapply(echantillon_analyse$DR1TPROT,
       echantillon_analyse$WHtR_CAT,
       mean, na.rm = TRUE)

tapply(echantillon_analyse$DR1TCARB,
       echantillon_analyse$WHtR_CAT,
       mean, na.rm = TRUE)

tapply(echantillon_analyse$DR1TTFAT,
       echantillon_analyse$WHtR_CAT,
       mean, na.rm = TRUE)
echantillon_analyse$AGE_CAT <- cut(
  echantillon_analyse$RIDAGEYR,
  breaks = c(18, 30, 45, 60, 80),
  include.lowest = TRUE,
  labels = c("18-30", "30-45", "45-60", "60-80")
)
table(echantillon_analyse$AGE_CAT, useNA = "ifany")
donnees_interaction <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "WHtR")]
)
interaction.plot(
  donnees_interaction$AGE_CAT,
  donnees_interaction$SEXE,
  donnees_interaction$WHtR,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "RTTT moyen",
  trace.label = "Sexe"
)
donnees_imc <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "BMXBMI")]
)

interaction.plot(
  donnees_imc$AGE_CAT,
  donnees_imc$SEXE,
  donnees_imc$BMXBMI,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "IMC moyen",
  trace.label = "Sexe"
)

donnees_prot <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "DR1TPROT")]
)

interaction.plot(
  donnees_prot$AGE_CAT,
  donnees_prot$SEXE,
  donnees_prot$DR1TPROT,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "Protéines moyennes (g)",
  trace.label = "Sexe"
)
donnees_prot <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "DR1TPROT")]
)

interaction.plot(
  donnees_prot$AGE_CAT,
  donnees_prot$SEXE,
  donnees_prot$DR1TPROT,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "Protéines moyennes (g)",
  trace.label = "Sexe"
)

donnees_gluc <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "DR1TCARB")]
)

interaction.plot(
  donnees_gluc$AGE_CAT,
  donnees_gluc$SEXE,
  donnees_gluc$DR1TCARB,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "Glucides moyens (g)",
  trace.label = "Sexe"
)

donnees_lip <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "DR1TTFAT")]
)

interaction.plot(
  donnees_lip$AGE_CAT,
  donnees_lip$SEXE,
  donnees_lip$DR1TTFAT,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "Lipides moyens (g)",
  trace.label = "Sexe"
)
donnees_pct_prot <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "Pct_Prot")]
)

interaction.plot(
  donnees_pct_prot$AGE_CAT,
  donnees_pct_prot$SEXE,
  donnees_pct_prot$Pct_Prot,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "Protéines (% énergie)",
  trace.label = "Sexe"
)
donnees_pct_gluc <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "Pct_Gluc")]
)

interaction.plot(
  donnees_pct_gluc$AGE_CAT,
  donnees_pct_gluc$SEXE,
  donnees_pct_gluc$Pct_Gluc,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "Glucides (% énergie)",
  trace.label = "Sexe"
)

donnees_pct_lip <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "Pct_Lip")]
)

interaction.plot(
  donnees_pct_lip$AGE_CAT,
  donnees_pct_lip$SEXE,
  donnees_pct_lip$Pct_Lip,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "Lipides (% énergie)",
  trace.label = "Sexe"
)
donnees_cal_sexe <- na.omit(
  echantillon_analyse[, c("AGE_CAT", "SEXE", "DR1TKCAL")]
)
interaction.plot(
  donnees_cal_sexe$AGE_CAT,
  donnees_cal_sexe$SEXE,
  donnees_cal_sexe$DR1TKCAL,
  fun = mean,
  col = c("#4E79A7", "#E15759"),
  lwd = 2,
  xlab = "Catégories d'âge",
  ylab = "Calories moyennes (kcal)",
  trace.label = "Sexe"
)

#32
echantillon_analyse$Prot_g_kg <-
  echantillon_analyse$DR1TPROT /
  echantillon_analyse$BMXWT

mean(echantillon_analyse$Prot_g_kg, na.rm = TRUE)

tapply(
  echantillon_analyse$Prot_g_kg,
  echantillon_analyse$SEXE,
  mean,
  na.rm = TRUE
)

