############################################################
# 0. Incarcarea bazei de date DASS
############################################################

#instalare pachet networktree in care se afla baza de date DASS
if (!require(networktree)) {
  install.packages("networktree")
  library(networktree)
}

data(dass)

#verificare structura
dim(dass)
names(dass)
str(dass)
head(dass)
summary(dass)


############################################################
# 1. Selectarea itemilor pentru AFC + SEM
############################################################

#identificare automata a itemilor pe constructe
dep_cols <- grep("_D$", names(dass), value = TRUE)
anx_cols <- grep("_A$", names(dass), value = TRUE)
str_cols <- grep("_S$", names(dass), value = TRUE)

#sortare dupa numarul itemului
natural_sort <- function(x) {
  x[order(as.numeric(gsub("[^0-9]", "", x)))]
}

dep_cols <- natural_sort(dep_cols)
anx_cols <- natural_sort(anx_cols)
str_cols <- natural_sort(str_cols)

cat("Itemi Depression:\n")
print(dep_cols)

cat("Itemi Anxiety:\n")
print(anx_cols)

cat("Itemi Stress:\n")
print(str_cols)

#alegerea a 3 itemi pt fiecare construct 
dep_sel <- dep_cols[1:3]
anx_sel <- anx_cols[1:3]
str_sel <- str_cols[1:3]

selected_items <- c(dep_sel, anx_sel, str_sel)

cat("Itemii selectati pentru AFC + SEM:\n")
print(selected_items)

#baza de date pt afc si sem
dass_model <- dass[, selected_items]

#verificare structura
dim(dass_model)
str(dass_model)
summary(dass_model)


############################################################
# 2. Transformarea itemilor in numeric
############################################################
for (j in seq_along(dass_model)) {
  if (!is.numeric(dass_model[[j]])) {
    dass_model[[j]] <- as.numeric(as.character(dass_model[[j]]))
  }
}

str(dass_model)

#verificare intervale valori
range_table <- data.frame(
  variabila = names(dass_model),
  minim = sapply(dass_model, min, na.rm = TRUE),
  maxim = sapply(dass_model, max, na.rm = TRUE),
  medie = sapply(dass_model, mean, na.rm = TRUE),
  abatere_standard = sapply(dass_model, sd, na.rm = TRUE)
)

print(range_table)


############################################################
# 3. Identificarea si tratarea valorilor lipsa
############################################################

#numar total valori lipsa
cat("Numar total valori lipsa:\n")
print(sum(is.na(dass_model)))

#valori lipsa pe variabile
missing_table <- data.frame(
  variabila = names(dass_model),
  nr_missing = colSums(is.na(dass_model)),
  procent_missing = round(colSums(is.na(dass_model)) / nrow(dass_model) * 100, 2)
)

print(missing_table)

#valori lipsa pe randuri
missing_rows <- rowSums(is.na(dass_model))

cat("Distributia valorilor lipsa pe randuri:\n")
print(table(missing_rows))

#eliminare cazuri incomplete
dass_complete <- dass_model[complete.cases(dass_model), ]

cat("Dimensiunea bazei initiale:\n")
print(dim(dass_model))

cat("Dimensiunea bazei dupa eliminarea cazurilor cu missing values:\n")
print(dim(dass_complete))


############################################################
# 4. Identificarea outlierilor univariati
############################################################

#functie pentru outliers pe functia IQR
iqr_outliers <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  lower <- q1 - 1.5 * iqr
  upper <- q3 + 1.5 * iqr
  sum(x < lower | x > upper, na.rm = TRUE)
}

#functie pentru outliers pe Z-score
z_outliers <- function(x) {
  z <- scale(x)
  sum(abs(z) > 3, na.rm = TRUE)
}

outlier_uni_table <- data.frame(
  variabila = names(dass_complete),
  outlieri_IQR = sapply(dass_complete, iqr_outliers),
  outlieri_z_peste_3 = sapply(dass_complete, z_outliers)
)

print(outlier_uni_table)

#grafic
boxplot(dass_complete,
        main = "Boxplot itemi DASS selectati",
        las = 2)


############################################################
# 5. Identificarea outlierilor multivariati
#    cu distanta Mahalanobis
############################################################

S <- cov(dass_complete)
rank_S <- qr(S)$rank

cat("Rangul matricei de covarianta:\n")
print(rank_S)

cat("Numarul de variabile:\n")
print(ncol(dass_complete))

if (rank_S == ncol(dass_complete)) {
  
  md <- mahalanobis(
    x = dass_complete,
    center = colMeans(dass_complete),
    cov = S
  )
  
  p <- ncol(dass_complete)
  cutoff <- qchisq(0.999, df = p)
  
  p1 <- 1 - pchisq(md, df = p)
  
  maha_table <- data.frame(
    observatie = as.numeric(rownames(dass_complete)),
    mahalanobis = md,
    p1 = p1,
    outlier_multivariat = p1 < 0.001
  )
  
  cat("Rezumat distanta Mahalanobis:\n")
  print(summary(maha_table$mahalanobis))
  
  cat("Pragul critic Chi-square pentru alpha = 0.001:\n")
  print(cutoff)
  
  cat("Numar outlieri multivariati, regula p1 < 0.001:\n")
  print(sum(maha_table$outlier_multivariat))
  
  cat("Primele 10 observatii cu cele mai mari distante Mahalanobis:\n")
  print(head(maha_table[order(-maha_table$mahalanobis), ], 10))
  
  #baza fara outlieri multivariati
  dass_clean <- dass_complete[!maha_table$outlier_multivariat, ]
  
  cat("Dimensiunea bazei dupa eliminarea outlierilor multivariati:\n")
  print(dim(dass_clean))
  
} else {
  stop("Matricea de covarianta este singulara. Alege alti itemi sau mai putine variabile.")
}


############################################################
# 6. Verificarea normalitatii univariate
#    Skewness, Kurtosis, Jarque-Bera
############################################################

skewness_base <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  s <- sd(x)
  mean((x - m)^3) / s^3
}

kurtosis_excess_base <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  s <- sd(x)
  mean((x - m)^4) / s^4 - 3
}

jarque_bera_base <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  s <- skewness_base(x)
  k <- kurtosis_excess_base(x)
  jb <- n / 6 * (s^2 + (k^2 / 4))
  p_value <- pchisq(jb, df = 2, lower.tail = FALSE)
  c(JB = jb, p_value = p_value)
}

normality_table <- data.frame(
  variabila = names(dass_clean),
  n = sapply(dass_clean, function(x) sum(!is.na(x))),
  skewness = round(sapply(dass_clean, skewness_base), 3),
  kurtosis_excess = round(sapply(dass_clean, kurtosis_excess_base), 3),
  JB = round(sapply(dass_clean, function(x) jarque_bera_base(x)[1]), 3),
  p_value_JB = round(sapply(dass_clean, function(x) jarque_bera_base(x)[2]), 5)
)

print(normality_table)

#histograme pentru fiecare item
par(mfrow = c(3, 3))
for (v in names(dass_clean)) {
  hist(dass_clean[[v]],
       main = paste("Histograma", v),
       xlab = v)
}
par(mfrow = c(1, 1))


############################################################
# 7. Normalizarea / standardizarea datelor
############################################################

dass_z <- as.data.frame(scale(dass_clean))
names(dass_z) <- paste0(names(dass_clean), "_z")

summary(dass_z)


############################################################
# 8. Verificarea ipotezei de liniaritate
#    pe scoruri compozite pentru cele 3 constructe
############################################################

#scoruri compozite pe constructe, calculate ca medie a itemilor selectati
score_data <- data.frame(
  Depresie = rowMeans(dass_clean[, dep_sel], na.rm = TRUE),
  Anxietate = rowMeans(dass_clean[, anx_sel], na.rm = TRUE),
  Stres = rowMeans(dass_clean[, str_sel], na.rm = TRUE)
)

summary(score_data)

cat("Matricea de corelatie intre scorurile constructelor:\n")
print(round(cor(score_data), 3))

#scatterplot matrix
pairs(score_data,
      main = "Verificarea liniaritatii intre constructe")

#grafice separate cu linie de regresie
par(mfrow = c(1, 3))

plot(score_data$Stres, score_data$Anxietate,
     xlab = "Stres",
     ylab = "Anxietate",
     main = "Stres - Anxietate")
abline(lm(Anxietate ~ Stres, data = score_data))

plot(score_data$Anxietate, score_data$Depresie,
     xlab = "Anxietate",
     ylab = "Depresie",
     main = "Anxietate - Depresie")
abline(lm(Depresie ~ Anxietate, data = score_data))

plot(score_data$Stres, score_data$Depresie,
     xlab = "Stres",
     ylab = "Depresie",
     main = "Stres - Depresie")
abline(lm(Depresie ~ Stres, data = score_data))

par(mfrow = c(1, 1))


############################################################
# 9. Salvarea bazelor pentru AMOS
############################################################

#baza dupa tratarea missing values, dar inainte de eliminarea outlierilor
write.csv(dass_complete,
          file = "dass_afc_sem_complete.csv",
          row.names = FALSE)

#baza curatata: fara missing values si fara outlieri multivariati
write.csv(dass_clean,
          file = "dass_afc_sem_clean.csv",
          row.names = FALSE)

#baza cu scoruri compozite, pentru prezentarea descriptiva/liniaritate
write.csv(score_data,
          file = "dass_scores_constructe.csv",
          row.names = FALSE)

#baza standardizata, doar ca varianta alternativa
write.csv(dass_z,
          file = "dass_afc_sem_standardized.csv",
          row.names = FALSE)

