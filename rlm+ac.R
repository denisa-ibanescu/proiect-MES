############################################################
# 0. Incarcarea bazei de date StressLevelDataset
############################################################

rm(list = ls())
options(scipen = 999)
options(width = 120)

bd <- read.csv("StressLevelDataset.csv",
               header = TRUE,
               stringsAsFactors = FALSE)

# bd <- read.csv(file.choose(), header = TRUE, stringsAsFactors = FALSE)

#verificare structura
dim(bd)
names(bd)
str(bd)
head(bd)
summary(bd)


############################################################
# 1. Selectarea variabilelor pentru RLM si Analiza de cale
############################################################

#variabila dependenta 
y_var <- "anxiety_level"

#predictori pentru regresia liniara multipla
pred_vars <- c("depression",
               "self_esteem",
               "sleep_quality",
               "bullying",
               "future_career_concerns",
               "study_load",
               "academic_performance",
               "peer_pressure",
               "social_support")

#variabile pentru analiza de cale
path_vars <- c("self_esteem",
               "sleep_quality",
               "social_support",
               "bullying",
               "future_career_concerns",
               "study_load",
               "academic_performance",
               "depression",
               "anxiety_level")

#variabile folosite in pregatirea pentru modele
model_vars <- unique(c(y_var, pred_vars, path_vars))

#verificare daca exista toate variabilele in baza de date
model_vars %in% names(bd)
model_vars


############################################################
# 2. Prezentarea generala a bazei de date
############################################################

#dimensiunea bazei de date
nrow(bd)
ncol(bd)

#tipul variabilelor
sapply(bd, class)

#numar de valori distincte pentru fiecare variabila
nr_valori_distincte <- sapply(bd, function(x) length(unique(x)))

nr_valori_distincte

#tabel sintetic pentru prezentarea bazei
info_variabile <- data.frame(
  Variabila = names(bd),
  Tip = sapply(bd, class),
  N = sapply(bd, function(x) sum(!is.na(x))),
  Nr_valori_distincte = nr_valori_distincte,
  Min = sapply(bd, function(x) if(is.numeric(x)) min(x, na.rm = TRUE) else NA),
  Max = sapply(bd, function(x) if(is.numeric(x)) max(x, na.rm = TRUE) else NA)
)

info_variabile


############################################################
# 3. Frecvente pentru variabile cu putine valori distincte
############################################################

#frecventele pentru variabilele cu maximum 10 valori distincte.
#pentru identificarea variabilelor ordinale/categoriale.

for (v in names(bd)) {
  nr_val <- length(unique(bd[[v]]))
  
  if (nr_val <= 10) {
    cat("\n====================================================\n")
    cat("Variabila:", v, "\n")
    cat("====================================================\n")
    
    print(table(bd[[v]], useNA = "ifany"))
    
    cat("\nProportii:\n")
    print(round(prop.table(table(bd[[v]], useNA = "ifany")), 3))
  }
}


############################################################
# 4. Identificarea valorilor lipsa - missing values
############################################################

missing_table <- data.frame(
  Variabila = names(bd),
  Nr_missing = colSums(is.na(bd)),
  Procent_missing = round(100 * colSums(is.na(bd)) / nrow(bd), 2)
)

missing_table

#total missing values in baza de date
sum(is.na(bd))

#observatii complete pentru variabilele folosite in modele
bd_model <- bd[, model_vars]

complete_cases <- complete.cases(bd_model)

sum(complete_cases)
sum(!complete_cases)

#baza fara missing values pentru variabilele analizate
bd_complete <- bd[complete_cases, ]

dim(bd_complete)


############################################################
# 5. Statistici descriptive pentru variabilele analizate
############################################################

#functii pentru asimetrie si boltire
skewness_f <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  s <- sd(x)
  mean((x - m)^3) / s^3
}

kurtosis_f <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  s <- sd(x)
  mean((x - m)^4) / s^4 - 3
}

#statistici descriptive
stat_desc <- data.frame(
  Variabila = model_vars,
  N = sapply(bd_complete[, model_vars], function(x) sum(!is.na(x))),
  Min = sapply(bd_complete[, model_vars], min),
  Q1 = sapply(bd_complete[, model_vars], function(x) quantile(x, 0.25)),
  Mediana = sapply(bd_complete[, model_vars], median),
  Media = sapply(bd_complete[, model_vars], mean),
  Q3 = sapply(bd_complete[, model_vars], function(x) quantile(x, 0.75)),
  Max = sapply(bd_complete[, model_vars], max),
  Abatere_standard = sapply(bd_complete[, model_vars], sd),
  Skewness = sapply(bd_complete[, model_vars], skewness_f),
  Kurtosis = sapply(bd_complete[, model_vars], kurtosis_f)
)

stat_desc


############################################################
# 6. Identificarea outlierilor univariati - regula IQR
############################################################

outlier_summary <- data.frame()

for (v in model_vars) {
  
  x <- bd_complete[[v]]
  
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_val <- IQR(x, na.rm = TRUE)
  
  limita_inf <- Q1 - 1.5 * IQR_val
  limita_sup <- Q3 + 1.5 * IQR_val
  
  nr_out <- sum(x < limita_inf | x > limita_sup, na.rm = TRUE)
  
  outlier_summary <- rbind(outlier_summary,
                           data.frame(
                             Variabila = v,
                             Q1 = Q1,
                             Q3 = Q3,
                             IQR = IQR_val,
                             Limita_inferioara = limita_inf,
                             Limita_superioara = limita_sup,
                             Nr_outlieri = nr_out,
                             Procent_outlieri = round(100 * nr_out / length(x), 2)
                           ))
}

outlier_summary


############################################################
# 7. Boxploturi pentru identificarea grafica a outlierilor
############################################################

par(mfrow = c(3, 3))

for (v in model_vars) {
  boxplot(bd_complete[[v]],
          main = paste("Boxplot -", v),
          ylab = v)
}

par(mfrow = c(1, 1))


############################################################
# 8. Identificarea outlierilor multivariati - Mahalanobis
############################################################

X_maha <- bd_complete[, model_vars]

#calculul distantei Mahalanobis
maha_d2 <- mahalanobis(X_maha,
                       center = colMeans(X_maha),
                       cov = cov(X_maha))

#numarul variabilelor incluse in calcul
p <- ncol(X_maha)

#probabilitatea p1
p1 <- pchisq(maha_d2,
             df = p,
             lower.tail = FALSE)

#prag utilizat frecvent: p1 < 0.001
outlier_multivariat <- p1 < 0.001

#tabel cu rezultatele
maha_table <- data.frame(
  Nr_caz = 1:nrow(bd_complete),
  Mahalanobis_D2 = maha_d2,
  p1 = p1,
  Outlier_multivariat = outlier_multivariat
)

#sortare descrescatoare dupa distanta Mahalanobis
maha_table_sortat <- maha_table[order(-maha_table$Mahalanobis_D2), ]

head(maha_table_sortat, 20)

#numar total de outlieri multivariati
sum(outlier_multivariat)

#prag critic Chi-square pentru alpha = 0.001
qchisq(0.999, df = p)

#valoarea maxima a distantei Mahalanobis
max(maha_d2)


############################################################
# 9. Verificarea normalitatii univariate - histograme si QQ plot
############################################################

par(mfrow = c(2, 2))

for (v in model_vars) {
  
  x <- bd_complete[[v]]
  
  hist(x,
       main = paste("Histograma -", v),
       xlab = v,
       freq = FALSE)
  
  curve(dnorm(x,
              mean = mean(bd_complete[[v]]),
              sd = sd(bd_complete[[v]])),
        add = TRUE,
        lwd = 2)
  
  qqnorm(bd_complete[[v]],
         main = paste("Q-Q plot -", v))
  qqline(bd_complete[[v]], lwd = 2)
}

par(mfrow = c(1, 1))


############################################################
# 10. Verificarea normalitatii univariate - Testul Jarque-Bera
############################################################

jarque_bera_f <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  
  S <- skewness_f(x)
  K <- kurtosis_f(x)
  
  JB <- n / 6 * (S^2 + (K^2 / 4))
  p_value <- pchisq(JB, df = 2, lower.tail = FALSE)
  
  return(c(JB = JB, p_value = p_value))
}

jb_results <- data.frame()

for (v in model_vars) {
  
  test <- jarque_bera_f(bd_complete[[v]])
  
  jb_results <- rbind(jb_results,
                      data.frame(
                        Variabila = v,
                        JB = test["JB"],
                        p_value = test["p_value"],
                        Decizie = ifelse(test["p_value"] < 0.05,
                                         "Respinge H0: variabila NU este normal distribuita",
                                         "Nu se respinge H0: normalitate acceptabila")
                      ))
}

jb_results


############################################################
# 11. Verificarea normalitatii univariate - Testul Kolmogorov-Smirnov
############################################################

ks_results <- data.frame()

for (v in model_vars) {
  
  x <- bd_complete[[v]]
  
  test <- ks.test(x,
                  "pnorm",
                  mean = mean(x),
                  sd = sd(x))
  
  ks_results <- rbind(ks_results,
                      data.frame(
                        Variabila = v,
                        D = as.numeric(test$statistic),
                        p_value = test$p.value,
                        Decizie = ifelse(test$p.value < 0.05,
                                         "Respinge H0: variabila NU este normal distribuita",
                                         "Nu se respinge H0: normalitate acceptabila")
                      ))
}

ks_results


############################################################
# 12. Normalizarea / standardizarea datelor in R
############################################################

#standardizare Z-score: medie 0, abatere standard 1
bd_z <- as.data.frame(scale(bd_complete[, model_vars]))

head(bd_z)
summary(bd_z)

#normalizare min-max: valori intre 0 si 1
minmax_f <- function(x) {
  (x - min(x)) / (max(x) - min(x))
}

bd_minmax <- as.data.frame(lapply(bd_complete[, model_vars], minmax_f))

head(bd_minmax)
summary(bd_minmax)


############################################################
# 13. Transformari posibile pentru variabile asimetrice
############################################################

bd_transformari <- bd_complete

for (v in model_vars) {
  
  x <- bd_complete[[v]]
  
  if (min(x, na.rm = TRUE) >= 0) {
    bd_transformari[[paste0(v, "_log1p")]] <- log1p(x)
    bd_transformari[[paste0(v, "_sqrt")]] <- sqrt(x)
  }
}

names(bd_transformari)
head(bd_transformari)


############################################################
# 14. Verificarea ipotezei de liniaritate
############################################################

par(mfrow = c(3, 3))

for (x_var in pred_vars) {
  
  plot(bd_complete[[x_var]],
       bd_complete[[y_var]],
       xlab = x_var,
       ylab = y_var,
       main = paste(y_var, "~", x_var))
  
  abline(lm(bd_complete[[y_var]] ~ bd_complete[[x_var]]),
         lwd = 2)
}

par(mfrow = c(1, 1))


############################################################
# 15. Matrice scatterplot pentru analiza de cale
############################################################

pairs(bd_complete[, path_vars],
      main = "Matrice scatterplot - variabile analiza de cale")


############################################################
# 16. Matricea de corelatie Pearson
############################################################

cor_matrix <- cor(bd_complete[, model_vars],
                  use = "complete.obs",
                  method = "pearson")

round(cor_matrix, 3)


############################################################
# 17. Testarea semnificatiei coeficientilor de corelatie
############################################################

#functie pentru matricea p-value a corelatiilor
cor_pmat_f <- function(data) {
  
  n <- ncol(data)
  p_mat <- matrix(NA, n, n)
  
  colnames(p_mat) <- colnames(data)
  rownames(p_mat) <- colnames(data)
  
  for (i in 1:n) {
    for (j in 1:n) {
      test <- cor.test(data[, i], data[, j], method = "pearson")
      p_mat[i, j] <- test$p.value
    }
  }
  
  return(p_mat)
}

p_cor_matrix <- cor_pmat_f(bd_complete[, model_vars])

round(p_cor_matrix, 4)


############################################################
# 18. Model RLM preliminar in R - doar pentru diagnostic
############################################################

model_rlm <- lm(anxiety_level ~ depression +
                  self_esteem +
                  sleep_quality +
                  bullying +
                  future_career_concerns +
                  study_load +
                  academic_performance +
                  peer_pressure +
                  social_support,
                data = bd_complete)

summary(model_rlm)


############################################################
# 19. Diagnostic grafic pentru modelul RLM preliminar
############################################################

par(mfrow = c(2, 2))

plot(model_rlm)

par(mfrow = c(1, 1))


############################################################
# 20. Verificarea multicoliniaritatii - VIF calculat manual
############################################################

# VIF = 1 / (1 - R2), unde R2 este obtinut prin regresia
# fiecarui predictor pe ceilalti predictori.

vif_f <- function(model) {
  
  X <- model.matrix(model)[, -1]
  vif_values <- numeric(ncol(X))
  names(vif_values) <- colnames(X)
  
  for (i in 1:ncol(X)) {
    
    y_aux <- X[, i]
    x_aux <- X[, -i, drop = FALSE]
    
    model_aux <- lm(y_aux ~ x_aux)
    r2_aux <- summary(model_aux)$r.squared
    
    vif_values[i] <- 1 / (1 - r2_aux)
  }
  
  return(vif_values)
}

vif_values <- vif_f(model_rlm)

vif_values


############################################################
# 21. Salvarea bazei complete pentru AMOS
############################################################

# Baza fara missing values pe variabilele analizate
write.csv(bd_complete,
          "StressLevelDataset_complete_for_AMOS.csv",
          row.names = FALSE)

# Optional: baza fara outlieri multivariati p1 < 0.001
bd_fara_outlieri_multiv <- bd_complete[!outlier_multivariat, ]

write.csv(bd_fara_outlieri_multiv,
          "StressLevelDataset_no_multivariate_outliers_optional.csv",
          row.names = FALSE)

dim(bd_complete)
dim(bd_fara_outlieri_multiv)
