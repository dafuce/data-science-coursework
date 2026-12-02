# Daniel Fuertes
# Oscar Moreno
# Marc Torres

# Práctica 3 Estadística - Regresión

# install.packages("olsrr")
# install.packages(c("car","effects"))
# install.packages(c('pbkrtest', 'lme4'))
# install.packages('nloptr')

library(olsrr)
library(car)

# 3

pisos <- read.table("/home/daniel/Documents/Master/Data Science/data-science-coursework/data/bcn_pisos.txt", header = TRUE, sep = "\t")
pisos <- unique(pisos)

pisos$Dist <- as.factor(pisos$Dist)
pisos$Tipus <- as.factor(pisos$Tipus)
pisos$Ascens <- as.factor(pisos$Ascens)
pisos$ExtInt <- as.factor(pisos$ExtInt)
pisos$Reforma <- as.factor(pisos$Reforma)
pisos$Estat <- as.factor(pisos$Estat)
pisos$Planta <- as.factor(pisos$Planta)
levels(pisos$Dist) <- c("Ciutat Vella", "Eixample", "Gràcia","Horta","Les Corts","Nou Barris","Sant Andreu","Sant Martí","Sants","Sarrià")
levels(pisos$Tipus) <- c("Bloque", "Manzana")
levels(pisos$Ascens) <- c("No", "Sí")
levels(pisos$ExtInt) <- c("Exterior", "Interior")
levels(pisos$Reforma) <- c("En obra", "Obra Nueva", "Reciente", " > 20 años", " < 15 años", " < 20 años"," < 10 años", " < 5 años", "Sin reformar")
levels(pisos$Estat) <- c("Muy malo", "Malo", "Normal", "Bueno", "Muy bueno")

str(pisos)

set.seed(123) # Para reproducibilidad
n <- nrow(pisos)
train_indices <- sample(1:n, size = 2*n/3)
train <- pisos[train_indices, ]
test <- pisos[-train_indices, ]

# 4

# listamos las variables numéricas
train_num <- train[, vapply(train, is.numeric, logical(1)), drop = FALSE] # quitamos datos no numéricos


# Plot sencillo para las variables numéricas frente a Valor
variables_numericas <- setdiff(names(train_num), "Valor")

par(mfrow = c(ceiling(5 / 2), 2))
for (variable in variables_numericas) {
     plot(train_num[[variable]], train_num$Valor / 1e6, # divido a millones
                xlab = NA, ylab = "MPtas.", main = variable )
}

# Boxplots de Valor para las variables categóricas frrente a Valor
variables_categoricas <- c("Estat", "Planta", "Dist", "Tipus", "Ascens", "ExtInt", "Reforma")

par(mfrow = c(ceiling(5 / 2), 3))
     for (variable in variables_categoricas) {
            boxplot(I(train$Valor / 1e6) ~ train[[variable]],
                 xlab = NA, ylab = "MPtas.", main = variable, drop = FALSE, las = 2 )
}

# Codificamos las variables categóricas con indicadores binarios, usando
# la primera categoría como referencia para evitar colinealidad.

dummy_train <- model.matrix(~ ., data = train[variables_categoricas], na.action = na.pass)[, -1, drop = FALSE]
dummy_test <- model.matrix(~ ., data = test[variables_categoricas], na.action = na.pass)[, -1, drop = FALSE]
colnames(dummy_train) <- make.names(colnames(dummy_train), unique = TRUE)
colnames(dummy_test) <- colnames(dummy_train)
estat_columns <- grep("^Estat", colnames(dummy_train), value = TRUE)
train <- cbind(train[, !names(train) %in% variables_categoricas, drop = FALSE], dummy_train)
test <- cbind(test[, !names(test) %in% variables_categoricas, drop = FALSE], dummy_test)

str(train)

data.frame(
     Variable = names(train)[names(train) != "Valor"],
     Correlacion = as.numeric(cor(train$Valor, train[, names(train) != "Valor", drop = FALSE]))
)


# 5

model1 <- lm(Valor ~ Superf, data = train)
summary(model1)

model2 <- lm(Valor ~ Superf + Dorm, data = train)
summary(model2)

anova(model1, model2)

# 6 Usar library olsrr para conseguir el mejor modelo de regresión

names(train)

# bestval <- ols_step_best_subset(lm(Valor ~ ., data = train)) # en mi laptop no puedo tirarlo con todas

bestval$metrics$predictors


cbind(bestval$metrics$n,bestval$metrics$predrsq) # 9 predictores es el mejor con Rpred es 0.9355414, aunque con 4 presictores ya tenemos 0.9305103

cbind(bestval$metrics$n,bestval$metrics$rsquare)

cbind(bestval$metrics$n,bestval$metrics$aic)

cbind(bestval$metrics$n,bestval$metrics$predictors) # Superf Banys Estat ValSol

# stepwise

valallpredictors <- lm(Valor ~ ., data = train)

stepval <- step(valallpredictors)

# Lineplot de R^2 y R^2 de predicción según el número de regresores, no se ve bien
plot(bestval$metrics$n, bestval$metrics$rsquare, type = "b", pch = 16, col = "blue",
     xlab = "Número de regresores", ylab = NA,
     ylim = c(0.75,0.95), na.rm = TRUE, xlim = c(1,10))
lines(bestval$metrics$n, bestval$metrics$predrsq, type = "b", pch = 17, col = "red")
legend("bottomright", legend = c("R cuadrado", "R cuadrado predicho"),
       col = c("blue", "red"), pch = c(16, 17), lty = 1)



model <- lm(reformulate(c("Superf", "Banys", estat_columns, "ValSol"), response = "Valor"), data = train)
summary(model)

# 7 Análisis de residuos

par(mfrow = c(2, 2))
plot(model) # se observa que hay outliers y posibles problemas de heterocedasticidad

# Vamos a repetir el ajuste del modelo excluyendo los outliers identificados
# Usamos


library(DescTools)

outliers.scores <- LOF(scale(train), k = 5)
outlier <- order(outliers.scores, decreasing=T)[1:10]
cbind(outliers.scores[outlier], train_num[outlier,])

train_num_no_outliers <- train_num[-outlier,] # por como identificamos los outliers, solo elinamos uno

# 8 Valor de R^2 de predicción

pred_r2 <- 1 - sum((test$Valor - predict(model, newdata = test))^2) / sum((test$Valor - mean(test$Valor))^2)
pred_r2

# 9 Ver las predicciones sobre el conjunto de test

predictions <- predict(model, newdata = test, interval = "confidence", level = 0.95)
cbind(Valor_real = test$Valor[1:10], predictions[1:10, ]) # Predicción e intervalo de confianza del 95% para las primeras 10 observaciones