install.packages("readxl")

library(readxl)

install.packages("randomForest")

library(randomForest)

data <- read_excel("C:\\Users\\kevin\\Downloads\\base-de-datos-violencia-intrafamiliar-ano-2024_v3.xlsx")

datar <- data[, c("HEC_TIPAGRE", "VIC_EDAD", "VIC_ESCOLARIDAD", "VIC_TRABAJA", "VIC_OCUP","AGR_SEXO", "AGR_EDAD",
                  "AGR_ESCOLARIDAD","AGR_EST_CIV","AGR_TRABAJA","AGR_OCUP")]


datar$HEC_TIPAGRE <- as.factor(datar$HEC_TIPAGRE)

datar <- na.omit(datar)

set.seed(100)

datar <- datar[sample(1:nrow(datar)),]

index <- sample(1:nrow(datar), 0.8*nrow(datar))

train <- datar[index,]
test <- datar[-index,]


bosque <- randomForest(HEC_TIPAGRE ~
                         AGR_SEXO+
                         AGR_EDAD+
                         AGR_ESCOLARIDAD+
                         AGR_TRABAJA+
                         AGR_OCUP,
                  data = train, 
                  ntree = 100,
                  mtry = 2
                )

prueba <- predict(bosque, test)

matriz <- table(test$HEC_TIPAGRE, prueba)

pre <- sum(diag(matriz))/sum(matriz)
pre

plot(bosque)


