install.packages("arules")
library(arules)
install.packages("genero")
library(genero)

data = read.csv('C:/Users/kevin/OneDrive/Documentos/data.csv', sep=";", fileEncoding = "latin1")
data$cui <- format(data$cui, scientific = FALSE)

data

subset(data, nota> 60)

data$nota[data$nota == "SDE"] <- -1
data$final[data$final == "SDE"] <- -1
data$final[data$final == "NSP"] <- -2

genero("ANA")

data$nombre1 <- sapply(strsplit(data$nombre, " "), `[`, 1)
data$nombre2 <- sapply(strsplit(data$nombre, " "), `[`, 2)

data$genero <- genero(data$nombre1)

subset(data, is.na(data$genero))

data$genero <- ifelse(is.na(data$genero), genero(data$nombre2), data$genero)

data[77, "genero"] <- "male"
data[113, "genero"] <- "male"
data[119, "genero"] <- "famale"
data[120, "genero"] <- "male"
data[179, "genero"] <- "famale"
data[185, "genero"] <- "male"
data[202, "genero"] <- "male"
data[225, "genero"] <- "male"
data[250, "genero"] <- "male"
data[276, "genero"] <- "famale"
data[363, "genero"] <- "famale"
data[473, "genero"] <- "famale"
data[487, "genero"] <- "male"
data[566, "genero"] <- "male"
data[609, "genero"] <- "famale"
data[610, "genero"] <- "famale"
data[658, "genero"] <- "male"
data[669, "genero"] <- "famale"
data[670, "genero"] <- "famale"
data[679, "genero"] <- "famale"


data$genero <- ifelse(data$genero == "male", 1,2)

data$anio_carne <-substr(data$carne, start = 1, stop=4)

subset(data, anio_carne > 8000)

data[47, "anio_carne"] <- 1992
data[91, "anio_carne"] <- 1986
data[92, "anio_carne"] <- 1996
data[287, "anio_carne"] <- 1992
data[391, "anio_carne"] <- 1983
data[392, "anio_carne"] <- 1992
data[393, "anio_carne"] <- 1995
data[394, "anio_carne"] <- 1996
data[496, "anio_carne"] <- 1983
data[497, "anio_carne"] <- 1995
data[498, "anio_carne"] <- 1996
data[580, "anio_carne"] <- 1983
data[639, "anio_carne"] <- 1995
data[640, "anio_carne"] <- 1996

data$edad <- as.integer(data$anio)-as.integer(data$anio_carne)+18

data_research <- data[, c("lab", "zona", "final", "nota", "anio", "sem", "genero", "edad")]

data_research

library(randomForest)

data_research$gana = ifelse(data$nota > 60, 1, 0)

data_research$gana <- as.factor(data_research$gana)

set.seed(100)

data_research <- data_research[sample(1:nrow(data_research)),]

index <- sample(1:nrow(data_research), 0.80*nrow(data_research))

train <- data_research[index,]
test <- data_research[-index,]


bosque <- randomForest(gana ~
                         edad +
                         genero +
                         sem,
                       data = train, 
                       ntree = 200,
                       mtry = 3
)

prueba <- predict(bosque, test)
prueba
matriz <- table(test$gana, prueba)
matriz
pre <- sum(diag(matriz))/sum(matriz)
pre


persona <- data.frame(
  edad =c(20),
  genero = c(1),
  sem = c(1)
)

result <- predict(bosque, persona, type = "prob")
result

plot(bosque)
