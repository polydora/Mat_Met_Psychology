# Задание 1. Получение справки
# Какой параметр функции Anova() из пакета car определяет объект, который функция получает на входе.
# Ответ: параметр mod.

# Задание 2. R как калькулятор, математические операции
log((180 / sqrt(2) - cos(pi) / 11^(1/4)) / (10 + exp(1))^5, base = 4)

# Задание 3. Переменные и оформление кода
install.packages("readxl")
library(readxl)
cat <- read_excel("C:/Users/Арентр/Documents/Mat_met_bio/Data/catsM.xlsx")
str(cat)
Model <- lm(Hwt ~ Bwt, data = cat)
summary(Model)
par(mfrow = c(2, 2))
plot(Model, page = 1)

#Задание 4. Векторы
n <- round(runif(1, min = 10, max = 50),0)
vector <- round(rnorm(n, 0, 1), 0)
#1. Количество чисел в нем
length(vector)
#2. Медиану в этом векторе.
median(vector)
#3. Среднеквадратичное отклонение для данного вектора
sqrt(mean((vector - mean(vector))^2))
#4. Одновременно и максимальное и минимальное значение для данного вектора.
range(vector)

#Задание 5. Датафреймы
df <- data.frame(Var_1 = rep(letters[11:19], each =2), Var_2 = seq(10, 1000, length.out = 18), Var_3 = NA)
df
df[1:6, ]
df[df$Var_1 %in% c("k", "s", "r"), ]
df[, c("Var_1", "Var_3")]

#Задание 6. Сохранение данных из датафрейма в файл (тут я гуглила)
write.csv(df, file = "C:/Users/Арентр/Documents/Mat_met_bio/df.csv", row.names = FALSE)
