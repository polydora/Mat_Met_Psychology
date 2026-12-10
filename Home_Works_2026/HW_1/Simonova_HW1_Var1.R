# Задание №1 Получение справки
# Устанавливаем библиотеку car
install.packages("car", dependencies = TRUE)
library(car)
# Дальше идём в help функции Anova() из пакета car
?car::Anova
# Параметр называется mod (от слова "model").

# Задание №2 R как калькулятор, математические операции
log((180 / sqrt(2) - cos(pi) / 11^(1/4)) / (10 + exp(1))^5, base = 4)

# Задание №3 Переменные и оформление кода
install.packages("readxl")
library(readxl)
getwd()
cat <- read_excel("C:/R mat met/Mat_met/Data/catsM.xlsx")
str(cat)
Model <- lm(Hwt ~ Bwt, data = cat)
par(mfrow = c(2, 2))
plot(Model, page = 1)
summary(Model)

# Задание №4 Векторы
n <- round(runif(1, min = 10, max = 50),0)
vector <- round(rnorm(n, 0, 1), 0)
# Количество чисел в векторе
length(vector)
# Медиана
median(vector)
# Среднеквадратичное отклонение
sd(vector)
# Одновременно максимальное и минимальное значение
range(vector)

# Задание №5 Датафреймы
# Создаем датафрейм
df <- data.frame(
  Var_1 = rep(letters[11:19], each = 2), 
  Var_2 = seq(10, 1000, length.out = 18), 
  Var_3 = NA
)
df
# Названия уже правильные, ничего не меняем
# Выбираем строки, где Var_1 принимает значения k, s, r.
df[df$Var_1 %in% c("k", "s", "r"), ]
# Выбираем только переменные Var_1 и Var_3.
df[, c("Var_1", "Var_3")]

# Задание №6 Сохранение данных из датафрейма в файл 
write.csv(df, file = "C:/R mat met/Mat_met/df.csv", row.names = FALSE)
