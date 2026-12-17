#Домашнее задание №1
# Задание 1. Получение справки
# Параметр distance функции metaMDS() из пакета vegan отвечает
# за выбор меры различия между сравниваемыми объектами.

# Задание 2. R как калькулятор, математические операции
result <- log2((2 * asin(sqrt(0.5)) * (180 / pi) - 11^(1/4)) /
               ((10 + exp(2)) * 50))
print(result)

# Задание 3. Переменные и оформление кода
summary(Model)
plot(Model, page = 1)
cat <- read_excel("C:\Users\Lain\Desktop\R_Homework\Data\catsM.xlsx")
Model <- lm(Hwt ~ Bwt, data = cat)
par(mfrow = c(2, 2))
library(readxl)
str (cat)
install.packages("readxl")

# Задание 4. Векторы
# Генерируем случайное целое число от 10 до 50 — длину вектора.
n <- round(runif(1, min = 10, max = 50), 0)
# Генерируем n значений из нормального распределения (среднее 0,
# стандартное отклонение 1) и округляем их до целых чисел.
vector <- round(rnorm(n, 0, 1), 0)
print(vector)
# 1. Количество элементов в векторе.
print(length(vector))
# 2. Среднее арифметическое.
print(mean(vector))
# 3. Выборочное среднеквадратическое (стандартное) отклонение.
print(sd(vector))
# 4. Минимальное и максимальное значения одновременно.
print(range(vector))

# Задание 5. Датафреймы

df <- data.frame(Var_1 = rep(letters[1:9], each =2), Var_2 = seq(1, 100, length.out = 18), Var_3 = NA)
df
#Переименовываем столбцы датафрейма
names(df) <- c("Var_One", "Var_Two", "Var_Thr")
df
# Выбираем строки, в которых Var_One принимает значения i, c, f
df[df$Var_One %in% c("i", "c", "f"), ]
# Выбираем только столбцы Var_One и Var_Thr
df[, c("Var_One", "Var_Thr")]

# Задание 6. Экспорт в xlsx
# Устанавливаем пакет для записи файлов Excel
install.packages("writexl")
# Подключаем пакет
library(writexl)
# Сохраняем датафрейм df в формате .xlsx
write_xlsx(df, "Data/df.xlsx")
