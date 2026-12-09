#ДЗ 1, Вариант 1
#Илькова
#Задание 1
#Параметр функции Anova() из пакета car, который определяет объект, получаемый функцией на входе это аргумент mod.
#Задание 2
log((180 / sqrt(2) - cos(pi) / 11^(1/4)) / (10 + exp(1))^5, base = 4)
#Задание 3
install.packages("readxl") #устанавливаем пакет readxl для чтения Excel-файлов
library(readxl) #подключаем библиотеку
cat <- read_excel("Data/catsM.xlsx") #читаем файл и сохраняем таблицу в объект cat
str(cat) #структура таблицы 
Model <- lm(Hwt ~ Bwt, data = cat) #модель таблицы: вес сердца (Hwt) в зависимости от веса тела (Bwt)
par(mfrow = c(2, 2)) #делим окно графиков на 4 части перед тем как визуализировать данные
plot(Model, page = 1) #графики модели
summary(Model) #итоги
#Задание 4
n <- round(runif(1, min = 10, max = 50),0)
vector <- round(rnorm(n, 0, 1), 0)
length(vector) #количество элементов
median(vector) #медиана
sd(vector) #стандартное отклонение
range(vector) #минимум и максимум
#Задание 5
df <- data.frame (Var_1 = rep(letters[11:19], each =2), 
                 Var_2 = seq(10, 1000, length.out = 18), 
                 Var_3 = NA)

df
# 1.Переименовываем столбцы
names(df) <- c("Var_One", "Var_Two", "Var_Three")
head(df)   # смотрим первые строки, чтобы сравнить с примером из файла дз

# 2.Оставляем только строки, где Var_One равна k, s или r
df[df$Var_One %in% c("k", "s", "r"), ]

# 3.Оставляем только первый и третий столбцы
df[, c(1, 3)]

#Задание 6
write.csv(df, "df.csv", row.names = FALSE)   #сохраняем таблицу df в файл df.csv
