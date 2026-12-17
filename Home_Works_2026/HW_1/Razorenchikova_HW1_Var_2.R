#Разоренчикова Алина

#Задание №1

#Устанавливаем библиотеку vegan и затем используем help для metaMDS()
install.packages("vegan", dependencies = TRUE)
?vegan::metaMDS
#Нужный нам параметр это distance


#Задание №2

#Его выполнить затруднительно, тк пример на сайте не прогрузился


#Задание №3

#Правильный порядок для выполнения кода вышел таким:

install.packages("readxl")
library(readxl)
cat <- read_excel("C:/Users/Alina/Desktop/Mat_met_2026/Data/catsM.xlsx")
str(cat)
Model <- lm(Hwt ~ Bwt, data = cat)
par(mfrow = c(2, 2))
plot(Model, page = 1)
summary(Model)


#Задание №4

n <- round(runif(1, min = 10, max = 50),0)
vector <- round(rnorm(n, 0, 1), 0)

#Количество чисел:
length(vector)

#Среднее значение:
mean(vector)

#Срднеквадратичное отклонение:
sd(vector)

#Одновременно и максимальное и минимальное значение:
range(vector)


#Задание №5

df <- data.frame (Var_1 = rep(letters[1:9], each =2),
                  Var_2 = seq(1, 100, length.out = 18), 
                  Var_3 = NA)
df
#Создали датафейм по уже данному коду; теперь переименовываем столбцы
names(df) <- c("Var_One", "Var_Two", "Var_Thr")

#Выбираем строки, где Var_One будет равна i, c и f
df[df$Var_One %in% c("i", "c", "f"), ]

#Выбираем только переменные Var_One и Var_Thr из df
df[, c("Var_One", "Var_Thr")]


#Задание №6

#Сохраняем df на компьютер в формате .xlsx
install.packages("writexl")
library(writexl)
write_xlsx(df, "df.xlsx")
