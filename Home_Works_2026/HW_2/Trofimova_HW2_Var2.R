#Установка и загрузка пакетов

install.packages("ggplot2")
library(ggplot2)

#Загрузка исходных данных

data(iris)
str(iris)
head(iris)

# Фильтрация данных по виду versicolor и подсчет частот переменной Sepal.Length выполнены в Гугл Таблицах
# Чтение полученных данных
iris_freq <- read.table(file = file.choose(), sep = ",", dec = ",", header = TRUE)

# Структура данных
str(iris_freq)
head(iris_freq)

# Проверка количества наблюдений
sum(iris_freq$Frequency)

# Визуализация данных
theme_set(theme_bw())
Plot_1 <-
  ggplot(data = iris_freq, aes(x = factor(Sepal.Length), y = Frequency)) +
  geom_col(fill = "green", color = "black")
Plot_1

# Изменение подписей осей
Plot_2 <-
  Plot_1 +
  labs(x = "Значение Sepal.Length", y = "Количество")
Plot_2

# Сохранение рисунка в файл
ggsave("Trofimova_HW2_Var2.png", plot = Plot_2, width = 7, height = 5, dpi = 192)

# Задания повышенной сложности
# Задание 1. График функции
# Создание данных

x <- seq(-10, 10, by = 1)
y <- 2 * x^2 + 4 * x + 50
parabola <- data.frame(x, y)

# Структура данных

str(parabola)
head(parabola)

# Визуализация данных

theme_set(theme_bw())
Plot_3 <-
  ggplot(data = parabola, aes(x = x, y = y)) +
  geom_line(data = subset(parabola, x <= 0), color = "blue", linewidth = 1.96) +
  geom_line(data = subset(parabola, x >= 0), color = "red", linewidth = 1.96, linetype = "22") +
  ylim(0, NA)
Plot_3

# Сохранение рисунка в файл

ggsave("parabola.png", plot = Plot_3, width = 7, height = 3, dpi = 192)


# Задание 2
# Создание данных

set.seed(12345)
df <- data.frame(X = rnorm(1000, 1, 5), Y = rnorm(1000, 2, 5))

# Структура данных

str(df)
head(df)

# Визуализация данных

theme_set(theme_bw())
Plot_4 <-
  ggplot(data = df, aes(x = X, y = Y)) +
  stat_density_2d(aes(fill = after_stat(level)), geom = "polygon", binwidth = 0.0005) +
  scale_fill_gradient(low = "yellow", high = "red") +
  geom_point(shape = ".") +
  xlim(-20, NA) +
  theme(legend.position = "inside", legend.position.inside = c(0.1, 0.7))
Plot_4

# Сохранение рисунка в файл

ggsave("density.png", plot = Plot_4, width = 7, height = 3, dpi = 192)