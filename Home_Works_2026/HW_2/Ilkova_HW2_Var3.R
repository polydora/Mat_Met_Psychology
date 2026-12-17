# Домашнее задание 2, Вариант 3 (virginica)

library(ggplot2)   # подключаем пакет для графиков

# Часть 1 
data(iris)   # загружаем встроенный датасет iris

virginica <- iris[iris$Species == "virginica", ] # оставляем только строки с видом virginica, тк у меня 3 вариант

freq <- as.data.frame(table(virginica$Sepal.Length)) # считаем, сколько раз встречается каждое значение Sepal.Length

names(freq) <- c("Sepal.Length", "Frequency") # даём столбцам названия
freq   # смотрим результат

write.csv(freq, "Ilkova_HW2_Var3.csv", row.names = FALSE) # сохраняем таблицу в csv

# Часть 2
ggplot(freq, aes(x = Sepal.Length, y = Frequency)) +   # что по осям
  geom_col(fill = "green", color = "black") +           # зелёные столбики с чёрной обводкой
  labs(x = "Значение Sepal.Length", y = "Количество") +  # подписи осей
  theme_bw()                                            # белый фон с сеткой