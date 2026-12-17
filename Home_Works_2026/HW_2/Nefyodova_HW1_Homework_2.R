data(iris)
# versicolor
versicolor <- iris[iris$Species == "versicolor", ]
# Подсчитываем частоту встречаемости значений Sepal.Length
freq <- table(versicolor$Sepal.Length)
# Преобразуем таблицу частот в датафрейм
df_iris <- as.data.frame(freq)
# Переименовываем столбцы
names(df_iris) <- c("Sepal.Length", "Frequency")
# Преобразуем длину чашелистика в числовой формат
df_iris$Sepal.Length <- as.numeric(as.character(df_iris$Sepal.Length))
# Выводим полученный датафрейм
df_iris
# Проверяем общее количество наблюдений
sum(df_iris$Frequency)
# Экспорт в csv
write.csv(df_iris, "Data/iris_versicolor.csv", row.names = FALSE)
# Устанавливаем пакет для построения графиков
install.packages("ggplot2")
# Подключаем пакет
library(ggplot2)
# Строим столбчатую диаграмму частот
ggplot(df_iris, aes(x = factor(Sepal.Length), y = Frequency)) +
  geom_col(fill = "red", colour = "black") +
  labs(x = "Значение Sepal.Length",
       y = "Количество") +
  theme_bw()
# Сохраняем график в формате PNG
ggsave("Data/iris_versicolor.png",
       width = 10, height = 6, dpi = 300)