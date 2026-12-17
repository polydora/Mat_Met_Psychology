#Разоренчикова Алина
#Вариант №3

#Первая часть дз

#Открываем датасет iris
data(iris)
View(iris)

#Отфильтруем только virginica
iris_virginica <- subset(iris, Species == "virginica")

#Теперь выбираем столбец Sepal.Length из iris_virginica
lengths <- iris_virginica$Sepal.Length

#Считаем частоту каждого значения
counts_table <- table(lengths)

#И делаем из результатов датафрейм
result_virginica <- as.data.frame(counts_table)
View(result_virginica)
#На всякий случай ещё вручную пересчитала результаты, 
#они сошлись с представленными в получившемся датафрейме

#Сохраняем полученный датасет как .csv
write.csv(result_virginica, "virginica_sepal_length.csv", row.names = FALSE)


#Вторая часть дз

#Подключаем библиотеку ggplot2
library(ggplot2)

#Строим график, а именно столбчатую диаграмму
#Также настраиваем ширину интервала, цвет и заливку
ggplot(data = iris_virginica, aes(x = Sepal.Length)) +
  geom_histogram(binwidth = 0.1, fill = "green", colour = "black") +
  labs (
    x = "Sepal.Length",
    y = "Количество"
  ) +
  theme_bw()
