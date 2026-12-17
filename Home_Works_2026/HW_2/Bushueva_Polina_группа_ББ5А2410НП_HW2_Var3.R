#Бушуева_Полина_группа_ББ5А24/10НП_HW2_Var3

#Домашнее задание №2
#Первая часть ДЗ
#Откройте датасет iris. Это данные по измерению размеров нескольких частей цветка у трех видов ирисов: setosa, versicolor, virginica.

data(iris)

iris

#Каждый должен взять себе (отфильтровать) только одну часть данных.
#Вариант 3 Работает с видом “virginica”.
# посчитать сколько раз в полученном датасете встретилось каждое из значений в переменной iris$Sepal.Length.
#создать датафрейм, в котором в первой колонке будут стоять значения переменной iris$Sepal.Length, а во второй колонке будет указано сколько раз встретилось данное значение.

library(dplyr)

  iris|>
  filter(iris$Species == "virginica")|>
  group_by(Sepal.Length) |>
  summarise(Frequency = n() ) ->Iris_virginica
  
  Iris_virginica

  #сохранение датасета
  
  #write.csv(Iris_virginica, "C:/мат_мет2026/Data/Iris_virginica.csv")

  #Вторая часть ДЗ
  #Построение графика
  
library(ggplot2)

ggplot(data = Iris_virginica, aes(x=factor(Sepal.Length), y=Frequency) ) +
    geom_col(fill = "green", color = "black") +
    theme_bw()+
    labs(x = "Значение.Sepal.Length", y = "Количество")
  
#Задания для самостоятельной работы с пакетом ggplot2

#Задание 1
#Нарисуйте график, соответствующий следующей функции
#\[ y = 2 \cdot x^2 + 4 \cdot x + 50 \]

library(ggplot2)

function1<- function(x) 2 * x^2 + 4 * x + 50 

ggplot() +
  geom_function(fun=function1, xlim =c(-10,0), colour = "blue", linetype=1, linewidth=2) +
  geom_function(fun=function1, xlim =c(0,10), colour = "red", linetype=2, linewidth=2) +
  ylim(0,300) +
  theme_bw()
 
 #Задание 2
 #Выполните следующий код, который симулирует выборку из генеральной совокупности с двумерным нормальным распределением
 
 set.seed(12345)
 
 df <- data.frame(X = rnorm(1000, 1, 5), Y = rnorm(1000, 2, 5)) 

 #Визуализируйте двумерное нормальное распределение

 library(ggplot2)
 
  ggplot(df, aes(x=X, y=Y),) +
    stat_density_2d (geom="polygon", aes(fill= after_stat(level))) +
  scale_fill_gradient(low="yellow", high="red") +
    geom_point(size = 0.5) +
    theme_bw() +
  theme(legend.position ="left")
  
  