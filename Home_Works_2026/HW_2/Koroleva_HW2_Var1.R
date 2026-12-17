#   Домашнее задание по языку R (матметоды в биологии)

#   Королева Ирина группа ББ5А24/10 НП

#   Вариант 1 


#        1 ЧАСТЬ ЗАДАНИЯ

# загружаем данные
data("iris")

# просматриваем таблицу
View(iris)

# смотрим структуру
str(iris)
 
# выбираем ирисы вида setosa
setosa <- iris[iris$Species=="setosa",]

# просматриваем таблицу
View(setosa)

# подсчитываем частоту значений длины чашелистика
freq <- table(setosa$Sepal.Length)

# выводим результат
freq

# преобразуем частоты в датафрейм
df <- as.data.frame(freq)

# переименовываем столбцы
names(df) <-c("Sepal.length","Frequency")

# просматриваем таблицу
View(df)

# проверяем структуру данных
str(df)

# преобразуем количественную переменную (длина чашелистика) в числовую
df$Sepal.length <- as.numeric(as.character(df$Sepal.length))

# проверяем структуру
str(df)

# проверяем общее кол-во наблюдений
sum(df$Frequency)

# сохраняем таблицу в CSV
write.csv(df, "Data/iris_setosa.csv", row.names = FALSE)

# проверяем наличие файла
file.exists("Data/iris_setosa.csv")



#        2 ЧАСТЬ

# подключаем пакет для построения графиков
library(ggplot2)

# задаем данные и оси графика,строим и оформляем диаграмму 
ggplot(data = df, aes(x = factor(Sepal.length), y = Frequency))+
  geom_col(fill = "green", colour = "black") +
  labs(x = "Значение Sepal.length", y = "Количество") +
    theme_bw()
# сохраняем график
ggsave("Data/iris_setosa.png", width = 8,
                               height = 6,
                               dpi = 300)
# проверяем
file.exists("Data/iris_setosa.png")




#        3 ЧАСТЬ

#       1 задание


# создаем последовательность X
x <-seq(-10, 10, by = 0.1)

# вычисляем Y
y <- 2*x^2+4*x+50

# создаем датафрейм
df1 <- data.frame(x,y)

# просматриваем таблицу
head(df1)

# выделяем левую и правую части графика
left <- df1[df1$x<=0,]
right <-df1[df1$x>= 0,]

# строим график
ggplot(data = df1, aes(x=x, y=y)) +
  geom_line(data = left, colour = "blue", 
              linewidth = 1) +
  geom_line(data= right, colour = "red",
            linewidth = 1, linetype = "dashed") +
  theme_bw() +
    ylim(0,300)


#       2 задание

# задаем начальное состояние генератора случайных чисел
set.seed(12345)

# создаем случайную выборку
df2 <- data.frame(x = rnorm(1000, 1, 5), 
                  y = rnorm(1000, 2, 5))
# проверяем структуру
str(df2) 

# строим диаграмму рассеяния
ggplot(data = df2, aes(x=x, y=y)) +
  geom_point(size = 0.3) +
  theme_bw()

# строим график плотности распределения
ggplot(data = df2, aes(x=x, y=y)) +
  stat_density_2d(aes(fill = after_stat(level)),
                  geom = "polygon") +
  geom_point(size = 0.3) +
  scale_fill_gradient(low = "yellow", high = "red") +
#     theme_bw()
  
# настраиваем легенду
labs(x="X", y = "Y") +
  theme_bw() +
  theme(legend.position = "inside", legend.position.inside = c(0.1,0.8))

