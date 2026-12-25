#Разоренчикова Алина
#Вариант №3

#Часть 1

#Используем библиотеку dplyr
#Делаем cyl фактором через mutate()
#Считаем значения переменных расхода топлива mpg

library(dplyr)

mtcars %>%
  mutate(cyl = as.factor(cyl)) %>%
  group_by(cyl) %>%
  summarise(
    Min = min(mpg),
    Q1 = quantile(mpg, 0.25),
    Median = median(mpg),
    Q3 = quantile(mpg, 0.75),
    Max = max(mpg)
  )


#Часть 2

#Делаем боксплот в ggplot2

library(ggplot2)

ggplot(mtcars) +
  geom_boxplot(aes(x = as.factor(cyl), y = mpg), fill = "grey") +
  labs(x = "Cylinders", y = "MPG") +
  theme_bw()


#Часть 4

#Вычисляем выборочные средние и среднеквадратичные отклонения

mtcars %>%
  mutate(cyl = as.factor(cyl)) %>%
  group_by(cyl) %>%
  summarise(
    Mean = mean(mpg),
    SD = sd(mpg)
  )


#Часть 3

#Сперва загружаем данные (тут возникла проблема с чтением датафрейма, пришлось применять read_delim, чтобы всё заработало)
library(readr)
dataset_variant_3 <- read_delim("C:/Users/Alina/Desktop/Mat_met_2026/Data/dataset_variant_3.csv")
View(dataset_variant_3)

#Смотрим датафрейм, проверяем имена и типы столбцов
str(dataset_variant_3)

op <- par(mfrow = c(1, 2))

#Строим гистограмму и Q-Q график для Var1, чтобы проверить нормальность распределения
qqnorm(dataset_variant_3$Var1, main = "QQ-plot: Var1")
qqline(dataset_variant_3$Var1, col = "red", lwd = 2)
hist(dataset_variant_3$Var1, main = "Гистограмма: Var1", xlab = "Var1")

#Проделываем то же самое с остальными столбцами
qqnorm(dataset_variant_3$Var2, main = "QQ-plot: Var2")
qqline(dataset_variant_3$Var2, col = "red", lwd = 2)
hist(dataset_variant_3$Var2, main = "Гистограмма: Var2", xlab = "Var2")

qqnorm(dataset_variant_3$Var3, main = "QQ-plot: Var3")
qqline(dataset_variant_3$Var3, col = "red", lwd = 2)
hist(dataset_variant_3$Var3, main = "Гистограмма: Var3", xlab = "Var3")

qqnorm(dataset_variant_3$Var4, main = "QQ-plot: Var4")
qqline(dataset_variant_3$Var4, col = "red", lwd = 2)
hist(dataset_variant_3$Var4, main = "Гистограмма: Var4", xlab = "Var4")

qqnorm(dataset_variant_3$Var5, main = "QQ-plot: Var5")
qqline(dataset_variant_3$Var5, col = "red", lwd = 2)
hist(dataset_variant_3$Var5, main = "Гистограмма: Var5", xlab = "Var5")

#Анализ получившихся графиков н нормальность распределения

#Var1
#Не подчиняется нормальному распределению
#Несмотря на то что большая часть данных находится на теоретической прямой, тут
#мы видим сильный выброс со значением больше 8, который создаёт сильную ассиметрию

#Var2
#Скорее всего подчиняется нормальному распределению
#Основная часть данных лежит в диапазоне от -2 до 2, находясь на теоретической прямой
#Отклонения также присутствуют на обоих графиках, но они достаточно незначительные

#Var3
#Не подчиняется нормальному распределению
#Очень заметная ассиметрия на гистограмме, точки сильно отклоняются от теоретической ассиметрии

#Var4
#Не подчиняется нормальному распределению
#По гистограмме видим, что она бимодальна
#Да и точки сильно отклоняются от теоретической прямой

#Var5
#Скорее подчиняется нормальному распределению
#Основная часть данных лежит на теоретической прямой, и гистограмма симметрична относительно центра
#Однако тут есть единичный экстремальный выброс, но он не кажется сильно критичным