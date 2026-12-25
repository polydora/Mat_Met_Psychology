#          Домашнее задание № 3
#             Королева Ирина

#               Вариант 1

#         Описательная статистика

#               задание 1

# устанавливаем пакеты для вычисления статистик и группировки данных

# install.packages(c("dplyr", "tidyr"))


# подключаем пакеты

library(dplyr)
library(tidyr)

# вычисляем минимум, максимум, 1й и 3й квартили и медиану
# длины лепестков для каждого вида ирисов
# преобразуем результаты в широкий формат


iris|>
  group_by(Species) |>
  reframe(
    quantile = names(quantile(Petal.Length)),
    value = quantile(Petal.Length)) |>
  pivot_wider(names_from = quantile,
    values_from = value)

#         задание 2

# устанавливаем и подключаем пакет для построения графиков

# install.packages("ggplot2")

library(ggplot2)

# строим диаграмму "ящик с усами" для длины лепестков 3х видов ирисов

ggplot(data = iris, aes(x = Species, y = Petal.Length)) +
  geom_boxplot(fill = "grey") +
  theme_bw()


#         задание 3

# определяем какие из переменных подчиняются нормальному распределению

# install.packages("car")

library(car)

df <- read.table("dataset_variant_1.csv", 
                 header = TRUE, 
                 sep = ";")

# проверим распределение Var 1-5

par(mfrow = c(1,2))
    hist(df$Var1, nclass = 30, 
        main = "Var1")
    
qqPlot(df$Var1, id = FALSE)
    par(mfrow = c(1,1))

# Var2
    
par(mfrow = c(1,2))
    hist(df$Var2, nclass = 30, 
         main = "Var2")
    
qqPlot(df$Var2, id = FALSE)
    par(mfrow = c(1,1))

# Var3
    
par(mfrow = c(1,2))
    hist(df$Var3, nclass = 30, 
         main = "Var3")
    
qqPlot(df$Var3, id = FALSE)
    par(mfrow = c(1,1))
    
# Var 4
    
par(mfrow = c(1,2))
    hist(df$Var4, nclass = 30, 
         main = "Var4")
    
qqPlot(df$Var4, id = FALSE)
    par(mfrow = c(1,1))    

# Var 5

par(mfrow = c(1,2))
    hist(df$Var5, nclass = 30, 
         main = "Var5")
    
qqPlot(df$Var5, id = FALSE)
    par(mfrow = c(1,1)) 
    
# только 4я переменная соответствует 
#     нормальному распределению (симметричное)
    
#         Var1 отклонение в хвостах
#         Var2 2 пика
#         Var3 сильная асимметрия вправо
#         Var4 симметричное
#         Var5 асимметрия вправо 

        
#         задание 4
    
# вычислим среднее и среднеквадратичные отклонения
#      длины лепестков для каждого вида ирисов
    
iris |>
  group_by(Species) |>
    summarise(
      Mean = mean(Petal.Length),
        SD = sd(Petal.Length))
    