# Задание 1. Построение графика функции
library(ggplot2)
# Создаем последовательность значений x
x <- seq(-10, 10, by = 0.1)
# Вычисляем значения функции y
y <- 2*x^2 + 4*x + 50
# Создаем датафрейм
df1 <- data.frame(x, y)
# Строим график функции
ggplot(df1, aes(x = x, y = y)) +
  geom_line(data = subset(df1, x <= 0),
            colour = "blue",
            linewidth = 1.5) +
  geom_line(data = subset(df1, x >= 0),
            colour = "red",
            linetype = "dashed",
            linewidth = 1.5) +
  theme_bw()
# Сохраняем график в формате PNG
ggsave("Data/homework_graph.png",
       width = 10, height = 6, dpi = 300)

# Задание 2. Двумерное нормальное распределение
# Фиксируем генератор случайных чисел
set.seed(12345)
# Создаем выборку из 1000 наблюдений
df <- data.frame(X = rnorm(1000, 1, 5),
                 Y = rnorm(1000, 2, 5))
# Строим график двумерной плотности распределения
ggplot(df, aes(x = X, y = Y)) +
  stat_density_2d(aes(fill = after_stat(level)),
                  geom = "polygon",
                  bins = 30) +
  geom_point(size = 0.3, colour = "black") +
  scale_fill_gradient(low = "yellow",
                      high = "red",
                      name = "level") +
  theme_bw() +
  theme(legend.position = "inside",
        legend.position.inside = c(0.1, 0.7),
        legend.background = element_rect(fill = "white",
                                         colour = NA))
# Сохраняем график в формате PNG
ggsave("Data/homework_graph2.png",
       width = 10, height = 6, dpi = 300)