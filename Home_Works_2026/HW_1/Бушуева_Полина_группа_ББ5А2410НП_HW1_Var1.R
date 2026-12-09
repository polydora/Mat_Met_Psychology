#Бушуева_Полина_группа_ББ5А2410НП_HW1_Var1.R

#Задание 1. Получение справки
#Какой параметр функции Anova() из пакета car определяет объект, который функция получает на входе.

Anova()

#Arguments
#mod	
#lm, aov, glm, multinom, polr mlm, coxph, coxme, lme, mer, merMod, svyglm, svycoxph, rlm, clm, clmm, or other suitable model object.

# Параметр mod определяет обьект, который функция Anova получает на входе.

#Задание 2. R как калькулятор, математические операции

log(x=((180/sqrt(2))-(cos(pi)/11^(1/4)))/(10+exp(1))^(5),base =4)

#Задание 3. Переменные и оформление кода

install.packages("readxl")
library(readxl)
cat <- read_excel("C:/мат_мет2026/Data/catsM.xlsx")
str (cat)
Model <- lm(Hwt ~ Bwt, data = cat)
par(mfrow = c(2, 2))
plot(Model, page = 1)
summary(Model)

#Задание 4. Векторы
n <- round(runif(1, min = 10, max = 50),0)
vector <- round(rnorm(n, 0, 1), 0)

#Напишите код, который даст следующие характеристики полученного вектора.

#Количество чисел в нем.
#Медиану в этом векторе.
#Срднеквадратичное отклонение для данного вектора.
#Одновременно и максимальное и минимальное значение для данного вектора.
length(vector)
median(vector)
sd(vector)
range(vector)

#Задание 5. Датафреймы

df <- data.frame(Var_1 = rep(letters[11:19], each =2), Var_2 = seq(10, 1000, length.out = 18), Var_3 = NA)
df

#Напишите код, который выберет из датафрейма df только те строки, в которых переменная Var_One принимает значения k, s, r.
df <- data.frame(Var_1 = rep(letters[11:19], each =2), Var_2 = seq(10, 1000, length.out = 18), Var_3 = NA)
ksr<-factor(c('k','s','r'))
subset (df, Var_1 %in% (ksr))

#Напишите код, который выберет из датафрейма df только переменные Var_1 и Var_3
df <- data.frame(Var_1 = rep(letters[11:19], each =2), Var_2 = seq(10, 1000, length.out = 18), Var_3 = NA)
df[,c("Var_1","Var_3")]

#Задание 6. Сохранение данных из датафрейма в файл
#Напишите код, который сохранит датафрейм df на ваш компьютер в формате .csv.

write.csv(df,"C:/мат_мет2026/Data/df.сsv")
