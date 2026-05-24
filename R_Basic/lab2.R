setwd("C:/Users/lord-/OneDrive/Рабочий стол/DS/minilabs/R_Basic")
cat("Open directory:", getwd(), "> ls\n", list.files(), "\n")

# устанавливает количество знаков после запятой при выводе чисел
options(digits = 3)
# устанавливает ширину консоли
options(width = 68)

print(ls())
load(file = "Lab.Rdata")
print(ls())

ds <- lab1
colnames(ds) <- c("rooms", "income")

tellme(ds$income)
print(summary(ds$income))
cat("range ds income:", range(ds$income), "\n")
# Standard Deviation (стандартное отклонение)
cat("sd ds income:", sd(ds$income), "\n")
# Variance (дисперсия)
cat("var ds income:", var(ds$income), "\n")
plot(density(ds$income))

print(summary(ds$rooms))
cat("range ds rooms:", range(ds$rooms), "\n")
cat("sd ds rooms:", sd(ds$rooms), "\n")
cat("var ds rooms:", var(ds$rooms), "\n")
plot(as.factor(ds$rooms))

cat("\n")
m <- mean(ds$income, trim = 0.10)
print(m)
cat("\n")

ds <- subset(ds, ds$income >= 10000 & ds$income < 1000000)
print(summary(ds))
print(quantile(ds$income, seq(from = 0, to = 1, length = 11)))


# STEP 5
breaks <- c(0, 23000, 52000, 82000, 250000, 999999)
labels <- c("Poverty", "LowerMid", "UpperMid", "Wealthy", "Rich")
wealth <- cut(ds$income, breaks, labels)
# add wealth as a column to ds
ds <- cbind(ds, wealth)
print(head(ds))


wt <- table(wealth) # Считает количество наблюдений в каждой категории
percent <- wt / sum(wt) * 100
wt <- rbind(wt, percent)
print(wt)
barplot(wt, main = "Wealth",
        xlab = "Class", ylab = "Count",
        col = "red")

nt <- table(wealth, ds$rooms)
print(nt)
plot(nt)

save(ds, wt, nt, file = "Census.Rdata")

cat("\nSTEP 6\n")
library(MASS)

# Позволяет использовать колонки ds напрямую без ds$
with(ds, {

# freq = FALSE - вместо количества, вероятность
hist(income, main = "Distribution of Household Income", freq = FALSE)

# lty = 2 - пунктирная линия
# lwd = 2 - толщина линии
# lines добавляет кривую на последний активный график
lines(density(income), lty = 2, lwd = 2)

# Создает 100 точек по оси X от мин до макс дохода
xvals = seq(from = min(income), to = max(income), length=100)

param = fitdistr(income, "lognormal")

# dlnorm() - функция плотности логнормального распределения
lines(xvals, dlnorm(xvals, meanlog = param$estimate[1], sdlog = param$estimate[2]), col = "blue")

})

logincome = log10(ds$income)
hist(logincome, main="Distribution of Household Income", freq=FALSE)
# line type lty(2) is a dashed line
lines(density(logincome), lty=2, lwd=2)
xvals = seq(from=min(logincome), to=max(logincome), length=100)
param = fitdistr(logincome, "normal")
lines(xvals, dnorm(xvals, param$estimate[1], param$estimate[2]), lwd=2, col="blue")


cat("\nSTEP 7\n")

with(ds, print(cor(income, rooms)))
with(ds, print(cor(log(income), rooms))) # this will give a better correlation

n <- length(ds$income)
# runif(n) - генерирует n случайных чисел из равномерного распределения [0,1]
with(ds, print(cor(runif(n), rooms)))

# range = 0 Расширяет "усы" до минимума и максимума данных
# outline = FALSE Полностью скрывает выбросы
boxplot(income ~ as.factor(rooms), data=ds, range=0, outline=F, log="y", xlab="# rooms", ylab="Income")

boxplot(rooms ~ wealth, data = ds, main="Room by Wealth", Xlab="Category", ylab="# rooms")


rm(ds, lab1)
rm(breaks, labels, wealth)
rm(wt, percent)
rm(logincome, m, n, nt, param, xvals)
print(ls())
