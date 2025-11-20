library(wooldridge)
View(wage1)
??wage1
#c1
#i)Find the average education level in the sample. What are the lowest and highest
#years of education?
education <-wage1$educ
mean (education)
#achamos mean
summary(education)
#temos o maior e menor
table(education)
#temos uma distribuicao de frequencia com os anos de educacao
#ii)Find the average hourly wage in the sample. Does it seem high or low?
wage_mean <- mean(wage1$wage)
print(wage_mean)
#iii, iv e v pulei
#c2
View(bwght)
library(dplyr)
??dyplyr
n_total <- nrow(bwght) #somar numero de linha

n_smokers <- sum(bwght$cigs >0)

n_nonsmokers <- sum(bwght$cigs ==0)

print(n_total)

#c3
View(meap01)
??meap
#exercicio 1
max <- max(meap01$math4)
min <- min(meap01$math4)

min_and_max <- paste(max, min)
print(min_and_max)
#outra forma
library(dplyr)

meap01 %>% summarise(
  min_math4 = min(math4, na.rm = TRUE),
  max_math4 = max(math4, na.rm = TRUE)
)
#(ii) How many schools have a perfect pass rate on the math test? What percentage is
#this of the total sample?
perfect_score <- sum(meap01$math4 == 100)
print(perfect_score)
percentage <- (perfect_score/1823) * 100
print(percentage)

#forma mais automatizada
library(dplyr)
meap01 %>%
  summarise(
    n_perfect = sum(math4 == 100, na.rm = TRUE),
    perc_perfect = mean(math4 == 100, na.rm = TRUE) * 100
  )
#(iii) How many schools have math pass rates of exactly 50%?
meap01 %>%
  summarise(
    middle_score = sum(math4 == 50, na.rm = TRUE))
#(iv) Compare the average pass rates for the math and reading scores. Which test is
#harder to pass?
meap01 %>%
  summarise(
    average_math = mean(math4, na.rm = TRUE),
    average_read = mean(read4, na.rm = TRUE)
  )
#(v) Find the correlation between math4 and read4. What do you conclude?
cor(meap01$math4, meap01$read4)
#(vi) The variable exppp is expenditure per pupil. Find the average of exppp along
#with its standard deviation. Would you say there is wide variation in per pupil
#spending?
mean_exppp <- mean(meap01$exppp)
print(mean_exppp)
sd_exppp <- sd(meap01$exppp)
print(sd_exppp)
coeficiente_variacao <- (sd_exppp/mean_exppp)*100
print(coeficiente_variacao)
#sd eh alto, uma distancia de mil dolares em relacao a media de gastos, pode ser importante
#wooldridge ressalta tb os valores maximos e minimos
