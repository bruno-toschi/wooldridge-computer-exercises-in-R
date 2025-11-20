#chapter 3
#c1
library(wooldridge)
data("bwght")
#bwght = b0+ b1cigs + b2 faminc + u.
View(bwght)
??bwght
#(i) What is the most likely sign for b2?
#b2>0
#(ii) Do you think cigs and faminc are likely to be correlated? Explain why the 
#correlation might be positive or negative.
#Could be positive since higher income could mean higher cigarrets consumed.
#(iii) Now, estimate the equation with and without faminc, using the data in BWGHT
#.RAW. Report the results in equation form, including the sample size and
#R-squared. Discuss your results, focusing on whether adding faminc substantially
#changes the estimated effect of cigs on bwght.
library(linearModel)
summary(lm(bwght~cigs+faminc, data = bwght))
#sample
nobs((lm(bwght~cigs+faminc, data = bwght)))

summary(lm(bwght~cigs, data = bwght))
nobs((lm(bwght~cigs, data = bwght)))
#cada variavel tem 1388
#cig é significtavo a 0% nos dois casos, mas tem efeito menor quando colocado faminc
#faminc eh significato a 0.01. No entanto cigs muda pouco com a adicao de faminc.
#veja o valor de faminc, eh pequeno. um aumento de 1000 dolares na renda familiar
#esta associado a 0.093 de unidades de peso no bebe
#o r2 aumenta, entao a variacao de bwght eh explicada pela variacao conjunta. O r2 aumenta pouco
#entao da para assumir uma correlação muito baixa entre faminc e cigs

#c3
data("ceosal2")
View(ceosal2)
#(i) Estimate a model relating annual salary to firm sales and market value. Make the
#model of the constant elasticity variety for both independent variables. Write the
#results out in equation form
lm(log(salary)~log(sales)+log(mktval), data = ceosal2)
#(ii) Add profits to the model from part (i). Why can this variable not be included in
#logarithmic form? Would you say that these firm performance variables explain
#most of the variation in CEO salaries?
lm(log(salary)~log(sales)+log(mktval) + profits, data = ceosal2)
#profits cannot be put in log form because some observations are negative.
summary(lm(log(salary)~log(sales)+log(mktval) + profits, data = ceosal2)
)
#no, r quadrado é baixo, variaveis profit e market value nao sao estatisticamentes significativas.
#assumindo kct mktval e sales, o incremento de profit é baixo, 3,6% de acréscimo no salário
#se lucro for de 1 bi

#(iii) Add the variable ceoten to the model in part (ii). What is the estimated 
#percentage return for another year of CEO tenure, holding other factors fixed?
summary(lm(log(salary)~log(sales)+log(mktval) + profits + ceoten, data = ceosal2))
#para um aumento de 1 em ceoten, salary aumenta em 1,18%
#(iv) Find the sample correlation coefficient between the variables log(mktval) and
#profits. Are these variables highly correlated? What does this say about the OLS
#estimators?
log_mkt <- ceosal2$lmktval
profits <- ceosal2$profits
cor(log_mkt, profits)
#high correlation, o aumento das vendas é associado positivamente com os lucros. 
#variancia dos estimadores sera alta, portanto, erro-padrao alto, possiveis problemas
#para inferencia.

#Confirm the partialling out interpretation of the OLS estimates by explicitly doing
#thepartialling out for Example 3.2. This first requires regressing educ on exper and tenure
#and saving the residuals, r
#ˆ1. Then, regress log(wage) on r
#ˆ1. Compare the coefficient on
#ˆr1 with the coefficient on educ in the regression of log(wage) on educ, exper, and
#tenure.
#regredimos educ contra as outras variaveis
reg_aux <- lm(educ ~ exper + tenure, data = wage1)
# Salvar os resíduos desta regressão
residuos_educ <- residuals(reg_aux)
# Regredir log(wage) sobre os resíduos
reg_final <- lm(log(wage) ~ residuos_educ, data = wage1)
summary(reg_final)
# Regressão múltipla de log(wage) sobre educ, exper e tenure
reg_completa <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
summary(reg_completa)
#"partialling out" (ou "isolamento")
#isso nos ajuda a confirmar o efeito do estimador
#tem a ver com os residuos, eles nao podem ser associados linearmente.
#os residuos vao representar a variacao de educ. Veja que o resultado de educ na regressao completa
#eh o mesmo quando regredimos log(wage) contra os residuos da regressao de educ contra as outras independentes
#entao rodou a regressao de educ contra tenure e exper, pega os residuos e roda wage contra residuos

#c9
#by OLS and report the results in the usual way, including the sample size and
#R-squared. How does the R-squared compare with that from the simple regression
#that omits giftlast and propresp?
summary(lm(gift~mailsyear+giftlast+propresp, data = charity))
summary(lm(gift~mailsyear, data = charity))
nobs((lm(gift~mailsyear, data = charity)))
nobs(lm(gift~mailsyear, data = charity))
#Therefore, the variables giftlast and propresp help to explain significantly more
#variation in gifts in the sample (although still just over eight percent). 

#(ii) Interpret the coefficient on mailsyear. Is it bigger or smaller than the
#corresponding simple regression coefficient?
#Holding giftlast and propresp fixed, one more mailing per year is estimated to 
#increase gifts by 2.17 guilders. The simple regression estimate is 2.65, so the
#multiple regression estimate is somewhat smaller.

#(iii) Interpret the coefficient on propresp. Be careful to notice the units of 
#measurement of propresp.
#Because propresp is a proportion, it makes little sense to increase it by one. 
#Such an increase can happen only if propresp goes from zero to one. Instead, 
#consider a .10 increase in propresp, which means a 10 percentage point increase. 
#Then, gift is estimated to be 15.36(.1) ≈ 1.54 guilders higher.

#(iv) Now add the variable avggift to the equation. What happens to the estimated effect
#of mailsyear?
summary(lm(gift~mailsyear+giftlast+propresp+avggift, data = charity))
#(v) After controlling for the average of past gifts – which we can view as 
#measuring the “typical” generosity of the person and is positively related to the 
#current gift level – we find that the current gift amount is negatively related 
#to the most recent gift. A negative relationship makes some sense, as people might 
#follow a large donation with a smaller one. 