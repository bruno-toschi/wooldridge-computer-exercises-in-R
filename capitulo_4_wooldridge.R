#chapter 4
#c1
#(i) What is the interpretation of b1?
#nivel-log. Uma mudanca de 1% em expendA increases expand/100 in voteA, mas voteA eh
#porcentagem, entao a mudanca b1/100 porcento em voteA
#(ii) In terms of the parameters, state the null hypothesis that a 1% increase in A’s 
#expenditures is offset by a 1% increase in B’s expenditures.
#H0 = b2 = -b1 or h0=b1+b2=0
library(wooldridge)
library(linearModel)
View(vote1)
#(iii) Estimate the given model using the data in VOTE1.RAW and report the results
#in usual form. Do A’s expenditures affect the outcome? What about B’s expenditures? 
#Can you use these results to test the hypothesis in part (ii)?

summary(lm(voteA~lexpendA+lexpendB+prtystrA, data=vote1))
#lexpendA affects the outcome in 6.08332/100 unidades em vote a
#aumento de 1% em lexpendA afeta voteA in 6.08332/100 unidades em voteA
#lexpendB affects the outcome in -6.61542/100 unidades em voteA
#wooldridege usa 10% entao lexpend afeta em 6.08332/10 em voteA - fica mais visualizavel

#(iv) Estimate a model that directly gives the t statistic for testing the hypothesis in part
#(ii). What do you conclude? (Use a two-sided alternative.)
# Carregar os dados

# Criar variáveis logarítmicas e a diferença
vote1$lexpendA <- log(vote1$expendA)
vote1$lexpendB <- log(vote1$expendB)
vote1$diff_lexpend <- vote1$lexpendA - vote1$lexpendB

# Estimar o modelo alternativo
model_new <- lm(voteA ~ diff_lexpend + lexpendB + prtystrA, data = vote1)
summary(model_new)
#Como o p-value é maior que 0.05, não rejeitamos a hipótese nula ao nível de 
#significância de 5%.

#c3
# Carregar os dados
library(wooldridge)
data(hprice1)

# (i) Estimativa do modelo original
model_original <- lm(lprice ~ sqrft + bdrms, data = hprice1)
summary(model_original)

# Calcular theta_1
beta1 <- coef(model_original)["sqrft"]
beta2 <- coef(model_original)["bdrms"]
theta1_estimate <- 150 * beta1 + beta2
theta1_estimate

# (ii) e (iii) Criar nova variável e estimar novo modelo
hprice1$new_var <- hprice1$sqrft - 150 * hprice1$bdrms
model_new <- lm(lprice ~ bdrms + new_var, data = hprice1)
summary(model_new)

# Obter erro padrão e intervalo de confiança para theta1
theta1_estimate_new <- coef(model_new)["bdrms"]
se_theta1 <- summary(model_new)$coefficients["bdrms", "Std. Error"]
df <- df.residual(model_new)
t_critical <- qt(0.975, df)
ci_lower <- theta1_estimate_new - t_critical * se_theta1
ci_upper <- theta1_estimate_new + t_critical * se_theta1

# Resultados
list(theta1 = theta1_estimate_new, se = se_theta1, ci = c(ci_lower, ci_upper))

#veja que a variavel nova eh uma combinacao linear de outras, assim eh possivel
#calcular s.e, estatistica t, etc

#c5
data("mlb1")
View(mlb1)
reg_mlb1 <-lm(lsalary~years+gamesyr+bavg+hrunsyr+rbisyr, data=mlb1)
summary(reg_mlb1)
reg_mlb12 <-lm(lsalary~years+gamesyr+bavg+hrunsyr, data=mlb1)
summary(reg_mlb12)
#i)What happens to the statistical significance of hrunsyr?
#fica significativo
#i)What about the size of the coefficient on hrunsyr?
#aumentou.
#ii)Add the variables runsyr (runs per year), fldperc (fielding percentage), and
#sbasesyr (stolen bases per year) to the model from part (i).
reg_mlb13 <-lm(lsalary~years+gamesyr+bavg+hrunsyr+runsyr+fldperc+sbasesyr, data=mlb1)
summary(reg_mlb13)
#Which of these factors are individually significant?
#runsyr.
#(iii) In the model from part (ii), test the joint significance of bavg, fldperc, and
#sbasesyr.
reg_mlb13_ireestrito <-lm(lsalary~years+gamesyr+hrunsyr+runsyr, data=mlb1)
anova(reg_mlb13,reg_mlb13_ireestrito )

#de outra forma
library(car)
linearHypothesis(reg_mlb13, c("bavg = 0", "fldperc = 0", "sbasesyr = 0"))
#como F eh 0.5617, maior que 0.05, nao rejeitamos H0 e, portanto, essas variaveis
#nao sao significantes conjuntamente

#c7
data("twoyear")
View(twoyear)
#i)Find the smallest, largest, and average phsrank in the sample.
max(twoyear$phsrank)
min(twoyear$phsrank)
mean(twoyear$phsrank)

#ii)Add phsrank to equation (4.26) and report the OLS estimates in the usual form.
#Is phsrank statistically significant? How much is 10 percentage points of high school
#rank worth in terms of wage?
summary(lm(lwage~totcoll+exper+phsrank, data=twoyear))
#phsrank is not statistically significant
#0.3% increases in wage

#iii)Does adding phsrank to (4.26) substantively change the conclusions on the returns
#to two- and four-year colleges? Explain.
#no
#iv)no

#c9
data("discrim")
View(discrim)
summary(lm(log(psoda)~prpblck + lincome+ prppov, data=discrim))
#é estatisticamente diferente de zero a 5% mas não a 1%
#no R, o valor t reportado eh bicaudal
#(ii) What is the correlation between log(income) and prppov? Is each variable
#statistically significant in any case? Report the two-sided p-values.
discrim_sub <- discrim[, c("lincome", "prppov")]
discrim_sub <- na.omit(discrim_sub)
cor_test <- cor.test(discrim_sub$lincome, discrim_sub$prppov)
cat("Correlação entre log(income) e prppov: ", cor_test$estimate, "\n")
cat("p-valor para correlação: ", cor_test$p.value, "\n")

# Estimação do modelo do item (i) para obter p-valores de lincome e prppov
model_i <- lm(log(psoda) ~ prpblck + lincome + prppov, data = discrim)
summary_model <- summary(model_i)
p_values <- summary_model$coefficients[,4]
cat("p-valor para lincome no modelo: ", p_values["lincome"], "\n")
cat("p-valor para prppov no modelo: ", p_values["prppov"], "\n")

#iii
summary(lm(log(psoda)~prpblck + lincome+ prppov+ log(hseval), data=discrim))
#log(hseval is elasticity - um aumento de 1% em hsval aumenta 0.12% em psoda)

#iv
reg_irrestrita <-lm(log(psoda)~prpblck + lincome+ prppov+ log(hseval), data=discrim)
linearHypothesis(reg_irrestrita, c("lincome = 0", "prppov = 0"))
#Como 0.03 eh menor do que 0.05, entao rejeitamos h0 e essas variaveis sao
#estatisticamente significantes em conjunto.


library(wooldridge)
data(discrim)

# Create log variables
discrim$lincome <- log(discrim$income)
discrim$lhseval <- log(discrim$hseval)

# Estimate model from part (iii)
model_iii <- lm(log(psoda) ~ prpblck + lincome + prppov + lhseval, data = discrim)
summary(model_iii)

# Test joint significance of lincome and prppov
model_restricted <- lm(log(psoda) ~ prpblck + lhseval, data = discrim)
anova(model_restricted, model_iii)
#veja que calculamos o p-valor do teste F. que eh o f tabelado