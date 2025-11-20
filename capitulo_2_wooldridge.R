library(wooldridge)

data("k401k")   # carrega os dados
View(k401k)     # explora os dados
data(package = "wooldridge")   # lista todas as bases

help.search("401k", package = "wooldridge")
#(i) Find the average participation rate and the average match rate in the sample of
#plans.
prate2 <- k401k$prate
mean(prate)
match_rate <- k401k$mrate  
mean(match_rate)
#(ii) Now, estimate the simple regression equation prate = b +b1mrate
library(linearModel)
lm(prate~mrate, data = k401k)
summary(lm(prate~mrate, data = k401k))
#(iii) Interpret the intercept in your equation. Interpret the coefficient on mrate.
#intercept if prate = 0, prate vira o valor do intercepto.
#The coefficient on mrate implies that a one-dollar increase in the match rate – a fairly
#large increase – is estimated to increase prate by 5.86 percentage points.
#(iv) Find the predicted prate when mrate = 3.5. Is this a reasonable prediction?
#Explain what is happening here.
#subistitui mrate por 3.5 e multiplica pelo estimado. Nao seria razoavelpq prate passaria de 100
#v) How much of the variation in prate is explained by mrate? Is this a lot in your
#opinion?
#eh pouco Multiple R-squared:  0.0747,	Adjusted R-squared:  0.0741
#c3
View(sleep75)
summary(lm(sleep~totwrk, data = sleep75))
#o que significa intercepto. se y=0 a pessoa dorme 3586.38 min
#If totwrk increases by 2 hours, by how much is sleep estimated to fall? Do you
#find this to be a large effect?
#120* -0.15075
#parei c4
View(wage2)
#Find the average salary and average IQ in the sample
mean_salary <- mean(wage2$wage)
mean_iq <- mean(wage2$IQ)
print(mean_salary)
print(mean_iq)
#What is the sample standard deviation of IQ?
sd(wage2$IQ)
#(ii) Estimate a simple regression model where a one-point increase in IQ changes
#wage by a constant dollar amount.
summary(lm(wage~IQ, data = wage2))
#Use this model to find the predicted increase in
#wage for an increase in IQ of 15 points. Does IQ explain most of the variation in
#wage?
8.3031*15

#IQ does not 
#Now, estimate a model where each one-point increase in IQ has the same percentage 
#effect on wage.
#entao eh log-lin
summary(lm(log(wage)~IQ, data = wage2))
0.0088072 * 15

# (ii) Modelo de regressão linear simples
model_linear <- lm(wage ~ IQ, data = wage2)
beta1_linear <- coef(model_linear)["IQ"]
increase_15 <- 15 * beta1_linear
r_sq_linear <- summary(model_linear)$r.squared

cat("(ii) Modelo de regressão linear simples:\n")
cat("Coeficiente IQ (β1):", beta1_linear, "\n")
cat("Predicted increase in wage for a 15-point increase in IQ:", increase_15, "dollars\n")
cat("R²:", r_sq_linear, "\n")
cat("Does IQ explain most of the variation in wage?")
if (r_sq_linear < 0.5) {
  cat(" No, because R² is low.\n\n")
} else {
  cat(" Yes, because R² is high.\n\n")
}
#cat eh tipo print e \n quebra as linhas manualmente

#c5 
#For the population of firms in the chemical industry, let rd denote annual 
#expenditures on research and development, and let sales denote annual sales
#(both are in millions of dollars)
#(i) Write down a model (not an estimated equation) that implies a constant elasticity
#between rd and sales. Which parameter is the elasticity?

# model log rd = alfa + log b1 sales
# sales is the elasticity

#(ii) Now, estimate the model using the data in RDCHEM.RAW. Write out the estimated 
#equation in the usual form. What is the estimated elasticity of rd with respect
#to sales? Explain in words what this elasticity means.

data("rdchem")
colnames(rdchem)
lm(log(rd)~ log(sales), data = rdchem)
# elasticity means given an increase of 1% on sales, the revenue will increase 1.076%

#c7
data("charity")
colnames(charity)
#Use the data in CHARITY.RAW [obtained from Franses and Paap (2001)] to answer
#the following questions:
#(i) What is the average gift in the sample of 4,268 people (in Dutch guilders)? 
#What percentage of people gave no gift?
mean(charity$gift)  
#(ii) What is the average mailings per year? 
#What are the minimum and maximum values?
mean(charity$mailsyear)
min(charity$mailsyear)
max(charity$mailsyear)
#(iii) Estimate the model gift 5 b0 1 b1mailsyear 1 u
lm(gift~mailsyear, data = charity)
summary(lm(gift~mailsyear, data = charity))
View(charity)
#(iv) Interpret the slope coefficient. If each mailing costs one guilder, is the
#charity expected to make a net gain on each mailing? Does this mean the 
#charity makes a net gain on every mailing? Explain.
#(v) What is the smallest predicted charitable contribution in the sample? 
#Using this simple regression analysis, can you ever predict zero for gift?

#c8
#Start by generating 500 observations xi – the explanatory variable – from the 
#uniform distribution with range [0,10]. (Most statistical packages have a command 
#for the Uniform[0,1] distribution; just multiply those observations by 10.) What
#are the sample mean and sample standard deviation of the xi?
random_uniform <-runif(500, min = 0, max= 10)
mean(random_uniform)
sd(random_uniform)

#para garantir as mesmas amostras, podemos usar o set.seed(123)
set.seed(123)
random_uniform <- runif(500, 0, 10)
mean(random_uniform)
sd(random_uniform)


#(ii) Randomly generate 500 errors, ui, from the Normal[0,36] distribution. (If you
#generate a Normal[0,1], as is commonly available, simply multiply the outcomes
#by six.) Is the sample average of the ui exactly zero? Why or why not? What is the
#sample standard deviation of the ui?

set.seed(123)
random_normal <- rnorm(500, 0, 6)
mean(random_normal)
sd(random_normal)
