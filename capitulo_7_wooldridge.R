#chapter 7
#c4
library(wooldridge)
library(linearModel)
data("gpa2")
notas <- lm(colgpa~hsize+hsize^2 + hsperc + sat + female + athlete, data=gpa2)
summary(notas)
#c5
# Criar variável dummy rosneg. Tem que especificar para quando for dummy.
ceosal1$rosneg <- ifelse(ceosal1$ros < 0, 1, 0)

# Estimação do modelo
model <- lm(log(salary) ~ log(sales) + roe + rosneg, data = ceosal1)
summary(model)

#c7

# Carregar o pacote e os dados
library(wooldridge)
data("wage1")
View(wage1)

# Criar variável de interação entre female e educ
wage1$female_educ <- wage1$female * wage1$educ

# Estimar o modelo completo
model <- lm(lwage ~ female + educ + female_educ + exper + I(exper^2) + tenure + I(tenure^2), 
            data = wage1)

# Visualizar resultados
summary(model)
#no R tem que criar a variavel de interação para colocar no modelo
#O operador ^ em fórmulas é usado para especificar interações entre variáveis, não 
#para operações matemáticas
#Quando você escreve x^2 em uma fórmula, o R interpreta como:
#Incluir a variável x
#Incluir todas as interações de segunda ordem envolvendo x

#i
#estimate the gender differential when educ = 12.5.
model <- lm(lwage ~ female + educ + I(female*educ) + exper + 
              I(exper^2) + tenure + I(tenure^2), data = wage1)
delta0 <- coef(model)["female"]
delta1 <- coef(model)["I(female * educ)"]

diff_12.5 <- delta0 + delta1 * 12.5
print(diff_12.5)
diff_0 <- delta0 + delta1 * 0
print(diff_0)
#quando educ=12.5, a diferenca entre retorno eh -0.29 a menos. Mulheres que estudam 12.5 ganham 0.29 a menos
#quando educ=0, a diferenca entre retorno eh de -0.22 a menos. 

#ii)Run the regression used to obtain (7.18), but with female?(educ - 12.5)
# replacing female?educ. How do you interpret the coefficient on female now
# Criar variável centrada
wage1$educ_centered <- wage1$educ - 12.5
wage1$female_educ_centered <- wage1$female * wage1$educ_centered

# Estimação do modelo modificado
model_centered <- lm(lwage ~ female + educ + female_educ_centered + exper + I(exper^2) + tenure + I(tenure^2), data = wage1)
summary(model_centered)
#female deu -0.29, que eh igual ao modelo anterior quando educ = 12.5
#entao female representa o diferencial de salario entre homens e mulheres

#iii)Is the coefficient on female in part (ii) statistically significant?
#yes
# Compare this with (7.18) and comment.
#no 7.18 female nao era significante. female eh -0.22 que eh quando educ=0

#c9
library(wooldridge)
data(package = "wooldridge")
data("k401ksubs")
View(k401ksubs)
??k401ksubs
wooldridge::k401ksubs	
ds <- data(package = "wooldridge")$results[, "Item"]
#(i) What fraction of the families in the sample are eligible for participation in a
#401(k) plan?
soma <- sum(k401ksubs$e401k == 1)
proporcao <- soma/9275
print(proporcao)
#a proporcao eh 0.39

#ii) Estimate a linear probability model explaining 401(k)eligibility in terms of 
#income, age, and gender. Include income and age in quadratic form
#and report the results in the usual form.
library(linearModel)
model_e401 <- lm(e401k~ inc + age + male + I(inc^2) + I(age^2), k401ksubs )
summary(model_e401)

#iii) Would you say that 401(k) eligibility is independent of income and age?
# What about gender? Explain
# eligibility clearly depends on income and age in part (ii).
#male nao

#iv) Obtain the fitted values from the linear probability model estimated in part (ii)
#no
fitted_values <- fitted(model_e401)
cat("Valores ajustados mínimos e máximos:", range(fitted_values), "\n")
cat("Algum valor ajustado < 0?:", any(fitted_values < 0), "\n")
cat("Algum valor ajustado > 1?:", any(fitted_values > 1), "\n")
#v)
e401k_pred <- ifelse(fitted_values >= 0.5, 1, 0)
n_pred_elegiveis <- sum(e401k_pred)
cat("Número de famílias preditas como elegíveis:", n_pred_elegiveis, "\n")

#vi)
# Para não elegíveis (e401k = 0)
nao_elegiveis <- k401ksubs$e401k == 0
perc_nao_elegiveis_corretos <- mean(e401k_pred[nao_elegiveis] == 0) * 100

# Para elegíveis (e401k = 1)
elegiveis <- k401ksubs$e401k == 1
perc_elegiveis_corretos <- mean(e401k_pred[elegiveis] == 1) * 100

cat("Percentual de não elegíveis preditos corretamente:", perc_nao_elegiveis_corretos, "%\n")
cat("Percentual de elegíveis preditos corretamente:", perc_elegiveis_corretos, "%\n")

#vii) The overall percent correctly predicted is about 64.9%. Do you think this is a
#complete description of how well the model does, given your answers in part (vi)?
#The overall percent correctly predicted is a weighted average of the two percentages
#obtained in part (vi)

#viii
modelo_pira <- lm(e401k ~ inc + I(inc^2) + age + I(age^2) + male + pira, data = k401ksubs)
summary(modelo_pira)

#c11
#i
cat("average:", mean(k401ksubs$nettfa))
cat("standard deviation:", sd(k401ksubs$nettfa))
cat("minimum and maximum:", range(k401ksubs$nettfa))

#ii)
model_netffa <- lm(nettfa~ e401k, data = k401ksubs)
summary(model_netffa)
#rejeita h0, e401k significativo. beta = 18.858

#iii)
# (iii) Regressão múltipla com quadráticos
model_iii <- lm(nettfa ~ inc + I(inc^2) + age + I(age^2) + e401k, 
                data = k401ksubs)

print("Resultados da regressão múltipla:")
summary(model_iii)

# Efeito estimado do 401(k)
e401k_effect_iii <- coef(model_iii)["e401k"]
print(paste("Efeito estimado do 401(k) no modelo (iii): $", 
            round(e401k_effect_iii, 2)))
#holding income and age fixed, a 401(k)-eligible family is estimated to have 9705 more
#in wealth than a non-eligible family

#iv
age_mean <- mean(k401ksubs$age)
k401ksubs$age_centered <- k401ksubs$age - age_mean

model_iv <- lm(nettfa ~ inc + I(inc^2) + age + I(age^2) + e401k +
                 e401k:age_centered + e401k:I(age_centered^2), 
               data = k401ksubs)

print("Resultados do modelo com interações:")
summary(model_iv)

library(tidyverse)
library(broom)
# Verificar significância das interações
interaction_test <- tidy(model_iv) %>%
  filter(term %in% c("e401k:age_centered", "e401k:I(age_centered^2)"))

print("Teste de significância das interações:")
print(interaction_test)
#Only the interaction e401k⋅(age − 41) is significant.

# (v) Comparar efeitos nos dois modelos
e401k_effect_iv <- coef(model_iv)["e401k"]

comparison <- data.frame(
  Modelo = c("Sem interação", "Com interação"),
  Efeito_401k = c(e401k_effect_iii, e401k_effect_iv),
  Diferenca = c(NA, abs(e401k_effect_iii - e401k_effect_iv))
)

print("Comparação dos efeitos estimados:")
print(comparison)

# Testar se a diferença é significativa
if (abs(e401k_effect_iii - e401k_effect_iv) / e401k_effect_iii < 0.1) {
  print("Os efeitos não diferem muito (menos de 10% de diferença)")
} else {
  print("Os efeitos diferem consideravelmente")
}

# (vi) Criar dummies de tamanho familiar
k401ksubs <- k401ksubs %>%
  mutate(
    fsize1 = as.numeric(fsize == 1),
    fsize2 = as.numeric(fsize == 2),
    fsize3 = as.numeric(fsize == 3),
    fsize4 = as.numeric(fsize == 4),
    fsize5 = as.numeric(fsize >= 5)
  )

# Modelo com dummies (fsize1 como base)
model_vi <- lm(nettfa ~ inc + I(inc^2) + age + I(age^2) + e401k +
                 fsize2 + fsize3 + fsize4 + fsize5, 
               data = k401ksubs)

print("Resultados do modelo com dummies de família:")
summary(model_vi)

# Teste F conjunto para as dummies
library(car)
f_test <- linearHypothesis(model_vi, 
                           c("fsize2 = 0", "fsize3 = 0", 
                             "fsize4 = 0", "fsize5 = 0"))

print("Teste F conjunto para as dummies de família:")
print(f_test)
