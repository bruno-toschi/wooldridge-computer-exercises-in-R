#chapter 6
library(wooldridge)
data("kielmc")
library(linearModel)
View(kielmc)
#c1
# Filtrar para 1981
dados_1981 <- subset(kielmc, year == 1981)

# Estimar o modelo
modelo <- lm(log(price) ~ log(dist), data = dados_1981)
summary(modelo)

#ii
modelo_ampliado <-lm(log(price) ~ log(dist) + log(intst) + log(area)+log(land)+rooms+baths+
     age, data = dados_1981)
summary(modelo_ampliado)
#resp p.32
#iii
#
# Filtrar para 1981 e remover missing values
dados_1981 <- subset(kielmc, year == 1981)
dados_1981 <- dados_1981[complete.cases(dados_1981$price, dados_1981$dist, dados_1981$intst), ]

# Criar variáveis transformadas
dados_1981$log_price <- log(dados_1981$price)
dados_1981$log_dist <- log(dados_1981$dist)
dados_1981$log_intst <- log(dados_1981$intst)
dados_1981$log_intst_sq <- (dados_1981$log_intst)^2

# Estimar o modelo
modelo <- lm(log_price ~ log_dist + log_intst + log_intst_sq + log(area)+log(land)+rooms+baths+
age, data = dados_1981)
summary(modelo)
#iv

#c3
#i derivar em relacao a educ
#ii H0 = beta 3 = 0 e ha beta 3 > 0
# iii - tes the null hypothesis
data("wage2")
model_educ <- lm(log(wage)~educ + exper + educ*exper, data = wage2)
summary(model_educ)
# p-value 0.0365<0.05, portanto rejeita H0 a 1%. B3 tem sinal positivo.

#iv-return of education. entao tem que trocar o parametro da educacao.
wage2$z <- wage2$educ * wage2$exper - 10 * wage2$educ
model_reparam <- lm(lwage ~ educ + exper + z, data = wage2)
summary(model_reparam)
#confidence interval
lower_bound <- 0.076080 - 1.96*0.006615  
upper_bound <- 0.076080 + 1.96*0.006615  
paste("intervalo de confianca", lower_bound, upper_bound)
#fiquei com dificuldade em montar a equacao correta

#c5
library(wooldridge)
data("hprice1")

# (i) Estimação do modelo
model_log <- lm(log(price) ~ log(lotsize) + log(sqrft) + bdrms, data = hprice1)
summary(model_log)

# (ii) Predição com correção
# Valores dados
lotsize_val <- 20000
sqrft_val <- 2500
bdrms_val <- 4

# Calcular lprice_hat
lprice_hat <- coef(model_log)[1] + 
  coef(model_log)[2]*log(lotsize_val) + 
  coef(model_log)[3]*log(sqrft_val) + 
  coef(model_log)[4]*bdrms_val

# Calcular m_i para todas as observações
hprice1$m_i <- exp(predict(model_log))

# Regressão auxiliar sem intercepto
aux_model <- lm(price ~ 0 + m_i, data = hprice1)
alpha_0 <- coef(aux_model)

# Predição
price_hat <- alpha_0 * exp(lprice_hat)

# (iii) Comparação de modelos
model_linear <- lm(price ~ lotsize + sqrft + bdrms, data = hprice1)
r2_linear <- summary(model_linear)$r.squared

correlation <- cor(hprice1$price, hprice1$m_i)
r2_log_comparable <- correlation^2

# Resultados
list(price_prediction = price_hat,
     r2_linear = r2_linear,
     r2_log_comparable = r2_log_comparable)

#c7
data("attend")
# Carregar os dados
library(wooldridge)
data(attend)

# Estimação do modelo
model <- lm(stndfnl ~ atndrte + priGPA + ACT + I(priGPA^2) + I(ACT^2) + I(priGPA * atndrte), data = attend)
summary(model)

# Extrair coeficientes
beta2 <- coef(model)["priGPA"]
beta4 <- coef(model)["I(priGPA^2)"]
beta6 <- coef(model)["I(priGPA * atndrte)"]

# Valores dados
priGPA_val <- 2.59
atndrte_val <- 82

# Calcular o efeito parcial
partial_effect <- beta2 + 2 * beta4 * priGPA_val + beta6 * atndrte_val
partial_effect
