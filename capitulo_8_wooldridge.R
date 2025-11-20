#capitulo 8
library(wooldridge)

#c1
#i)Write down a model that allows the variance of u to differ between men
#and women. The variance should not depend on other factors.
# var(u|totwork, educ, age, yngkid) = var(u|male) = δ0 + δ1 male

#c2
data("sleep75")
colnames(sleep75)

modelo_i <- lm(sleep~ totwrk + educ + age + I(age^2) + yngkid + male, sleep75)
#obter residuos
u_hat <- residuals(modelo_i)
#residuos ao quadrado
u2 <-(u_hat^2)
# residuos em funcao de male
var_model <- lm(u2 ~ male, data = sleep75)
summary(var_model)

#Is the variance of u statistically different for men and for women?
#No. t statistic is -1.06

#c2
model_price <- lm(price~lotsize+sqrft+bdrms, hprice1)
resid_price <- residuals(model_price)

#c3
hprice1$lprice <- log(hprice1$price)
hprice1$llotsize <- log(hprice1$lotsize)
hprice1$lsqrft <- log(hprice1$sqrft)
# Estimação da equação (8.18)
eq8_18 <- lm(lprice ~ llotsize + lsqrft + bdrms, data = hprice1)

# TESTE DE WHITE COMPLETO
# Inclui todos os termos: lineares, quadráticos e interações

# Versão 1: Usando a função bptest com fórmula explícita
white_test <- bptest(eq8_18, 
                     ~ llotsize + lsqrft + bdrms + 
                       I(llotsize^2) + I(lsqrft^2) + I(bdrms^2) +
                       llotsize:lsqrft + llotsize:bdrms + lsqrft:bdrms,
                     data = hprice1)

# Versão 2: Fazendo manualmente para ver todos os detalhes
white_aux <- lm(residuals(eq8_18)^2 ~ llotsize + lsqrft + bdrms + 
                  I(llotsize^2) + I(lsqrft^2) + I(bdrms^2) +
                  llotsize:lsqrft + llotsize:bdrms + lsqrft:bdrms,
                data = hprice1)

# Estatística do teste (n × R²)
n <- nrow(hprice1)
r_squared <- summary(white_aux)$r.squared
white_stat <- n * r_squared

# Graus de liberdade = número de regressores na regressão auxiliar (excluindo intercepto)
df_white <- length(coef(white_aux)) - 1

# Valor-p
p_value <- 1 - pchisq(white_stat, df = df_white)

# Resultados
cat("=== TESTE DE WHITE COMPLETO PARA EQUAÇÃO (8.18) ===\n")
cat("Estatística White (n × R²):", round(white_stat, 4), "\n")
cat("Graus de liberdade:", df_white, "\n")
cat("Valor-p:", round(p_value, 4), "\n")
cat("R² da regressão auxiliar:", round(r_squared, 4), "\n\n")

# Conclusão
cat("=== CONCLUSÃO ===\n")
if (p_value < 0.05) {
  cat("REJEITAMOS a hipótese nula de homocedasticidade.\n")
  cat("Há evidências de heterocedasticidade no modelo (8.18).\n")
} else {
  cat("NÃO REJEITAMOS a hipótese nula de homocedasticidade.\n")
  cat("Não há evidências fortes de heterocedasticidade no modelo (8.18).\n")
}

# Detalhes da regressão auxiliar
cat("\n=== DETALHES DA REGRESSÃO AUXILIAR ===\n")
print(summary(white_aux))

# Abordagem mais direta usando bptest
cat("\n=== USANDO FUNÇÃO bptest ===\n")
print(white_test)

# Verificação adicional: teste de Breusch-Pagan simples
cat("\n=== TESTE BREUSCH-PAGAN SIMPLES ===\n")
bp_simple <- bptest(eq8_18)
print(bp_simple)
