#chapter 9
#c3
library(wooldridge)
data("jtrain")
View(jtrain)

modelo_orignal <-lm(log(scrap)~ grant, jtrain)
summary(modelo_orignal)
#i
#no
#ii
# Filtrar dados para 1988
jtrain_1988 <- subset(jtrain, year == 1988)

# Modelo simples
model_simple <- lm(log(scrap) ~ grant, data = jtrain_1988)
summary(model_simple)
#ii) no

#iii) 
# Criar variável log(scrap) para 1987
jtrain_1987 <- subset(jtrain, year == 1987)
jtrain_1988$lscrap87 <- log(jtrain_1987$scrap[match(jtrain_1988$fcode, jtrain_1987$fcode)])

# Modelo com controle
model_control <- lm(log(scrap) ~ grant + lscrap87, data = jtrain_1988)
summary(model_control)
#yes, it is significant

#iv
library(car)
# Teste H0: β_lscrap87 = 1 vs H1: β_lscrap87 ≠ 1
test_coef <- linearHypothesis(model_control, "lscrap87 = 1")
print(test_coef)
#aqui so mostra o teste F - para uma restricao ele eh igual ao 
#quadrado de t
# A estatística F do linearHypothesis é o quadrado da estatística t
f_stat <- 14.432  # Do seu resultado
t_stat_calculado <- sqrt(f_stat)

# Como nosso coeficiente é 0.831 (menor que 1), o t é negativo
t_stat_final <- -t_stat_calculado
cat("Estatística t calculada de F:", t_stat_final, "\n")
#deu um pouco diferente do gabarito
#calcular manualmente
#testa lscrap87 = 1, calcular estat t
t_lscrap87 <- 0.83116
se_lscrap <- 0.04444
t_stat <- (t_lscrap87 - 1)/se_lscrap
cat(t_stat)
#deu igual ao quadrado.
#v - heterokesdaticity robust errors
model_control <- lm(log(scrap) ~ grant + lscrap87, data = jtrain_1988)

library(sandwich)
library(lmtest)

model_control_robust <- coeftest(model_control, vcov = vcovHC(model_control, type = "HC1"))
print(model_control_robust)

#c5
library(wooldridge)
data("rdchem")

#i
model <- lm(rdintens~sales + I(sales^2)+ profmarg, rdchem)
summary(model)

#sem empresa com sales > 40

# Criar variáveis conforme especificado
rdchem$sales_bil <- rdchem$sales / 1000  # Converter sales para bilhões
rdchem$sales_bil2 <- rdchem$sales_bil^2  # Termo quadrático

# Criar variáveis conforme especificado
rdchem$sales_bil <- rdchem$sales / 1000  # Converter sales para bilhões
rdchem$sales_bil2 <- rdchem$sales_bil^2  # Termo quadrático

# OLS com toda a amostra
ols_full <- lm(rdintens ~ sales_bil + sales_bil2 + profmarg, data = rdchem)
summary(ols_full)

# Identificar a observação com sales ~40 bilhões
which(rdchem$sales_bil > 39)  # Verificar qual observação tem sales ~40 bi

# OLS sem a observação outlier (firm com sales ~40 bi)
ols_no_outlier <- lm(rdintens ~ sales_bil + sales_bil2 + profmarg, 
                     data = rdchem, subset = sales_bil < 39)
summary(ols_no_outlier)

# Comparar coeficientes
coef_comparison_ols <- cbind(
  "OLS Completo" = coef(ols_full),
  "OLS Sem Outlier" = coef(ols_no_outlier)
)
print(coef_comparison_ols)
#o lad usa a mediana condicional e o ols usa a média
#lad eh menos sensivel a outliers
#para usar o lad, usamos a funcao rq do pacote quantreg
library(quantreg)
#temos que definir o quantil tau, como usamos mediana queremos tau=0.5
#Outros valores estimam outros quantis da distribuição condicional
lad_full <- rq(rdintens ~ sales_bil + sales_bil2 + profmarg, 
               data = rdchem, tau = 0.5)
summary(lad_full)

# LAD sem o outlier
lad_no_outlier <- rq(rdintens ~ sales_bil + sales_bil2 + profmarg, 
                     data = rdchem, subset = sales_bil < 39, tau = 0.5)
summary(lad_no_outlier)

# Comparar coeficientes
coef_comparison_lad <- cbind(
  "LAD Completo" = coef(lad_full),
  "LAD Sem Outlier" = coef(lad_no_outlier)
)
print(coef_comparison_lad)

# Calcular variação percentual nos coeficientes
variacao_ols <- abs((coef(ols_no_outlier) - coef(ols_full)) / coef(ols_full)) * 100
variacao_lad <- abs((coef(lad_no_outlier) - coef(lad_full)) / coef(lad_full)) * 100

resultado_final <- data.frame(
  Variação_OLS = variacao_ols,
  Variação_LAD = variacao_lad
)

print("Variação Percentual nos Coeficientes:")
print(resultado_final)

# Conclusão
cat("\nCONCLUSÃO:\n")
cat("O LAD é mais resiliente a outliers porque a variação nos coeficientes\n")
cat("quando removemos o outlier é menor no LAD (", round(mean(variacao_lad, na.rm = TRUE), 1), "%)\n")
cat("do que no OLS (", round(mean(variacao_ols, na.rm = TRUE), 1), "%).\n")
