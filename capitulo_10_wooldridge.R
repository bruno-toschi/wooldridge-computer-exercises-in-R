#chapter 10
#c1
library(wooldridge)
library(lmtest)
library(sandwich)
data("intdef")

eq_original <- lm(i3 ~ inf + def, data = intdef)
summary(eq_original)

# Criar dummy para anos após 1979 (exatamente como no gabarito)
intdef$post79 <- as.numeric(intdef$year > 1979)

# Estimar o modelo exatamente como no gabarito
modelo <- lm(i3 ~ inf + def + post79, data = intdef)
summary(modelo)

#c3
data("prminwge")
#equacao 10.38 do livro
eq_1038 <- lm(log(prepop) ~ log(mincov) + log(usgnp) + t, data = prminwge)
summary(eq_1038)

eq_modificada <- lm(log(prepop) ~ log(mincov) + log(usgnp) +  log( prgnp)
                    + t, data = prminwge)
summary(eq_modificada)

#RODAR T EH PARA CAPTURAR TENDENCIA LINEAR. Comum em ts
#lembrar que dummy nao necessariamente eh 1 ou 0, pode ter mais

#c5
data("ezanders")

# Verificar os dados originais
cat("Valores únicos na variável month:\n")
print(unique(ezanders$month))

# Criar tendência temporal
ezanders$t <- 1:nrow(ezanders)

# Se month tiver poucos níveis, usar os níveis presentes
month_levels_present <- unique(ezanders$month)
ezanders$month <- factor(ezanders$month, levels = month_levels_present)

cat("Níveis do fator month:\n")
print(levels(ezanders$month))

# Regressão: log(uclms) ~ tendência + dummies mensais
modelo_i <- lm(log(uclms) ~ t + month, data = ezanders)
summary(modelo_i)


#c7
data("consump")
head(consump)
str(consump)
??consump
View(consump)
model_consump <- lm(gc~ gy, consump)
summary(model_consump)
#if income growth increases by 1%, consumption icreases 0.57%

#ii
#como adicionar variável defasada?
# Dados de exemplo
dados <- data.frame(
  tempo = 1:10,
  y = c(10, 12, 15, 18, 22, 25, 28, 30, 33, 35)
)

cat("Dados originais:\n")
print(dados)

# Criar defasagem manualmente
dados$y_lag1 <- c(NA, dados$y[1:9])  # Lag de 1 período
dados$y_lag2 <- c(NA, NA, dados$y[1:8])  # Lag de 2 períodos

cat("\nDados com defasagens:\n")
print(dados)

#acima foi um exemplo
#usamos lag para capturar o efeito do tempo, como se fosse a reacao
#no entanto, perdemos observacoes

#ii
#o dataset ja fornece o lagged
model_consump_lagged <- lm(gc~ gy + gy_1, consump)
summary(model_consump_lagged)
#o lagged nao eh significante

#iii
model_consump_interest <- lm(gc~ gy + r3, consump)
summary(model_consump_interest)
#gabarito deu positivo
#negativo faz mais sentido teorico.

#c9
data("volat")
names(volat)

#c1
#ii
model_volat <- lm(rsp500~ pcsp + i3, volat)
summary(model_volat)

#iii pcsp is significant

#iv
#no

#c11
data("traffic2")
names(traffic2)
View(traffic2)
library(dplyr)

# Encontrar quando a lei do cinto de segurança começou
betlaw_year <- traffic2 %>%
  filter(beltlaw == 1) %>%
  arrange (year) %>%
  slice(1) %>%
  select(year)

print(betlaw_year)

#comecou no ano 1986, mas e o mes?

library(dplyr)

# Carregar dados
library(wooldridge)
data("traffic2")

# Lista dos meses em ordem
meses <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec")

# Criar uma coluna de mês a partir das dummies
traffic2$month <- NA
for (i in 1:12) {
  if (i == 1) {
    # Janeiro: quando todas as dummies são 0
    traffic2$month[traffic2$feb == 0 & traffic2$mar == 0 & traffic2$apr == 0 & 
                     traffic2$may == 0 & traffic2$jun == 0 & traffic2$jul == 0 & 
                     traffic2$aug == 0 & traffic2$sep == 0 & traffic2$oct == 0 & 
                     traffic2$nov == 0 & traffic2$dec == 0] <- "jan"
  } else {
    # Outros meses: quando a dummy correspondente é 1
    traffic2$month[traffic2[[meses[i]]] == 1] <- meses[i]
  }
}

# Verificar se funcionou
table(traffic2$month)

# Agora encontrar quando as leis começaram
beltlaw_start <- traffic2 %>%
  filter(beltlaw == 1) %>%
  arrange(year) %>%
  slice(1) %>%
  select(year, month)

spdlaw_start <- traffic2 %>%
  filter(spdlaw == 1) %>%
  arrange(year) %>%
  slice(1) %>%
  select(year, month)

cat("Lei do cinto de segurança começou em:", beltlaw_start$month, "de", beltlaw_start$year, "\n")
cat("Limite de velocidade de 65 mph começou em:", spdlaw_start$month, "de", spdlaw_start$year, "\n")

#ii
modelo_ii <- lm(log(totacc) ~ t + t + feb + mar + apr + may + jun + 
                  jul + aug + sep + oct + nov + dec, traffic2)
summary(modelo_ii)