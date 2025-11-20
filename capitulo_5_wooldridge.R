#chapter 5
#c1
library("wooldridge")
data("wage1")
reg_wage <- lm(wage~educ+exper+tenure, data=wage1)
residuals_reg_wage <-residuals(reg_wage)
hist(residuals_reg_wage, col = "lightgreen", main = "Resíduos: Modelo Log-Nível", 
     xlab = "Resíduos", ylab = "Frequência", probability = TRUE)
lines(density(residuals_reg_wage), col = "blue", lwd = 2)  # Adicionar curva de densidade
#ii)
reg_log_wage <-lm(log(wage)~educ+exper+tenure, data=wage1)
residuals_reg_log_wage <- residuals(reg_log_wage)
hist(residuals_reg_log_wage, col = "pink", main = "Resíduos: Modelo Log-Nível", 
     xlab = "Resíduos", ylab = "Frequência", probability = TRUE)
lines(density(residuals_reg_log_wage), col = "blue", lwd = 2)  # Adicionar curva de densidade
#iii)o segundo fica melhor.

