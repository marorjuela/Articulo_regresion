# 1. Leer los datos del repositorio
library(readxl)
url <- "https://raw.githubusercontent.com/marorjuela/Articulo_regresion/main/datos.xlsx"
archivo <- tempfile(fileext = ".xlsx")
download.file(url, destfile = archivo, mode = "wb")
datos <- read_excel(archivo, sheet = "datos", range = "B1:I39")
print(dim(datos))

# 2. Modelo 1: CBR natural sin transformar
modelo1 <- lm(cbr_nat ~ qu, data = datos)
cat("\nModelo 1: CBR natural vs qu\n")
print(summary(modelo1))

# 3. Modelo 2: raiz cuadrada del CBR natural (tabla 2 del articulo)
modelo2 <- lm(sqrt(cbr_nat) ~ qu, data = datos)
cat("\nModelo 2: raiz del CBR natural vs qu\n")
print(summary(modelo2))
print(cor(sqrt(datos$cbr_nat), datos$qu))
# en el articulo: b0 = 1.229, b1 = 0.609, r2 = 0.829, r = 0.911
# ecuacion 4: CBR natural = (1.23 + 0.609*qu)^2

# 4. Modelo 3: logaritmo (base 10) del CBR saturado (tabla 3 del articulo)
modelo3 <- lm(log10(cbr_sat) ~ qu, data = datos)
cat("\nModelo 3: log del CBR saturado vs qu\n")
print(summary(modelo3))
print(cor(log10(datos$cbr_sat), datos$qu))
# en el articulo: b0 = 0.0479, b1 = 0.217, r2 = 0.672, r = 0.820
# ecuacion 6: CBR saturado = 10^(0.0479 + 0.217*qu)

# 5. Prueba de normalidad 
install.packages("nortest")
library(nortest)
res1 <- residuals(modelo1)
res2 <- residuals(modelo2)
res3 <- residuals(modelo3)
print(ad.test(res1))
print(ad.test(res2))
print(ad.test(res3))
# en el articulo los valores P son 0.225, 0.695 y 0.304

# 6. Figuras 1 a 6: dispersion
plot(datos$ll, datos$cbr_nat, main = "Figura 1. CBR natural vs LL",
     xlab = "LL (%)", ylab = "CBR natural (%)")
plot(datos$ip, datos$cbr_nat, main = "Figura 2. CBR natural vs IP",
     xlab = "IP (%)", ylab = "CBR natural (%)")
plot(datos$qu, datos$cbr_nat, main = "Figura 3. CBR natural vs qu",
     xlab = "qu (kg/cm2)", ylab = "CBR natural (%)")
plot(datos$ll, datos$cbr_sat, main = "Figura 4. CBR saturado vs LL",
     xlab = "LL (%)", ylab = "CBR saturado (%)")
plot(datos$ip, datos$cbr_sat, main = "Figura 5. CBR saturado vs IP",
     xlab = "IP (%)", ylab = "CBR saturado (%)")
plot(datos$qu, datos$cbr_sat, main = "Figura 6. CBR saturado vs qu",
     xlab = "qu (kg/cm2)", ylab = "CBR saturado (%)")

# 7. Figuras 7 a 9: residuos del modelo 1
qqnorm(res1, main = "Figura 7. Normalidad modelo 1")
qqline(res1, col = "red")
hist(res1, main = "Figura 8. Histograma residuos modelo 1", xlab = "Residuos")
plot(fitted(modelo1), res1, main = "Figura 9. Residuos vs ajustados modelo 1",
     xlab = "Ajustados", ylab = "Residuos")
abline(h = 0)
# la figura 9 tiene forma de embudo, por eso se transforma el CBR

# 8. Figuras 10 a 12: residuos del modelo 2
qqnorm(res2, main = "Figura 10. Normalidad modelo 2")
qqline(res2, col = "red")
hist(res2, main = "Figura 11. Histograma residuos modelo 2", xlab = "Residuos")
plot(fitted(modelo2), res2, main = "Figura 12. Residuos vs ajustados modelo 2",
     xlab = "Ajustados", ylab = "Residuos")
abline(h = 0)

# 9. Figuras 13 a 15: residuos del modelo 3
qqnorm(res3, main = "Figura 13. Normalidad modelo 3")
qqline(res3, col = "red")
hist(res3, main = "Figura 14. Histograma residuos modelo 3", xlab = "Residuos")
plot(fitted(modelo3), res3, main = "Figura 15. Residuos vs ajustados modelo 3",
     xlab = "Ajustados", ylab = "Residuos")
abline(h = 0)

# 10. Figura 16: comparacion con otras correlaciones
x <- seq(0, 250, 10)            # resistencia en kPa
q <- x / 98.07                  # paso a kg/cm2
y1 <- (1.23 + 0.609 * q)^2      # ecuacion 4 (natural)
y2 <- 10^(0.0479 + 0.217 * q)   # ecuacion 6 (saturado)
y3 <- x / 23                    
y4 <- x / 11.5                  

plot(x, y1, type = "l", ylim = c(0, 25), main = "Figura 16. Comparacion",
     xlab = "Resistencia no drenada (kPa)", ylab = "CBR (%)")
lines(x, y2, col = "green")
lines(x, y3, col = "blue")
lines(x, y4, col = "red")
legend("topleft", c("Este trabajo natural", "Este trabajo saturado",
                    "Black y Lister", "Black / Gregory y Cross"),
       col = c("black", "green", "blue", "red"), lty = 1)
