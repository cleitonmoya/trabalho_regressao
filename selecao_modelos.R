# Dengue em São Carlos: seleção de modelos e de variáveis

library(MASS)    # glm.nb (binomial negativa)

setwd(dirname(this.path::this.path()))

# Load the data
data <- read.csv("dados/dengue_saocarlos.csv")
data$data_ini <- as.Date(data$data_ini)

# Dados faltantes de precip: média das semanas observadas
# do mesmo mês nos outros anos
mes <- format(data$data_ini, "%m")
ano <- format(data$data_ini, "%Y")
observado <- data$precip
for (k in which(is.na(observado))) {
  data$precip[k] <- mean(observado[mes == mes[k] & ano != ano[k]], na.rm = TRUE)
}

# ---- Covariáveis (criadas na série completa) ----

data$rh5 <- data$rh / 5
data$pr <- log(1 + data$precip)

# Harmônicos anuais f(t), k = 1, 2
t <- 1:nrow(data)
w <- 2 * pi / (365.25 / 7)
data$sen1 <- sin(w * t)
data$cos1 <- cos(w * t)
data$sen2 <- sin(2 * w * t)
data$cos2 <- cos(2 * w * t)

# ln(1 + casos da semana anterior)
data$ylag <- c(NA, log(1 + data$casos[-nrow(data)]))

# Amostra: descarta o primeiro ano (52 semanas)
dados <- data[53:nrow(data), ]
print(c(n = nrow(dados)))
print(range(dados$data_ini))

# ---- Modelos com binomial negativa (NB2): Var = mu + alpha * mu^2 ----

# A: intercepto          B: ylag
# C: f(t) (harmônicos)   D: f(t) + ylag
# E: f(t) + clima        F: f(t) + ylag + clima
# G: F após a seleção backward

A <- glm.nb(casos ~ 1, data = dados)                          # intercepto
B <- glm.nb(casos ~ ylag, data = dados)                       # autoregressivo
C <- glm.nb(casos ~ sen1 + cos1 + sen2 + cos2, data = dados)  # sazonal
D <- update(C, . ~ . + ylag)                                  # C + sazonal
E <- update(C, . ~ . + tmax + rh5 + pr)                       # C + clima
Fc <- update(D, . ~ . + tmax + rh5 + pr)                      # completo

# Teste da razão de verossimilhanças (RV): m0 é o modelo reduzido
rv <- function(m0, m1) {
  estat <- as.numeric(2 * (logLik(m1) - logLik(m0)))
  gl <- length(coef(m1)) - length(coef(m0))
  c(RV = estat, gl = gl, valor_p = pchisq(estat, gl, lower.tail = FALSE))
}


# ---- 1. Escolha da família (modelo completo) ----

Fpois <- glm(formula(Fc), family = poisson, data = dados)

# H0: alpha = 0. Distribuição nula: 1/2 chi2_0 + 1/2 chi2_1
estat <- as.numeric(2 * (logLik(Fc) - logLik(Fpois)))
cat("\nH0: alpha = 0\n")
print(c(RV = estat, valor_p = 0.5 * pchisq(estat, 1, lower.tail = FALSE)))

familia <- rbind(
  Poisson = c(desvio = deviance(Fpois), gl = df.residual(Fpois), AIC = AIC(Fpois)),
  NB = c(desvio = deviance(Fc), gl = df.residual(Fc), AIC = AIC(Fc))
)
print(cbind(familia, desvio_gl = familia[, "desvio"] / familia[, "gl"]))


# ---- 2. Seleção backward (RV) nas variáveis de clima ----

PS <- 0.15 # (Paula, 2026  p. 78)
G <- Fc
clima <- c("tmax", "rh5", "pr")

while (length(clima) > 0) {
  # valor-P da retirada de cada variável (o modelo é reajustado, inclusive alpha)
  p <- sapply(clima, function(v) rv(update(G, paste(". ~ . -", v)), G)["valor_p"])
  names(p) <- clima
  cat("\nValores-P da retirada:\n")
  print(p)
  if (max(p) < PS) break
  sai <- names(which.max(p))
  cat("Removida:", sai, "\n")
  G <- update(G, paste(". ~ . -", sai))
  clima <- setdiff(clima, sai)
}
cat("\nModelo G:\n")
print(formula(G))

# Harmônicos em bloco (4 gl), sem seleção um a um
cat("\nRV dos harmônicos em bloco no modelo G\n")
print(rv(update(G, . ~ . - sen1 - cos1 - sen2 - cos2), G))

# ---- 3. Comparações por RV ----

comparacoes <- rbind(
  "B vs A" = rv(A, B),
  "C vs A" = rv(A, C),
  "D vs B" = rv(B, D),
  "D vs C" = rv(C, D),
  "E vs C" = rv(C, E),
  "F vs D" = rv(D, Fc),
  "G vs F" = rv(G, Fc)    # G é o reduzido: H0 é G
)
cat("\n")
print(signif(comparacoes, 4))

# ---- 4. Os mesmos modelos com Poisson (contraste) ----

nb <- list(A = A, B = B, C = C, D = D, E = E, F = Fc, G = G)
pois <- lapply(nb, function(m) glm(formula(m), family = poisson, data = dados))

# ---- 5. Tabelas ----

# p = número de coeficientes beta. No AIC e no BIC da NB, alpha também é contado
resumo <- function(m) {
  c(p = length(coef(m)), logLik = as.numeric(logLik(m)), AIC = AIC(m), BIC = BIC(m))
}

tabela_nb <- t(sapply(nb, resumo))
tabela_nb <- cbind(tabela_nb, alpha = sapply(nb, function(m) 1 / m$theta))
cat("\nBinomial negativa\n")
print(round(tabela_nb, 3))

cat("\nPoisson\n")
print(round(t(sapply(pois, resumo)), 1))

# Coeficientes do G: razões de taxas exp(beta) e IC 95% (Wald)
cat("\nCoeficientes do modelo G\n")
tabela_G <- cbind(beta = coef(G),
                  erro_padrao = sqrt(diag(vcov(G))),
                  RT = exp(coef(G)),
                  exp(confint.default(G)))
print(round(tabela_G, 4))
