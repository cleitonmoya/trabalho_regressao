# Dengue em São Carlos: diagnósticos do modelo G (binomial negativa, ligação log)

library(MASS)     # glm.nb e rnegbin
library(ggplot2)

setwd(dirname(this.path::this.path()))

# Carrega os dados e ajusta o modelo G
source("selecao_modelos.R")

# Pasta das figuras do artigo
figuras <- "/home/cleiton/OneDrive/Documentos/Cursos/Doutorado/EST5507 - Modelos de Regressão/Trabalho/relatorio/figuras"

theme_set(theme_bw(base_size = 10) + theme(panel.grid = element_blank()))

# Salva o último gráfico (largura w e altura h em polegadas)
salvar <- function(nome, w = 7, h = 3.5) {
  ggsave(file.path(figuras, nome), width = w, height = h, device = cairo_pdf)
}

# ---- Quantidades do diagnóstico ----

n <- nrow(dados)
p <- length(coef(G))
mu <- fitted(G)
h <- hatvalues(G)                                        # alavancagem
rp <- residuals(G, type = "pearson")
td <- residuals(G, type = "deviance") / sqrt(1 - h)      # comp. do desvio padronizado
LD <- h * rp^2 / (1 - h)^2                               # distância de Cook

d <- data.frame(i = 1:n, data = dados$data_ini, casos = dados$casos,
                tmax = dados$tmax, mu = mu, eta = log(mu), h = h, td = td, LD = LD)

# Linhas de referência dos resíduos
limites <- geom_hline(yintercept = c(-3, -2, 2, 3), color = "firebrick",
                      linetype = c("solid", "dashed", "dashed", "solid"), linewidth = 0.3)

# ---- Medidas de qualidade do ajuste ----

X2 <- sum(rp^2)
D <- deviance(G)
gl <- n - p
cat("\nQualidade do ajuste (gl =", gl, ")\n")
print(rbind(Pearson = c(estatistica = X2, por_gl = X2 / gl,
                        valor_p = pchisq(X2, gl, lower.tail = FALSE)),
            Desvio = c(D, D / gl, pchisq(D, gl, lower.tail = FALSE))))

cat("\nResíduos fora dos limites\n")
print(c(acima_2 = sum(abs(td) > 2), acima_3 = sum(abs(td) > 3),
        maior_que_2 = sum(td > 2), menor_que_menos_2 = sum(td < -2)))

# ---- 1. Envelope simulado ----

set.seed(2026)
B <- 100   # número de amostras simuladas
X <- model.matrix(G)

sim <- replicate(B, {
  y <- rnegbin(n, mu = mu, theta = G$theta)
  m <- glm.nb(y ~ X - 1)
  sort(residuals(m, type = "deviance") / sqrt(1 - hatvalues(m)))
})

env <- data.frame(q = qnorm((1:n - 3/8) / (n + 1/4)),
                  td = sort(td),
                  inf = apply(sim, 1, quantile, 0.025),
                  media = rowMeans(sim),
                  sup = apply(sim, 1, quantile, 0.975))

cat("\nPontos fora do envelope (%)\n")
print(100 * mean(env$td < env$inf | env$td > env$sup))

print(
  ggplot(env, aes(q)) +
    geom_ribbon(aes(ymin = inf, ymax = sup), fill = "grey80") +
    geom_line(aes(y = media), linetype = "dashed") +
    geom_point(aes(y = td), size = 0.6, color = "steelblue") +
    labs(x = "Quantis da normal padrão", y = "Resíduo componente do desvio")
)
salvar("envelope.pdf", w = 5, h = 4.5)

# ---- 2 e 3. Resíduos no tempo e contra o preditor linear ----

print(
  ggplot(d, aes(data, td)) +
    geom_point(size = 0.6, color = "steelblue") + limites +
    labs(x = "Semana", y = "Resíduo componente do desvio")
)
salvar("residuo_tempo.pdf")

print(
  ggplot(d, aes(eta, td)) +
    geom_point(size = 0.6, color = "steelblue") + limites +
    labs(x = "Preditor linear", y = "Resíduo componente do desvio")
)
salvar("residuo_preditor.pdf")

# ---- 4. Autocorrelação dos resíduos ----

ac <- data.frame(lag = 1:52, r = acf(td, lag.max = 52, plot = FALSE)$acf[-1])

print(
  ggplot(ac, aes(lag, r)) +
    geom_col(width = 0.5, fill = "steelblue") +
    geom_hline(yintercept = c(-1.96, 1.96) / sqrt(n), linetype = "dashed",
               linewidth = 0.3) +
    labs(x = "Defasagem (semanas)", y = "Autocorrelação dos resíduos")
)
salvar("residuo_acf.pdf", h = 3)

cat("\nTeste de Ljung-Box\n")
print(t(sapply(c(1, 4, 12, 26, 52), function(k) {
  teste <- Box.test(td, lag = k, type = "Ljung-Box")
  c(defasagens = k, r_k = ac$r[k], Q = unname(teste$statistic), valor_p = teste$p.value)
})))

# ---- 5 e 6. Alavancagem e distância de Cook ----

corte_h <- 2 * p / n
alto_h <- which(h > corte_h)
maior_LD <- order(LD, decreasing = TRUE)[1:5]   # 5 maiores distâncias de Cook

cat("\nCorte 2p/n =", corte_h, " pontos acima:", length(alto_h), "\n")
cat("\nMaiores distâncias de Cook\n")
print(d[maior_LD, ], digits = 4)
cat("\nMaiores alavancagens\n")
print(d[order(h, decreasing = TRUE)[1:5], ], digits = 4)

print(
  ggplot(d, aes(i, h)) +
    geom_segment(aes(xend = i, yend = 0), color = "steelblue", linewidth = 0.3) +
    geom_hline(yintercept = corte_h, linetype = "dashed", color = "firebrick") +
    labs(x = "Índice", y = expression(h[ii]))
)
salvar("alavancagem.pdf", h = 3)

print(
  ggplot(d, aes(i, LD)) +
    geom_segment(aes(xend = i, yend = 0), color = "steelblue", linewidth = 0.3) +
    geom_text(data = d[maior_LD, ], aes(label = i), size = 2.5, vjust = -0.3) +
    labs(x = "Índice", y = "Distância de Cook")
)
salvar("cook.pdf", h = 3)

# ---- 7. Temperatura máxima ----

print(
  ggplot(d, aes(tmax, td)) +
    geom_point(size = 0.6, color = "steelblue") + limites +
    labs(x = "tmax (°C)", y = "Resíduo componente do desvio")
)
salvar("residuo_tmax.pdf", w = 4, h = 3.5)

# Variável adicionada: resíduo de Pearson do modelo sem tmax contra o resíduo
# da regressão ponderada de tmax nas demais covariáveis
G0 <- update(G, . ~ . - tmax)
w <- weights(G0, type = "working")
aux <- lm(tmax ~ sen1 + cos1 + sen2 + cos2 + ylag, data = dados, weights = w)
va <- data.frame(x = sqrt(w) * residuals(aux),
                 y = residuals(G0, type = "pearson"))

print(
  ggplot(va, aes(x, y)) +
    geom_point(size = 0.6, color = "steelblue") +
    geom_smooth(method = "lm", formula = y ~ x - 1, se = FALSE,
                color = "firebrick", linewidth = 0.6) +
    labs(x = "Resíduo ponderado de tmax", y = "Resíduo de Pearson (sem tmax)")
)
salvar("variavel_adicionada.pdf", w = 4, h = 3.5)

# ---- 8. Observado contra ajustado ----

print(
  ggplot(d, aes(mu + 1, casos + 1)) +
    geom_point(size = 0.6, color = "steelblue") +
    geom_abline(linetype = "dashed") +
    scale_x_log10() + scale_y_log10() +
    labs(x = "Casos ajustados + 1", y = "Casos observados + 1")
)
salvar("observado_ajustado.pdf", w = 5, h = 4.5)

# Eixo x igual ao da figura das séries: o ano em janeiro e "jul" menor
meses <- c("jan", "fev", "mar", "abr", "mai", "jun",
           "jul", "ago", "set", "out", "nov", "dez")
rotulo_data <- function(d) {
  mes <- as.integer(format(d, "%m"))
  texto <- ifelse(mes == 1, paste0("'", format(d, "%Y"), "'"),
                  paste0("scriptstyle('", meses[mes], "')"))
  parse(text = texto)
}

print(
  ggplot(d, aes(data)) +
    geom_line(aes(y = casos, color = "Observado"), linewidth = 0.4) +
    geom_line(aes(y = mu, color = "Ajustado"), linewidth = 0.5, linetype = "11", alpha = 0.9) +
    scale_color_manual(values = c(Observado = "black", Ajustado = "steelblue")) +
    scale_x_date(breaks = seq(as.Date("2010-01-01"), as.Date("2026-01-01"), "6 months"),
                 labels = rotulo_data) +
    labs(x = "Semana", y = "Número de casos", color = NULL) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid.major = element_line(color = "grey90"),
          legend.position = "inside", legend.position.inside = c(0.1, 0.85))
)
salvar("serie_ajustado.pdf")

# ---- Influência: reajuste sem os pontos destacados ----

ajustes <- list(completo = G,
                sem_alta_alavancagem = update(G, data = dados[-alto_h, ]),
                sem_maiores_cook = update(G, data = dados[-maior_LD, ]))

cat("\nInfluência sobre beta_tmax\n")
print(t(sapply(ajustes, function(m) {
  co <- summary(m)$coefficients["tmax", ]
  c(n = nobs(m), beta = co[[1]], erro_padrao = co[[2]], valor_p = co[[4]],
    variacao = 100 * (co[[1]] / coef(G)[["tmax"]] - 1), alpha = 1 / m$theta)
})))

cat("\nTodos os coeficientes\n")
print(round(sapply(ajustes, coef), 4))
