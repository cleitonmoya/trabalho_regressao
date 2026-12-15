# Análise exploratória dos dados de dengue em São Carlos

library(ggplot2)
library(tidyr)

setwd(dirname(this.path::this.path()))

# Leitura dos dados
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

# Número de casos em escala ln (+1, pois há semanas sem casos)
data$ln_casos <- log(data$casos + 1)

vars <- c("casos", "tmax", "rh", "precip")
vars_ln <- c("casos", "ln_casos", "tmax", "rh", "precip")
rotulos <- c(casos = "Núm. de casos", ln_casos = "log(casos + 1)",
             tmax = "Temp. máx. (°C)", rh = "Umidade rel. (%)",
             precip = "Precipitação (mm)")

# Tema dos gráficos ggplot
theme_set(theme_bw(base_size = 10) +
            theme(panel.grid = element_blank(), strip.background = element_blank()))

# Formato longo: uma linha por (data, variável)
long <- pivot_longer(data, all_of(vars_ln), names_to = "variavel", values_to = "valor")
long$variavel <- factor(long$variavel, levels = vars_ln, labels = rotulos)

# Os gráficos do R base (1 e 2) vêm antes dos ggplot: quando um gráfico base
# vem logo depois de um ggplot, o RStudio deixa o ggplot em branco

# 1. Diagramas de dispersão cruzando as variáveis
op <- par(mfrow = c(5, 5), mar = c(0, 0, 0, 0), oma = c(4, 4, 1, 1), cex.axis = 0.8)
for (i in vars_ln) {       # linhas
  for (j in vars_ln) {     # colunas
    # Acima da diagonal: painel em branco (a matriz é simétrica)
    if (which(vars_ln == j) > which(vars_ln == i)) {
      plot.new()
      next
    }
    if (i == j) {
      hist(data[[j]], main = "", axes = FALSE, col = "steelblue", border = "white")
    } else {
      plot(data[[j]], data[[i]], axes = FALSE, pch = 16, col = adjustcolor("steelblue", 0.3))
    }
    box()
    # Nomes e eixos somente nas bordas
    if (j == vars_ln[1]) {
      if (i != j) axis(2)
      mtext(rotulos[i], side = 2, line = 2.5, cex = 0.55)
    }
    if (i == vars_ln[5]) {
      axis(1)
      mtext(rotulos[j], side = 1, line = 2.5, cex = 0.55)
    }
  }
}
par(op)

# 2. Autocorrelação de ln(casos + 1), até 52 semanas
acf(data$ln_casos, lag.max = 52, col = "steelblue", lwd = 3, main = "",
    xlab = "Defasagem (semanas)", ylab = "Autocorrelação de log(casos + 1)",
    cex.axis = 0.8, cex.lab = 0.8)

# 3. Gráficos das variáveis no tempo
meses <- c("jan", "fev", "mar", "abr", "mai", "jun",
           "jul", "ago", "set", "out", "nov", "dez")

# Rótulo do eixo x: o ano (maior) em janeiro e o nome do mês (menor) nos demais
rotulo_data <- function(d) {
  mes <- as.integer(format(d, "%m"))
  texto <- ifelse(mes == 1, paste0("'", format(d, "%Y"), "'"),
                  paste0("scriptstyle('", meses[mes], "')"))
  parse(text = texto)
}

print(
  ggplot(long, aes(data_ini, valor)) +
    geom_line(color = "steelblue", linewidth = 0.3) +
    facet_wrap(~variavel, scales = "free_y", ncol = 1,
               axes = "all_x", axis.labels = "margins") +
    labs(x = NULL, y = NULL) +
    scale_x_date(breaks = seq(as.Date("2010-01-01"), as.Date("2026-01-01"), "6 months"),
                 labels = rotulo_data) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          strip.text = element_text(margin = margin(b = 2)),
          panel.spacing = unit(2, "pt"))
)

# 4. Histogramas
print(
  ggplot(long[long$variavel != rotulos["ln_casos"], ], aes(valor)) +
    geom_histogram(bins = 30, fill = "steelblue", color = "white") +
    facet_wrap(~variavel, scales = "free") +
    labs(x = NULL, y = "Frequência")
)

# 5. Boxplots por mês
long$mes <- factor(meses[as.integer(format(long$data_ini, "%m"))], levels = meses)

print(
  ggplot(long, aes(mes, valor)) +
    geom_boxplot(color = "steelblue", linewidth = 0.3, outlier.size = 0.5) +
    facet_wrap(~variavel, scales = "free_y", ncol = 1,
               axes = "all_x", axis.labels = "margins") +
    labs(x = NULL, y = NULL) +
    theme(strip.text = element_text(margin = margin(b = 2)),
          panel.spacing = unit(2, "pt"))
)

# 6. Estatísticas descritivas básicas
print(sapply(data[vars], function(x) c(min = min(x), max = max(x), media = mean(x), variancia = var(x))))
