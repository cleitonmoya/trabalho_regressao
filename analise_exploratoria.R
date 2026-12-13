# Análise exploratória dos dados de dengue em São Carlos

library(ggplot2)
library(tidyr)

setwd(dirname(this.path::this.path()))

# Leitura dos dados
data <- read.csv("dengue_saocarlos.csv")
data$data_ini <- as.Date(data$data_ini)

vars <- c("casos", "tmax", "rh", "precip")
rotulos <- c(casos = "Núm. de casos", tmax = "Temp. máx. (°C)",
             rh = "Umidade rel. (%)", precip = "Precipitação (mm)")

# Tema dos gráficos ggplot
theme_set(theme_bw(base_size = 10) +
            theme(panel.grid = element_blank(), strip.background = element_blank()))

# Formato longo: uma linha por (data, variável)
long <- pivot_longer(data, all_of(vars), names_to = "variavel", values_to = "valor")
long$variavel <- factor(long$variavel, levels = vars, labels = rotulos)

# 1. Gráficos das variáveis no tempo
print(
  ggplot(long, aes(data_ini, valor)) +
    geom_line(color = "steelblue") +
    facet_wrap(~variavel, scales = "free_y", ncol = 1) +
    labs(x = "Data", y = NULL) +
    scale_x_date(breaks = seq(as.Date("2010-01-01"), as.Date("2026-01-01"), "6 months"),
                 date_labels = "%m/%Y") +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
)

# 2. Histogramas
print(
  ggplot(long, aes(valor)) +
    geom_histogram(bins = 30, fill = "steelblue", color = "white") +
    facet_wrap(~variavel, scales = "free") +
    labs(x = NULL, y = "Frequência")
)

# 3. Diagramas de dispersão cruzando as variáveis
op <- par(mfrow = c(4, 4), mar = c(0, 0, 0, 0), oma = c(4, 4, 1, 1), cex.axis = 0.8)
for (i in vars) {       # linhas
  for (j in vars) {     # colunas
    if (i == j) {
      hist(data[[j]], main = "", axes = FALSE, col = "steelblue", border = "white")
    } else {
      plot(data[[j]], data[[i]], axes = FALSE, pch = 16, col = adjustcolor("steelblue", 0.3))
    }
    box()
    # Nomes e eixos somente nas bordas
    if (j == vars[1]) {
      if (i != j) axis(2)
      mtext(rotulos[i], side = 2, line = 2.5, cex = 0.7)
    }
    if (i == vars[4]) {
      axis(1)
      mtext(rotulos[j], side = 1, line = 2.5, cex = 0.7)
    }
  }
}
par(op)

# 4. Estatísticas descritivas básicas
print(sapply(data[vars], function(x) c(min = min(x), max = max(x), media = mean(x))))
