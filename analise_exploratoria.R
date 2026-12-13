# Análise exploratória dos dados de dengue em São Carlos

library(ggplot2)
library(tidyr)

setwd(dirname(this.path::this.path()))

# Leitura dos dados
data <- read.csv("dengue_saocarlos.csv")
data$data_ini <- as.Date(data$data_ini)

vars <- c("casos", "tmax", "rh", "precip")

# Formato longo: uma linha por (data, variável)
long <- pivot_longer(data, all_of(vars), names_to = "variavel", values_to = "valor")

# 1. Gráficos das variáveis no tempo
print(
  ggplot(long, aes(data_ini, valor)) +
    geom_line() +
    facet_wrap(~variavel, scales = "free_y", ncol = 1)
)

# 2. Histogramas
print(
  ggplot(long, aes(valor)) +
    geom_histogram(bins = 30) +
    facet_wrap(~variavel, scales = "free")
)

# 3. Diagramas de dispersão cruzando as variáveis
op <- par(mfrow = c(4, 4), mar = c(0, 0, 0, 0), oma = c(4, 4, 1, 1))
for (i in vars) {       # linhas
  for (j in vars) {     # colunas
    if (i == j) {
      hist(data[[j]], main = "", axes = FALSE, col = "steelblue", border = "steelblue")
    } else {
      plot(data[[j]], data[[i]], axes = FALSE, pch = 16, col = adjustcolor("steelblue", 0.3))
    }
    box()
    # Nomes e eixos somente nas bordas
    if (j == vars[1]) {
      if (i != j) axis(2)
      mtext(i, side = 2, line = 2.5)
    }
    if (i == vars[4]) {
      axis(1)
      mtext(j, side = 1, line = 2.5)
    }
  }
}
par(op)

# 4. Estatísticas descritivas básicas
print(sapply(data[vars], function(x) c(min = min(x), max = max(x), media = mean(x))))
