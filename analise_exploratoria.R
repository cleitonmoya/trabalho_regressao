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
pairs(data[vars])

# 4. Estatísticas descritivas básicas
print(sapply(data[vars], function(x) c(min = min(x), max = max(x), media = mean(x))))
