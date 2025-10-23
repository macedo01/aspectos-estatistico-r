# Lendo os dados
dados = read.csv(file="GPU_benchmarks_v7.csv", header = TRUE, sep = ",")

# Selecionando as quatro colunas de interesse
dados = dados[, c("price", "gpuValue", "TDP", "powerPerformance")]

# Removendo linhas com valores nulos
dados_limpos = na.omit(dados)

# Obtendo uma amostra dos dados
n = 100
set.seed(2025)
amostra = dados_limpos[sample(nrow(dados_limpos), n), ]

# Salvando a amostra
#write.csv(amostra, "GPU_sample_100.csv", row.names = FALSE)


par(mai=c(0.57, 0.57, 0.01, 0.01))
par(mgp = c(2, 0.6, 0))   # aproxima os números do eixo


pegaPlots = function(x, subtitle=""){
  
  minimo <- min(x)
  maximo <- max(x)
  k <- sqrt(length(x))
  h <- (maximo - minimo) / k
  
  # Criar limites
  limites <- seq(minimo, maximo, by = h)
  
  # Criar os intervalos e tabela
  intervalos <- cut(x, breaks = limites, include.lowest = TRUE)

  freq_abs_x = table(intervalos)
  freq_rel_x = prop.table(freq_abs_x)
  
  tabela_freq_x <- data.frame(
    Intervalo = names(freq_abs_x),
    Frequencia = as.vector(freq_abs_x),
    `Frequencia Relativa (%)` = round(100 * as.vector(freq_rel_x), 2)
  )
  
  # Histograma do preço das GPUs (base R)
  
  par(mai=c(0.57, 0.57, 0.01, 0.01))
  par(mgp = c(2, 0.6, 0))   # aproxima os números do eixo
  
  resHist = hist(
    x,
    main = "",
    xlab = subtitle,
    ylab = "Frequência",
    col = "blue",
    border = "black",
    breaks = limites
  )
  
  # Adiciona uma linha vertical indicando a média
  abline(v = mean(x, na.rm = TRUE),
         col = "red", lwd = 2, lty = 2)
  
  # Adiciona uma linha vertical indicando a mediana
  abline(v = median(x, na.rm = TRUE),
         col = "darkgreen", lwd = 2, lty = 2)
  
  # Legenda para as linhas
  legend(
    "topright",
    legend = c("Média", "Mediana"),
    col = c("red", "darkgreen"),
    lwd = 2,
    lty = 2,
    bty = "n"
  )
  

  res = list()
  
  par(mai=c(0.01, 0.57, 0.01, 0.01))
  par(mgp = c(2, 0.6, 0))   # aproxima os números do eixo
  
  res[[1]] = boxplot(x, ylab = subtitle)
  res[[2]] = resHist 
  res[[3]] = tabela_freq_x
    
  return(res)
}

TDP = amostra$TDP
price = amostra$price
gpuValue = amostra$gpuValue
powerPerformance = amostra$powerPerformance

tdp_results = pegaPlots(TDP, subtitle = "TDP (W)")
price_results = pegaPlots(price, subtitle = "Price (US$)")
gpuValue_results = pegaPlots(gpuValue, subtitle = "gpuValue (G3D Mark / $)")
powerPerformance_results = pegaPlots(powerPerformance, subtitle = "Power Performance (G3D Mark / W)")


# Análise Descritiva
desc <- data.frame(
  Variável = names(amostra),
  Média = sapply(amostra, mean),
  Mediana = sapply(amostra, median),
  Desvio_Padrão = sapply(amostra, sd),
  Mínimo = sapply(amostra, min),
  Máximo = sapply(amostra, max),
  Amplitude = sapply(amostra, function(x) max(x) - min(x)),
  Q1 = sapply(amostra, function(x) quantile(x, 0.25)),
  Q3 = sapply(amostra, function(x) quantile(x, 0.75)),
  IQR = sapply(amostra, IQR)
)

# Teste de normalidade
shapiro.test(data$price)
shapiro.test(data$gpuValue)
shapiro.test(data$TDP)
shapiro.test(data$powerPerformance)


# Wilcoxon
wilcox.test(data$gpuValue, data$powerPerformance, paired = FALSE, conf.int = TRUE)


# Correlação de Spearman 
cor.test(data$price, data$gpuValue, method = "spearman")
cor.test(data$price, data$TDP, method = "spearman")
cor.test(data$gpuValue, data$powerPerformance, method = "spearman")
cor.test(data$TDP, data$powerPerformance, method = "spearman")

# matriz completa
cor_matrix <- cor(data, method = "spearman")
cor_matrix

