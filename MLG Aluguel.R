# --- MLG: Aluguéis de Munique --- #

# Pacotes
library(gamlss)
library(gamlss.data)
library(car)
library(MASS)
library(glmtoolbox)

pasta_base <- "/Users/macbookpro/Desktop/unb/MlG/lista 2"

# Paleta de cores (Verde UnB e apoios)
verde <- "#006633"
verde_caixa <- "#4D9973"
azul_apoio <- "#003366"
cinza_ref <- "gray40"


### 1. TRATAMENTO DOS DADOS

# Carregamento das variáveis do enunciado
data(rent99)

dados_rent <- rent99[, c(
  "rent", "area", "yearc", "location",
  "bath", "kitchen", "cheating"
)]

dim(dados_rent)
str(dados_rent)

# Valores ausentes e registros com características iguais
colSums(is.na(dados_rent))
sum(duplicated(dados_rent))

# Amplitudes das variáveis quantitativas
summary(dados_rent[, c("rent", "area", "yearc")])

c(
  Alugueis_nao_positivos = sum(dados_rent$rent <= 0, na.rm = TRUE),
  Areas_nao_positivas = sum(dados_rent$area <= 0, na.rm = TRUE)
)

# Conferência dos códigos antes da recodificação
categoricas <- c("location", "bath", "kitchen", "cheating")

lapply(dados_rent[categoricas], table, useNA = "ifany")

stopifnot(
  is.numeric(dados_rent$yearc),
  all(na.omit(dados_rent$location) %in% 1:3),
  all(na.omit(dados_rent$bath) %in% 0:1),
  all(na.omit(dados_rent$kitchen) %in% 0:1),
  all(na.omit(dados_rent$cheating) %in% 0:1)
)

# Categorias conforme o enunciado
dados_rent$location <- factor(
  dados_rent$location,
  levels = c(1, 2, 3),
  labels = c("Média", "Boa", "Excelente")
)

dados_rent$bath <- factor(
  dados_rent$bath,
  levels = c(0, 1),
  labels = c("Padrão", "Premium")
)

dados_rent$kitchen <- factor(
  dados_rent$kitchen,
  levels = c(0, 1),
  labels = c("Padrão", "Premium")
)

dados_rent$cheating <- factor(
  dados_rent$cheating,
  levels = c(0, 1),
  labels = c("Ausente", "Presente")
)

# Identificação dos registros
dados_rent$id <- seq_len(nrow(dados_rent))

# Conferência da base preparada
str(dados_rent)


### 2. ANÁLISE DESCRITIVA

# Pasta dos gráficos
pasta_graficos <- file.path(
  pasta_base, "graficos", "analise_descritiva"
)

dir.create(
  pasta_graficos,
  recursive = TRUE,
  showWarnings = FALSE
)


### 2.1 CARACTERIZAÇÃO DAS VARIÁVEIS

# Medidas resumo
numericas_rent <- dados_rent[, c("rent", "area", "yearc")]

resumo_rent <- rbind(
  Observacoes = sapply(numericas_rent, function(x) sum(!is.na(x))),
  Minimo = sapply(numericas_rent, min, na.rm = TRUE),
  Primeiro_quartil = sapply(
    numericas_rent, quantile, probs = 0.25, na.rm = TRUE
  ),
  Mediana = sapply(numericas_rent, median, na.rm = TRUE),
  Media = sapply(numericas_rent, mean, na.rm = TRUE),
  Terceiro_quartil = sapply(
    numericas_rent, quantile, probs = 0.75, na.rm = TRUE
  ),
  Maximo = sapply(numericas_rent, max, na.rm = TRUE),
  Desvio_padrao = sapply(numericas_rent, sd, na.rm = TRUE)
)

round(resumo_rent, 2)

# Frequências das categorias entre os registros válidos
frequencias_rent <- lapply(dados_rent[categoricas], function(x) {
  frequencia <- table(x)
  cbind(
    Frequencia = frequencia,
    Percentual = round(100 * prop.table(frequencia), 2)
  )
})

frequencias_rent

# Histogramas das variáveis quantitativas
png(
  file.path(pasta_graficos, "01_histogramas.png"),
  width = 4200, height = 1800, res = 300, bg = "white"
)

par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1.5), las = 1)

hist(
  dados_rent$rent,
  main = "Aluguel líquido mensal",
  xlab = "Aluguel (euros)", ylab = "Frequência",
  col = verde_caixa, border = verde
)

hist(
  dados_rent$area,
  main = "Área útil",
  xlab = expression("Área (" * m^2 * ")"), ylab = "Frequência",
  col = verde_caixa, border = verde
)

hist(
  dados_rent$yearc,
  main = "Ano de construção",
  xlab = "Ano", ylab = "Frequência",
  col = verde_caixa, border = verde
)

dev.off()

# Gráficos de barras das variáveis categóricas
titulos_categorias <- c(
  "Qualidade da localização",
  "Qualidade do banheiro",
  "Qualidade da cozinha",
  "Aquecimento central"
)

png(
  file.path(pasta_graficos, "02_frequencias_categorias.png"),
  width = 3600, height = 2700, res = 300, bg = "white"
)

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (j in seq_along(categoricas)) {
  tab <- table(dados_rent[[categoricas[j]]])
  barplot(
    tab,
    main = titulos_categorias[j],
    ylab = "Número de apartamentos",
    ylim = c(0, max(tab) * 1.12),
    col = verde_caixa, border = verde
  )
}

dev.off()


### 2.2 RELAÇÃO ENTRE ALUGUEL E COVARIÁVEIS

# Correlações de Pearson
round(cor(numericas_rent, use = "complete.obs"), 3)

# Gráficos de dispersão com reta de referência
png(
  file.path(pasta_graficos, "03_aluguel_area_ano.png"),
  width = 3600, height = 1800, res = 300, bg = "white"
)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

plot(
  dados_rent$area, dados_rent$rent,
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.45),
  main = "Aluguel e área útil",
  xlab = expression("Área (" * m^2 * ")"),
  ylab = "Aluguel mensal (euros)"
)
grid(col = "gray88", lty = "dotted")
abline(lm(rent ~ area, data = dados_rent), col = azul_apoio, lwd = 2.2)

plot(
  dados_rent$yearc, dados_rent$rent,
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.45),
  main = "Aluguel e ano de construção",
  xlab = "Ano de construção",
  ylab = "Aluguel mensal (euros)"
)
grid(col = "gray88", lty = "dotted")
abline(lm(rent ~ yearc, data = dados_rent), col = azul_apoio, lwd = 2.2)

dev.off()

# Medidas do aluguel por categoria
resumos_grupos <- lapply(categoricas, function(variavel) {
  aggregate(
    dados_rent$rent,
    by = list(Categoria = dados_rent[[variavel]]),
    FUN = function(x) {
      c(
        Observacoes = sum(!is.na(x)),
        Media = mean(x, na.rm = TRUE),
        Mediana = median(x, na.rm = TRUE),
        Desvio_padrao = sd(x, na.rm = TRUE)
      )
    }
  )
})

names(resumos_grupos) <- categoricas
resumos_grupos

# Boxplots do aluguel por categoria
png(
  file.path(pasta_graficos, "04_boxplots_aluguel.png"),
  width = 3600, height = 2700, res = 300, bg = "white"
)

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

boxplot(
  rent ~ location, data = dados_rent,
  main = "Aluguel por localização",
  xlab = "Localização", ylab = "Aluguel mensal (euros)",
  col = verde_caixa, border = "gray15", outline = FALSE
)

boxplot(
  rent ~ bath, data = dados_rent,
  main = "Aluguel por qualidade do banheiro",
  xlab = "Banheiro", ylab = "Aluguel mensal (euros)",
  col = verde_caixa, border = "gray15", outline = FALSE
)

boxplot(
  rent ~ kitchen, data = dados_rent,
  main = "Aluguel por qualidade da cozinha",
  xlab = "Cozinha", ylab = "Aluguel mensal (euros)",
  col = verde_caixa, border = "gray15", outline = FALSE
)

boxplot(
  rent ~ cheating, data = dados_rent,
  main = "Aluguel por aquecimento central",
  xlab = "Aquecimento central", ylab = "Aluguel mensal (euros)",
  col = verde_caixa, border = "gray15", outline = FALSE
)

dev.off()

# Associação entre as covariáveis
r_area_ano <- round(cor(dados_rent$area, dados_rent$yearc), 3)

png(
  file.path(pasta_graficos, "05_correlacoes_covariaveis.png"),
  width = 3600, height = 2700, res = 300, bg = "white"
)

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

plot(
  dados_rent$yearc, dados_rent$area,
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.45),
  main = paste0("Área útil e ano de construção (r = ", r_area_ano, ")"),
  xlab = "Ano de construção",
  ylab = expression("Área (" * m^2 * ")")
)
grid(col = "gray88", lty = "dotted")
abline(lm(area ~ yearc, data = dados_rent), col = azul_apoio, lwd = 2.2)

boxplot(
  area ~ location, data = dados_rent,
  main = "Área útil por localização",
  xlab = "Localização", ylab = expression("Área (" * m^2 * ")"),
  col = verde_caixa, border = "gray15", outline = FALSE
)

boxplot(
  yearc ~ location, data = dados_rent,
  main = "Ano de construção por localização",
  xlab = "Localização", ylab = "Ano de construção",
  col = verde_caixa, border = "gray15", outline = FALSE
)

boxplot(
  yearc ~ cheating, data = dados_rent,
  main = "Ano de construção por aquecimento central",
  xlab = "Aquecimento central", ylab = "Ano de construção",
  col = verde_caixa, border = "gray15", outline = FALSE
)

dev.off()


### 3. MLGs HOMOSCEDÁSTICOS

# Pasta dos gráficos
pasta_normal <- file.path(
  pasta_base, "graficos", "modelos_normais"
)

dir.create(pasta_normal, recursive = TRUE, showWarnings = FALSE)


### 3.1 AJUSTE E SELEÇÃO DOS MODELOS CANDIDATOS

# Modelo completo
normal_completo <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = gaussian(link = "identity"),
  data = dados_rent
)

summary(normal_completo)

# Seleção backward por AIC
normal_selecionado <- stepAIC(
  normal_completo,
  direction = "backward",
  trace = TRUE
)

formula(normal_selecionado)
summary(normal_selecionado)

# Comparação dos ajustes
modelos_normais <- list(
  Completo = normal_completo,
  Selecionado = normal_selecionado
)

comparacao_normal <- data.frame(
  Modelo = names(modelos_normais),
  Observacoes = sapply(modelos_normais, nobs),
  Coeficientes = sapply(modelos_normais, function(m) m$rank),
  GL_residuais = sapply(modelos_normais, df.residual),
  Deviance = sapply(modelos_normais, deviance),
  AIC = sapply(modelos_normais, AIC),
  row.names = NULL
)

print(comparacao_normal, digits = 6, row.names = FALSE)

# Testes F para retirada de cada termo
drop1(normal_selecionado, test = "F")

# Variância residual e precisão
sigma2_normal <- sum(residuals(normal_selecionado)^2) /
  df.residual(normal_selecionado)

phi_normal <- 1 / sigma2_normal

# Coeficiente de determinação
r2_normal <- cor(
  dados_rent$rent,
  fitted(normal_selecionado)
)^2

data.frame(
  Variancia_residual = sigma2_normal,
  Desvio_padrao_residual = sqrt(sigma2_normal),
  Precisao = phi_normal,
  R2 = r2_normal
)


### 3.2 DIAGNÓSTICO DO MODELO

# Resíduos e medidas de influência
residuo_normal <- rstandard(normal_selecionado)
ajustado_normal <- fitted(normal_selecionado)
h_normal <- hatvalues(normal_selecionado)
cook_normal <- cooks.distance(normal_selecionado)

n <- nobs(normal_selecionado)
p <- normal_selecionado$rank
indice <- seq_len(n)

# Painel de diagnóstico
png(
  file.path(pasta_normal, "01_diagnostico_normal.png"),
  width = 3600, height = 2700, res = 300, bg = "white"
)

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

plot(
  ajustado_normal, residuo_normal,
  main = "Resíduos e ajustados",
  xlab = "Aluguel médio ajustado (euros)",
  ylab = "Resíduo padronizado",
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.65)
)
abline(h = 0, col = cinza_ref, lwd = 1.8)
abline(h = c(-2, 2), col = azul_apoio, lty = 2)

plot(
  indice, residuo_normal,
  main = "Resíduos por índice",
  xlab = "Índice da observação",
  ylab = "Resíduo padronizado",
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.65)
)
abline(h = 0, col = cinza_ref, lwd = 1.8)
abline(h = c(-2, 2), col = azul_apoio, lty = 2)

plot(
  indice, h_normal,
  main = "Alavancagem",
  xlab = "Índice da observação",
  ylab = "Medida h",
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.65)
)
abline(h = 2 * p / n, col = azul_apoio, lty = 2, lwd = 1.5)

plot(
  indice, cook_normal,
  main = "Distância de Cook",
  xlab = "Índice da observação",
  ylab = "Distância de Cook",
  type = "h", col = verde
)
abline(h = 4 / n, col = azul_apoio, lty = 2, lwd = 1.5)

dev.off()

# Envelope simulado
set.seed(123)

png(
  file.path(pasta_normal, "02_envelope_normal.png"),
  width = 2400, height = 2400, res = 300, bg = "white"
)

par(pty = "s", mar = c(4.5, 4.5, 2.5, 1.5), las = 1)

envelope(
  normal_selecionado,
  rep = 100,
  conf = 0.95,
  type = "quantile",
  col = verde,
  pch = 16,
  cex = 0.6,
  xlab = "Percentis da N(0,1)",
  ylab = "Resíduos quantílicos",
  main = "Envelope simulado - Normal (identidade)"
)

dev.off()

# Resíduos e covariáveis quantitativas
png(
  file.path(pasta_normal, "03_residuos_covariaveis.png"),
  width = 3600, height = 1800, res = 300, bg = "white"
)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

plot(
  dados_rent$area, residuo_normal,
  main = "Resíduos e área",
  xlab = expression("Área útil (" * m^2 * ")"),
  ylab = "Resíduo padronizado",
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.65)
)
abline(h = 0, col = cinza_ref, lwd = 1.8)
abline(h = c(-2, 2), col = azul_apoio, lty = 2)

plot(
  dados_rent$yearc, residuo_normal,
  main = "Resíduos e ano de construção",
  xlab = "Ano de construção",
  ylab = "Resíduo padronizado",
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.65)
)
abline(h = 0, col = cinza_ref, lwd = 1.8)
abline(h = c(-2, 2), col = azul_apoio, lty = 2)

dev.off()

# Boxplots dos resíduos por categoria
png(
  file.path(pasta_normal, "04_residuos_categorias.png"),
  width = 3600, height = 2700, res = 300, bg = "white"
)

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (variavel in c("location", "bath", "kitchen", "cheating")) {
  boxplot(
    residuo_normal ~ dados_rent[[variavel]],
    main = switch(
      variavel,
      location = "Resíduos por localização",
      bath = "Resíduos por banheiro",
      kitchen = "Resíduos por cozinha",
      cheating = "Resíduos por aquecimento"
    ),
    xlab = "",
    ylab = "Resíduo padronizado",
    outline = FALSE,
    col = verde_caixa,
    border = "gray15"
  )
  abline(h = 0, col = cinza_ref, lty = 2, lwd = 1.5)
}

dev.off()

# Registros com maior distância de Cook
diagnostico_normal <- data.frame(
  Observacao = rownames(model.frame(normal_selecionado)),
  Aluguel = dados_rent$rent,
  Ajustado = ajustado_normal,
  Residuo = residuo_normal,
  Alavancagem = h_normal,
  Cook = cook_normal
)

ordem_cook <- order(cook_normal, decreasing = TRUE)

print(
  head(diagnostico_normal[ordem_cook, ], 10),
  digits = 5,
  row.names = FALSE
)

# Quantidade de registros acima das referências
c(
  Alavancagem = sum(h_normal > 2 * p / n),
  Cook = sum(cook_normal > 4 / n),
  Ajustados_nao_positivos = sum(ajustado_normal <= 0)
)


### 3.3 COEFICIENTES E INTERVALOS DE CONFIANÇA

# Intervalos de 95% pela distribuição t
resultado_normal <- coef(summary(normal_selecionado))
critico <- qt(0.975, df = df.residual(normal_selecionado))

tabela_normal <- data.frame(
  Termo = rownames(resultado_normal),
  Estimativa = resultado_normal[, 1],
  Erro_padrao = resultado_normal[, 2],
  IC95_inferior = resultado_normal[, 1] -
    critico * resultado_normal[, 2],
  IC95_superior = resultado_normal[, 1] +
    critico * resultado_normal[, 2],
  Valor_p = resultado_normal[, 4],
  row.names = NULL
)

print(tabela_normal, digits = 5, row.names = FALSE)


### 4. MLGs COM PRECISÃO CONSTANTE

# Pasta dos gráficos
pasta_mlg <- file.path(
  pasta_base, "graficos", "mlgs_precisao_constante"
)

dir.create(pasta_mlg, recursive = TRUE, showWarnings = FALSE)


### 4.1 AJUSTE E SELEÇÃO DOS MODELOS CANDIDATOS

# Modelo normal com ligação log
normal_log_completo <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = gaussian(link = "log"),
  data = dados_rent
)

normal_log_sel <- stepAIC(
  normal_log_completo,
  direction = "backward",
  trace = TRUE
)

# Modelo gama com ligação log
gama_completo <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = Gamma(link = "log"),
  data = dados_rent
)

gama_sel <- stepAIC(
  gama_completo,
  direction = "backward",
  trace = TRUE
)

# Modelo normal inverso com ligação log
inversa_completo <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = inverse.gaussian(link = "log"),
  data = dados_rent
)

inversa_sel <- stepAIC(
  inversa_completo,
  direction = "backward",
  trace = TRUE
)

# Resumos dos modelos selecionados
candidatos_mlg <- list(
  Normal_log = normal_log_sel,
  Gama_log = gama_sel,
  Inversa_log = inversa_sel
)

for (nome in names(candidatos_mlg)) {
  cat("\nModelo:", nome, "\n")
  print(formula(candidatos_mlg[[nome]]))
  print(summary(candidatos_mlg[[nome]]))
}

# Testes F para retirada de termos
for (nome in names(candidatos_mlg)) {
  cat("\nModelo:", nome, "\n")
  print(drop1(candidatos_mlg[[nome]], test = "F"))
}

# Comparação antes e após a seleção
ajustes_mlg <- list(
  Normal_log_completo = normal_log_completo,
  Normal_log_selecionado = normal_log_sel,
  Gama_completo = gama_completo,
  Gama_selecionado = gama_sel,
  Inversa_completo = inversa_completo,
  Inversa_selecionado = inversa_sel
)

comparacao_selecao <- data.frame(
  Modelo = names(ajustes_mlg),
  Coeficientes = sapply(ajustes_mlg, function(m) m$rank),
  AIC = sapply(ajustes_mlg, AIC),
  row.names = NULL
)

print(comparacao_selecao, digits = 7, row.names = FALSE)

# Comparação com o modelo normal anterior
comparaveis_mlg <- c(
  list(Normal_identidade = normal_selecionado),
  candidatos_mlg
)

comparacao_mlg <- data.frame(
  Modelo = names(comparaveis_mlg),
  Observacoes = sapply(comparaveis_mlg, nobs),
  Coeficientes = sapply(comparaveis_mlg, function(m) m$rank),
  Convergiu = sapply(comparaveis_mlg, function(m) m$converged),
  AIC = sapply(comparaveis_mlg, AIC),
  row.names = NULL
)

print(comparacao_mlg, digits = 7, row.names = FALSE)

# Dispersão e precisão pela estimativa de Pearson
parametros_mlg <- data.frame(
  Modelo = names(comparaveis_mlg),
  Dispersao = sapply(
    comparaveis_mlg,
    function(m) sum(residuals(m, type = "pearson")^2) /
      df.residual(m)
  ),
  row.names = NULL
)

parametros_mlg$Precisao <- 1 / parametros_mlg$Dispersao

print(parametros_mlg, digits = 6, row.names = FALSE)


### 4.2 DIAGNÓSTICO DOS MODELOS CANDIDATOS

# Resíduos e medidas de influência
diagnosticos_mlg <- list()

titulos_modelos_mlg <- c(
  Normal_log = "Normal (ligação log)",
  Gama_log = "Gama (ligação log)",
  Inversa_log = "Normal Inversa (ligação log)"
)

for (nome in names(candidatos_mlg)) {
  
  modelo <- candidatos_mlg[[nome]]
  
  residuo <- rstandard(modelo, type = "pearson")
  ajustado <- fitted(modelo)
  h <- hatvalues(modelo)
  cook <- cooks.distance(modelo)
  
  n <- nobs(modelo)
  p <- modelo$rank
  indice <- seq_len(n)
  
  diagnosticos_mlg[[nome]] <- data.frame(
    Observacao = rownames(model.frame(modelo)),
    Aluguel = model.response(model.frame(modelo)),
    Ajustado = unname(ajustado),
    Residuo = unname(residuo),
    Alavancagem = unname(h),
    Cook = unname(cook)
  )
  
  # Painel de diagnóstico
  png(
    file.path(pasta_mlg, paste0("01_diagnostico_", nome, ".png")),
    width = 3600, height = 2700, res = 300, bg = "white"
  )
  
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  plot(
    ajustado, residuo,
    main = "Resíduos e ajustados",
    xlab = "Aluguel médio ajustado (euros)",
    ylab = "Resíduo de Pearson padronizado",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza_ref, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    indice, residuo,
    main = "Resíduos por índice",
    xlab = "Índice da observação",
    ylab = "Resíduo de Pearson padronizado",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza_ref, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    indice, h,
    main = "Alavancagem",
    xlab = "Índice da observação",
    ylab = "Medida h",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 2 * p / n, col = azul_apoio, lty = 2, lwd = 1.5)
  
  plot(
    indice, cook,
    main = "Distância de Cook",
    xlab = "Índice da observação",
    ylab = "Distância de Cook",
    type = "h", col = verde
  )
  abline(h = 4 / n, col = azul_apoio, lty = 2, lwd = 1.5)
  
  dev.off()
  
  # Envelope simulado
  set.seed(123)
  
  png(
    file.path(pasta_mlg, paste0("02_envelope_", nome, ".png")),
    width = 2400, height = 2400, res = 300, bg = "white"
  )
  
  par(pty = "s", mar = c(4.5, 4.5, 2.5, 1.5), las = 1)
  
  envelope(
    modelo,
    rep = 100,
    conf = 0.95,
    type = "quantile",
    col = verde,
    pch = 16,
    cex = 0.6,
    xlab = "Percentis da N(0,1)",
    ylab = "Resíduos quantílicos",
    main = paste("Envelope simulado -", titulos_modelos_mlg[[nome]])
  )
  
  dev.off()
  
  # Resíduos e covariáveis quantitativas
  png(
    file.path(pasta_mlg, paste0("03_residuos_numericas_", nome, ".png")),
    width = 3600, height = 1800, res = 300, bg = "white"
  )
  
  par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  plot(
    dados_rent$area, residuo,
    main = "Resíduos e área",
    xlab = expression("Área útil (" * m^2 * ")"),
    ylab = "Resíduo de Pearson padronizado",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza_ref, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    dados_rent$yearc, residuo,
    main = "Resíduos e ano de construção",
    xlab = "Ano de construção",
    ylab = "Resíduo de Pearson padronizado",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza_ref, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  dev.off()
  
  # Boxplots dos resíduos por categoria
  png(
    file.path(pasta_mlg, paste0("04_residuos_categorias_", nome, ".png")),
    width = 3600, height = 2700, res = 300, bg = "white"
  )
  
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  for (variavel in c("location", "bath", "kitchen", "cheating")) {
    boxplot(
      residuo ~ dados_rent[[variavel]],
      main = switch(
        variavel,
        location = "Resíduos por localização",
        bath = "Resíduos por banheiro",
        kitchen = "Resíduos por cozinha",
        cheating = "Resíduos por aquecimento"
      ),
      xlab = "",
      ylab = "Resíduo de Pearson padronizado",
      outline = FALSE,
      col = verde_caixa,
      border = "gray15"
    )
    abline(h = 0, col = cinza_ref, lty = 2, lwd = 1.5)
  }
  
  dev.off()
  
  # Observações com maior distância de Cook
  cat("\nModelo:", nome, "\n")
  
  ordem <- order(cook, decreasing = TRUE)
  
  print(
    head(diagnosticos_mlg[[nome]][ordem, ], 10),
    digits = 5,
    row.names = FALSE
  )
  
  print(c(
    Alavancagem = sum(h > 2 * p / n),
    Cook = sum(cook > 4 / n)
  ))
}



### 5. MODELOS COM PRECISÃO CONSTANTE

# Pasta dos gráficos
pasta_mlg <- file.path(
  pasta_base, "graficos", "mlgs_precisao_constante"
)

dir.create(pasta_mlg, recursive = TRUE, showWarnings = FALSE)


### 5.1 AJUSTE E SELEÇÃO DOS MODELOS CANDIDATOS

# Normal com ligação log
normal_log_completo <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = gaussian(link = "log"),
  data = dados_rent
)

normal_log_sel <- stepAIC(
  normal_log_completo,
  direction = "backward"
)

# Gama com ligação log
gama_completo <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = Gamma(link = "log"),
  data = dados_rent
)

gama_sel <- stepAIC(
  gama_completo,
  direction = "backward"
)

# Normal inversa com ligação log
inversa_completo <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = inverse.gaussian(link = "log"),
  data = dados_rent
)

inversa_sel <- stepAIC(
  inversa_completo,
  direction = "backward"
)

# Modelos selecionados
candidatos_mlg <- list(
  Normal_log = normal_log_sel,
  Gama_log = gama_sel,
  Inversa_log = inversa_sel
)

titulos_modelos_mlg <- c(
  Normal_log = "Normal (ligação log)",
  Gama_log = "Gama (ligação log)",
  Inversa_log = "Normal Inversa (ligação log)"
)

# Coeficientes e testes para retirada de termos
for (nome in names(candidatos_mlg)) {
  cat("\nModelo:", nome, "\n")
  print(summary(candidatos_mlg[[nome]]))
  print(drop1(candidatos_mlg[[nome]], test = "F"))
}

# Comparação com o normal da etapa anterior
comparaveis_mlg <- c(
  list(Normal_identidade = normal_selecionado),
  candidatos_mlg
)

comparacao_mlg <- data.frame(
  Modelo = names(comparaveis_mlg),
  Observacoes = sapply(comparaveis_mlg, nobs),
  Coeficientes = sapply(comparaveis_mlg, function(m) m$rank),
  Convergiu = sapply(comparaveis_mlg, function(m) m$converged),
  AIC = sapply(comparaveis_mlg, AIC),
  row.names = NULL
)

print(comparacao_mlg, digits = 7, row.names = FALSE)

# Dispersão de Pearson e precisão
dispersao_mlg <- sapply(
  comparaveis_mlg,
  function(m) sum(residuals(m, type = "pearson")^2) /
    df.residual(m)
)

parametros_mlg <- data.frame(
  Modelo = names(comparaveis_mlg),
  Dispersao = unname(dispersao_mlg),
  Precisao = unname(1 / dispersao_mlg)
)

print(parametros_mlg, digits = 6, row.names = FALSE)


### 5.2 DIAGNÓSTICO DOS MODELOS

# Painel comparativo dos envelopes simulados
png(
  file.path(pasta_mlg, "00_envelopes_comparacao.png"),
  width = 4500, height = 1650, res = 300, bg = "white"
)

par(mfrow = c(1, 3), pty = "s", mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (nome in names(candidatos_mlg)) {
  set.seed(123)
  envelope(
    candidatos_mlg[[nome]],
    rep = 100,
    conf = 0.95,
    type = "quantile",
    col = verde,
    pch = 16,
    cex = 0.55,
    ylim = c(-4.5, 6.5),
    xlab = "Percentis da N(0,1)",
    ylab = "Resíduos quantílicos",
    main = titulos_modelos_mlg[[nome]]
  )
}

dev.off()

# Resultados do diagnóstico individual
diagnosticos_mlg <- list()

for (nome in names(candidatos_mlg)) {
  
  modelo <- candidatos_mlg[[nome]]
  residuo <- rstandard(modelo, type = "pearson")
  ajustado <- fitted(modelo)
  h <- hatvalues(modelo)
  cook <- cooks.distance(modelo)
  
  n <- nobs(modelo)
  p <- modelo$rank
  indice <- seq_len(n)
  
  diagnosticos_mlg[[nome]] <- data.frame(
    Observacao = rownames(model.frame(modelo)),
    Aluguel = model.response(model.frame(modelo)),
    Ajustado = unname(ajustado),
    Residuo = unname(residuo),
    Alavancagem = unname(h),
    Cook = unname(cook)
  )
  
  # Painel de resíduos e influência
  png(
    file.path(pasta_mlg, paste0("01_diagnostico_", nome, ".png")),
    width = 3600, height = 2700, res = 300, bg = "white"
  )
  
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  plot(
    ajustado, residuo,
    main = "Resíduos e ajustados",
    xlab = "Aluguel médio ajustado (euros)",
    ylab = "Resíduo de Pearson padronizado",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza_ref, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    indice, residuo,
    main = "Resíduos por índice",
    xlab = "Índice da observação",
    ylab = "Resíduo de Pearson padronizado",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza_ref, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    indice, h,
    main = "Alavancagem",
    xlab = "Índice da observação",
    ylab = "Medida h",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 2 * p / n, col = azul_apoio, lty = 2, lwd = 1.5)
  
  plot(
    indice, cook,
    main = "Distância de Cook",
    xlab = "Índice da observação",
    ylab = "Distância de Cook",
    type = "h", col = verde
  )
  abline(h = 4 / n, col = azul_apoio, lty = 2, lwd = 1.5)
  
  dev.off()
  
  # Envelope simulado individual
  set.seed(123)
  
  png(
    file.path(pasta_mlg, paste0("02_envelope_", nome, ".png")),
    width = 2400, height = 2400, res = 300, bg = "white"
  )
  
  par(pty = "s", mar = c(4.5, 4.5, 2.5, 1.5), las = 1)
  
  envelope(
    modelo,
    rep = 100,
    conf = 0.95,
    type = "quantile",
    col = verde,
    pch = 16,
    cex = 0.6,
    xlab = "Percentis da N(0,1)",
    ylab = "Resíduos quantílicos",
    main = paste("Envelope simulado -", titulos_modelos_mlg[[nome]])
  )
  
  dev.off()
  
  # Resíduos e covariáveis quantitativas
  png(
    file.path(
      pasta_mlg,
      paste0("03_residuos_numericas_", nome, ".png")
    ),
    width = 3600, height = 1800, res = 300, bg = "white"
  )
  
  par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  plot(
    dados_rent$area, residuo,
    main = "Resíduos e área",
    xlab = expression("Área útil (" * m^2 * ")"),
    ylab = "Resíduo de Pearson padronizado",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza_ref, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    dados_rent$yearc, residuo,
    main = "Resíduos e ano de construção",
    xlab = "Ano de construção",
    ylab = "Resíduo de Pearson padronizado",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza_ref, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  dev.off()
  
  # Boxplots dos resíduos por categoria
  png(
    file.path(
      pasta_mlg,
      paste0("04_residuos_categorias_", nome, ".png")
    ),
    width = 3600, height = 2700, res = 300, bg = "white"
  )
  
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  for (variavel in c("location", "bath", "kitchen", "cheating")) {
    boxplot(
      residuo ~ dados_rent[[variavel]],
      main = switch(
        variavel,
        location = "Resíduos por localização",
        bath = "Resíduos por banheiro",
        kitchen = "Resíduos por cozinha",
        cheating = "Resíduos por aquecimento"
      ),
      xlab = "",
      ylab = "Resíduo de Pearson padronizado",
      outline = FALSE,
      col = verde_caixa,
      border = "gray15"
    )
    abline(h = 0, col = cinza_ref, lty = 2, lwd = 1.5)
  }
  
  dev.off()
  
  # Registros com maior distância de Cook
  cat("\nModelo:", nome, "\n")
  
  ordem <- order(cook, decreasing = TRUE)
  
  print(
    head(diagnosticos_mlg[[nome]][ordem, ], 10),
    digits = 5,
    row.names = FALSE
  )
  
  print(c(
    Alavancagem = sum(h > 2 * p / n),
    Cook = sum(cook > 4 / n)
  ))
}


### 5.3 COEFICIENTES E EFEITOS MULTIPLICATIVOS

tabelas_mlg <- lapply(candidatos_mlg, function(modelo) {
  res <- coef(summary(modelo))
  ic <- suppressMessages(confint.default(modelo))
  data.frame(
    Termo = rownames(res),
    Estimativa = res[, 1],
    Erro_padrao = res[, 2],
    Razao_media = exp(res[, 1]),
    IC95_razao_inf = exp(ic[, 1]),
    IC95_razao_sup = exp(ic[, 2]),
    Variacao_pct = (exp(res[, 1]) - 1) * 100,
    Valor_p = res[, 4],
    row.names = NULL
  )
})

for (nome in names(tabelas_mlg)) {
  cat("\nTabela de efeitos - Modelo:", nome, "\n")
  print(tabelas_mlg[[nome]], digits = 5, row.names = FALSE)
}



### 6. MODELOS COM PRECISÃO VARIÁVEL

# Pacotes
library(gamlss)
library(gamlss.ggplots)
library(ggplot2)

# Pasta dos gráficos
pasta_precisao <- file.path(
  pasta_base, "graficos", "precisao_variavel"
)

dir.create(
  pasta_precisao,
  recursive = TRUE,
  showWarnings = FALSE
)

verde <- "#006633"
verde_caixa <- "#4D9973"
azul_apoio <- "#003366"
cinza <- "gray40"


### 6.1 MODELAGEM DA MÉDIA E DA PRECISÃO

# Gama com precisão constante
gama_constante <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ 1,
  family = GA(mu.link = "log", sigma.link = "log"),
  data = dados_rent,
  method = RS(),
  control = gamlss.control(n.cyc = 100)
)

# Gama com precisão variável
gama_variavel <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ area + yearc + location +
    bath + kitchen + cheating,
  family = GA(mu.link = "log", sigma.link = "log"),
  data = dados_rent,
  method = RS(),
  control = gamlss.control(n.cyc = 100)
)

# Seleção no componente sigma
gama_precisao_sel <- stepGAIC(
  gama_variavel,
  what = "sigma",
  direction = "backward",
  k = 2
)

# Estruturas selecionadas
formula(gama_precisao_sel, what = "mu")
formula(gama_precisao_sel, what = "sigma")

# Coeficientes dos dois componentes
summary(gama_precisao_sel)


### 6.2 COMPARAÇÃO E DIAGNÓSTICO

# Comparação dos ajustes
modelos_precisao <- list(
  Constante = gama_constante,
  Variavel_completo = gama_variavel,
  Variavel_selecionado = gama_precisao_sel
)

comparacao_precisao <- data.frame(
  Modelo = names(modelos_precisao),
  Convergiu = sapply(
    modelos_precisao, function(m) m$converged
  ),
  Parametros = sapply(
    modelos_precisao, function(m) m$df.fit
  ),
  Deviance_global = sapply(
    modelos_precisao, function(m) m$G.deviance
  ),
  AIC = sapply(modelos_precisao, AIC),
  row.names = NULL
)

print(comparacao_precisao, digits = 7, row.names = FALSE)

# Teste da precisão constante contra o modelo variável completo
LR.test(gama_constante, gama_variavel)

# Diagnóstico dos modelos constante e selecionado
modelos_diag_precisao <- list(
  Constante = gama_constante,
  Variavel = gama_precisao_sel
)

titulos_precisao <- c(
  Constante = "Gama (precisão constante)",
  Variavel = "Gama (precisão variável)"
)

limite_wp_geral <- 1.15 * max(
  sapply(modelos_diag_precisao, function(m) {
    r <- residuals(m)
    max(abs(sort(r) - qnorm(ppoints(length(r)))), 12 / sqrt(length(r)))
  })
)

# Painel comparativo de worm plots
png(
  file.path(pasta_precisao, "00_wormplots_comparacao.png"),
  width = 3600, height = 1850,
  res = 300, bg = "white"
)

par(mfrow = c(1, 2), pty = "s", mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (nome in names(modelos_diag_precisao)) {
  wp(
    modelos_diag_precisao[[nome]],
    ylim.all = limite_wp_geral,
    pch = 16,
    cex = 0.55,
    col = verde,
    main = titulos_precisao[[nome]]
  )
}

dev.off()

# QQ-plot comparativo simultâneo
grafico_qq_comp <- model_qqplot(
  gama_constante,
  gama_precisao_sel
) +
  scale_color_manual(
    values = c(azul_apoio, verde),
    labels = c("Precisão constante", "Precisão variável"),
    name = "Modelo"
  ) +
  labs(
    title = "Comparação dos resíduos quantílicos",
    x = "Quantis teóricos da N(0,1)",
    y = "Resíduos quantílicos"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "top",
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

ggsave(
  filename = file.path(pasta_precisao, "00_qqplot_comparacao.png"),
  plot = grafico_qq_comp,
  width = 7, height = 6, dpi = 300, bg = "white"
)

# Diagnósticos individuais
for (nome in names(modelos_diag_precisao)) {
  
  modelo <- modelos_diag_precisao[[nome]]
  rq <- residuals(modelo)
  
  # Painel de diagnóstico do GAMLSS
  png(
    file.path(
      pasta_precisao,
      paste0("01_diagnostico_", nome, ".png")
    ),
    width = 3600, height = 2700,
    res = 300, bg = "white"
  )
  
  plot(
    modelo,
    parameters = par(
      mfrow = c(2, 2),
      mar = c(4.5, 4.5, 3, 1.5),
      las = 1,
      pch = 16,
      cex = 0.55,
      col = adjustcolor(verde, alpha.f = 0.65)
    )
  )
  
  dev.off()
  
  # Worm plot individual
  limite_wp <- 1.15 * max(
    abs(sort(rq) - qnorm(ppoints(length(rq)))),
    12 / sqrt(length(rq))
  )
  
  png(
    file.path(
      pasta_precisao,
      paste0("02_wormplot_", nome, ".png")
    ),
    width = 2400, height = 2400,
    res = 300, bg = "white"
  )
  
  par(pty = "s", mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  wp(
    modelo,
    ylim.all = limite_wp,
    pch = 16,
    cex = 0.6,
    col = verde,
    main = paste("Worm plot -", titulos_precisao[[nome]])
  )
  
  dev.off()
}

# Resíduos quantílicos do modelo selecionado
rq_precisao <- residuals(gama_precisao_sel)

# Resíduos e covariáveis quantitativas
png(
  file.path(pasta_precisao, "03_residuos_numericas.png"),
  width = 3600, height = 1800,
  res = 300, bg = "white"
)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

plot(
  dados_rent$area, rq_precisao,
  main = "Resíduos e área",
  xlab = expression("Área útil (" * m^2 * ")"),
  ylab = "Resíduo quantílico",
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.65)
)
abline(h = 0, col = cinza, lwd = 1.8)
abline(h = c(-2, 2), col = azul_apoio, lty = 2)

plot(
  dados_rent$yearc, rq_precisao,
  main = "Resíduos e ano de construção",
  xlab = "Ano de construção",
  ylab = "Resíduo quantílico",
  pch = 16, cex = 0.55,
  col = adjustcolor(verde, alpha.f = 0.65)
)
abline(h = 0, col = cinza, lwd = 1.8)
abline(h = c(-2, 2), col = azul_apoio, lty = 2)

dev.off()

# Boxplots dos resíduos por categoria
png(
  file.path(pasta_precisao, "04_residuos_categorias.png"),
  width = 3600, height = 2700,
  res = 300, bg = "white"
)

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (variavel in c("location", "bath", "kitchen", "cheating")) {
  boxplot(
    rq_precisao ~ dados_rent[[variavel]],
    main = switch(
      variavel,
      location = "Resíduos por localização",
      bath = "Resíduos por banheiro",
      kitchen = "Resíduos por cozinha",
      cheating = "Resíduos por aquecimento"
    ),
    xlab = "",
    ylab = "Resíduo quantílico",
    outline = FALSE,
    col = verde_caixa,
    border = "gray15"
  )
  abline(h = 0, col = cinza, lty = 2, lwd = 1.5)
}

dev.off()

# Resumo dos resíduos
resumo_residuos <- t(sapply(
  modelos_diag_precisao,
  function(m) {
    r <- residuals(m)
    c(
      Media = mean(r),
      Desvio_padrao = sd(r),
      Minimo = min(r),
      Maximo = max(r),
      Fora_de_3 = sum(abs(r) > 3)
    )
  }
))

print(round(resumo_residuos, 4))

# Registros com maiores resíduos absolutos
diagnostico_precisao <- data.frame(
  Observacao = rownames(dados_rent),
  Aluguel = dados_rent$rent,
  Media_ajustada = fitted(gama_precisao_sel, what = "mu"),
  Residuo = rq_precisao
)

ordem <- order(abs(rq_precisao), decreasing = TRUE)

print(
  head(diagnostico_precisao[ordem, ], 10),
  digits = 5,
  row.names = FALSE
)


### 6.3 INTERPRETAÇÃO DOS COMPONENTES

# Efeitos sobre a média
beta_mu <- coef(gama_precisao_sel, what = "mu")
beta_mu <- beta_mu[names(beta_mu) != "(Intercept)"]

efeitos_media <- data.frame(
  Termo = names(beta_mu),
  Coeficiente = unname(beta_mu),
  Razao_medias = unname(exp(beta_mu)),
  Diferenca_percentual = unname(100 * (exp(beta_mu) - 1))
)

print(efeitos_media, digits = 5, row.names = FALSE)

# Efeitos sobre sigma e sobre a precisão
beta_sigma <- coef(gama_precisao_sel, what = "sigma")
beta_sigma <- beta_sigma[names(beta_sigma) != "(Intercept)"]

efeitos_precisao <- data.frame(
  Termo = names(beta_sigma),
  Coeficiente_sigma = unname(beta_sigma),
  Razao_sigma = unname(exp(beta_sigma)),
  Razao_precisao = unname(exp(-2 * beta_sigma))
)

print(efeitos_precisao, digits = 5, row.names = FALSE)

# Média, dispersão e precisão por apartamento
mu_ajustado <- fitted(gama_precisao_sel, what = "mu")
sigma_ajustado <- fitted(gama_precisao_sel, what = "sigma")

parametros_precisao <- data.frame(
  Media = mu_ajustado,
  Sigma = sigma_ajustado,
  Dispersao = sigma_ajustado^2,
  Precisao = 1 / sigma_ajustado^2,
  Variancia = mu_ajustado^2 * sigma_ajustado^2
)

summary(parametros_precisao)


### 7. MODELOS DE QUASE-VEROSSIMILHANÇA

# Pasta dos gráficos
pasta_quase <- file.path(
  pasta_base, "graficos", "quase_verossimilhanca"
)

dir.create(
  pasta_quase,
  recursive = TRUE,
  showWarnings = FALSE
)

verde <- "#006633"
verde_caixa <- "#4D9973"
azul_apoio <- "#003366"
cinza <- "gray40"


### 7.1 AJUSTE DOS MODELOS CANDIDATOS

# Variância constante
quase_constante <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = quasi(link = "log", variance = "constant"),
  data = dados_rent
)

# Variância proporcional à média
quase_mu <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = quasi(link = "log", variance = "mu"),
  data = dados_rent
)

# Variância proporcional ao quadrado da média
quase_mu2 <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = quasi(link = "log", variance = "mu^2"),
  data = dados_rent
)

# Variância proporcional ao cubo da média
quase_mu3 <- glm(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  family = quasi(link = "log", variance = "mu^3"),
  data = dados_rent
)

# Modelos candidatos
modelos_quase <- list(
  Constante = quase_constante,
  Mu = quase_mu,
  Mu2 = quase_mu2,
  Mu3 = quase_mu3
)

titulos_quase <- c(
  Constante = "V(mu) = 1",
  Mu = "V(mu) = mu",
  Mu2 = "V(mu) = mu²",
  Mu3 = "V(mu) = mu³"
)

# Coeficientes e testes para retirada de termos
for (nome in names(modelos_quase)) {
  cat("\nModelo:", titulos_quase[[nome]], "\n")
  print(summary(modelos_quase[[nome]]))
  print(drop1(modelos_quase[[nome]], test = "F"))
}

# Convergência e dispersão de Pearson
resumo_quase <- data.frame(
  Modelo = unname(titulos_quase),
  Observacoes = sapply(modelos_quase, nobs),
  Coeficientes = sapply(modelos_quase, function(m) m$rank),
  Convergiu = sapply(modelos_quase, function(m) m$converged),
  Dispersao = sapply(
    modelos_quase,
    function(m) summary(m)$dispersion
  ),
  row.names = NULL
)

print(resumo_quase, digits = 6, row.names = FALSE)


### 7.2 DIAGNÓSTICO DOS MODELOS

# Resíduos escalonados e influência, conforme a aula
diagnosticos_quase <- list()

for (nome in names(modelos_quase)) {
  
  modelo <- modelos_quase[[nome]]
  dispersao <- summary(modelo)$dispersion
  h <- hatvalues(modelo)
  
  residuo <- residuals(modelo, type = "pearson") /
    sqrt(dispersao)
  
  influencia <- (h / ((1 - h) * 2)) * (residuo^2)
  
  diagnosticos_quase[[nome]] <- data.frame(
    Observacao = rownames(model.frame(modelo)),
    Aluguel = model.response(model.frame(modelo)),
    Media_ajustada = unname(fitted(modelo)),
    Preditor = unname(predict(modelo, type = "link")),
    Residuo = unname(residuo),
    Alavancagem = unname(h),
    Influencia_aula = unname(influencia)
  )
}

# Escala comum para comparação dos resíduos
faixa_residuos <- range(
  unlist(lapply(diagnosticos_quase, function(d) d$Residuo))
)
limite_residuos <- c(faixa_residuos[1] - 1, faixa_residuos[2] + 1)

# Painel comparativo: resíduos e preditor linear
png(
  file.path(pasta_quase, "00_comparacao_residuos.png"),
  width = 3600, height = 2700,
  res = 300, bg = "white"
)

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (nome in names(diagnosticos_quase)) {
  
  d <- diagnosticos_quase[[nome]]
  
  plot(
    d$Preditor, d$Residuo,
    main = titulos_quase[[nome]],
    xlab = "Preditor linear",
    ylab = "Resíduo de Pearson",
    ylim = limite_residuos,
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
}

dev.off()

# Painel comparativo: medida de influência
limite_influencia <- c(
  0,
  max(unlist(lapply(diagnosticos_quase, function(d) d$Influencia_aula))) * 1.05
)

png(
  file.path(pasta_quase, "00_comparacao_influencia.png"),
  width = 3600, height = 2700,
  res = 300, bg = "white"
)

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (nome in names(diagnosticos_quase)) {
  
  d <- diagnosticos_quase[[nome]]
  indice <- seq_len(nrow(d))
  
  plot(
    indice, d$Influencia_aula,
    main = titulos_quase[[nome]],
    xlab = "Índice",
    ylab = "Medida de influência",
    ylim = limite_influencia,
    type = "h", col = verde
  )
}

dev.off()

# Diagnósticos individuais
for (nome in names(diagnosticos_quase)) {
  
  d <- diagnosticos_quase[[nome]]
  indice <- seq_len(nrow(d))
  a <- min(d$Residuo)
  b <- max(d$Residuo)
  
  # Painel de resíduos e influência
  png(
    file.path(
      pasta_quase,
      paste0("01_diagnostico_", nome, ".png")
    ),
    width = 3600, height = 2700,
    res = 300, bg = "white"
  )
  
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  plot(
    d$Preditor, d$Residuo,
    main = "Resíduos e preditor linear",
    xlab = "Preditor linear",
    ylab = "Resíduo de Pearson",
    ylim = c(a - 1, b + 1),
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    indice, d$Residuo,
    main = "Resíduos por índice",
    xlab = "Índice",
    ylab = "Resíduo de Pearson",
    ylim = c(a - 1, b + 1),
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    indice, d$Alavancagem,
    main = "Alavancagem",
    xlab = "Índice",
    ylab = "Medida h",
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(
    h = 2 * modelos_quase[[nome]]$rank / nrow(d),
    col = azul_apoio, lty = 2, lwd = 1.5
  )
  
  plot(
    indice, d$Influencia_aula,
    main = "Influência (medida da aula)",
    xlab = "Índice",
    ylab = "Medida de influência",
    type = "h", col = verde
  )
  
  dev.off()
  
  # Resíduos e covariáveis quantitativas
  png(
    file.path(
      pasta_quase,
      paste0("02_residuos_numericas_", nome, ".png")
    ),
    width = 3600, height = 1800,
    res = 300, bg = "white"
  )
  
  par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  plot(
    dados_rent$area, d$Residuo,
    main = "Resíduos e área",
    xlab = expression("Área útil (" * m^2 * ")"),
    ylab = "Resíduo de Pearson",
    ylim = c(a - 1, b + 1),
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  plot(
    dados_rent$yearc, d$Residuo,
    main = "Resíduos e ano de construção",
    xlab = "Ano de construção",
    ylab = "Resíduo de Pearson",
    ylim = c(a - 1, b + 1),
    pch = 16, cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  abline(h = 0, col = cinza, lwd = 1.8)
  abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  
  dev.off()
  
  # Boxplots dos resíduos por categoria
  png(
    file.path(
      pasta_quase,
      paste0("03_residuos_categorias_", nome, ".png")
    ),
    width = 3600, height = 2700,
    res = 300, bg = "white"
  )
  
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  for (variavel in c("location", "bath", "kitchen", "cheating")) {
    boxplot(
      d$Residuo ~ dados_rent[[variavel]],
      main = switch(
        variavel,
        location = "Resíduos por localização",
        bath = "Resíduos por banheiro",
        kitchen = "Resíduos por cozinha",
        cheating = "Resíduos por aquecimento"
      ),
      xlab = "",
      ylab = "Resíduo de Pearson",
      outline = FALSE,
      col = verde_caixa,
      border = "gray15"
    )
    abline(h = 0, col = cinza, lty = 2, lwd = 1.5)
  }
  
  dev.off()
  
  # Registros com maior medida de influência
  cat("\nModelo:", titulos_quase[[nome]], "\n")
  
  ordem <- order(d$Influencia_aula, decreasing = TRUE)
  
  print(
    head(d[ordem, ], 10),
    digits = 5,
    row.names = FALSE
  )
}


### 7.3 INTERPRETAÇÃO DOS RESULTADOS

tabelas_quase <- lapply(modelos_quase, function(modelo) {
  res <- coef(summary(modelo))
  critico <- qt(0.975, df = df.residual(modelo))
  ic_inf <- res[, 1] - critico * res[, 2]
  ic_sup <- res[, 1] + critico * res[, 2]
  data.frame(
    Termo = rownames(res),
    Estimativa = res[, 1],
    Erro_padrao = res[, 2],
    Razao_media = exp(res[, 1]),
    IC95_razao_inf = exp(ic_inf),
    IC95_razao_sup = exp(ic_sup),
    Variacao_pct = (exp(res[, 1]) - 1) * 100,
    Valor_p = res[, 4],
    row.names = NULL
  )
})

for (nome in names(tabelas_quase)) {
  cat("\nTabela de efeitos - Modelo:", titulos_quase[[nome]], "\n")
  print(tabelas_quase[[nome]], digits = 5, row.names = FALSE)
}


### 8. OUTRAS DISTRIBUIÇÕES NO GAMLSS

library(gamlss)
library(gamlss.dist)

# Pasta dos gráficos
pasta_gamlss <- file.path(
  pasta_base, "graficos", "outras_distribuicoes"
)

dir.create(
  pasta_gamlss,
  recursive = TRUE,
  showWarnings = FALSE
)

verde <- "#006633"
verde_caixa <- "#4D9973"
azul_apoio <- "#003366"
cinza <- "gray40"


### 8.1 AJUSTE DOS MODELOS

# Modelo BCCG
modelo_bccg <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ area + yearc + location + cheating,
  nu.formula = ~ 1,
  family = BCCG(
    mu.link = "log",
    sigma.link = "log",
    nu.link = "identity"
  ),
  data = dados_rent,
  method = RS(),
  control = gamlss.control(n.cyc = 200)
)

# Modelo BCPE
modelo_bcpe <- gamlss(
  rent ~ area + yearc + location + bath + kitchen + cheating,
  sigma.formula = ~ area + yearc + location + cheating,
  nu.formula = ~ 1,
  tau.formula = ~ 1,
  family = BCPE(
    mu.link = "log",
    sigma.link = "log",
    nu.link = "identity",
    tau.link = "log"
  ),
  data = dados_rent,
  method = RS(),
  control = gamlss.control(n.cyc = 200)
)

# Resumo dos ajustes
summary(modelo_bccg)
summary(modelo_bcpe)


### 8.2 COMPARAÇÃO DOS AJUSTES

# Referência da seção 6
modelos_gamlss <- list(
  Gama = gama_precisao_sel,
  BCCG = modelo_bccg,
  BCPE = modelo_bcpe
)

titulos_gamlss <- c(
  Gama = "Gama (precisão variável)",
  BCCG = "BCCG",
  BCPE = "BCPE"
)

# Convergência e AIC
comparacao_gamlss <- data.frame(
  Modelo = names(modelos_gamlss),
  Observacoes = sapply(modelos_gamlss, function(m) m$N),
  Convergiu = sapply(modelos_gamlss, function(m) m$converged),
  Parametros = sapply(modelos_gamlss, function(m) m$df.fit),
  Deviance = sapply(modelos_gamlss, function(m) m$G.deviance),
  AIC = sapply(modelos_gamlss, AIC),
  row.names = NULL
)

print(comparacao_gamlss, digits = 6, row.names = FALSE)

if (!all(comparacao_gamlss$Convergiu)) {
  stop("Há modelos sem convergência. Confira os ajustes antes de comparar.")
}

# Resíduos quantílicos
residuos_gamlss <- lapply(modelos_gamlss, residuals)

resumo_residuos_gamlss <- data.frame(
  Modelo = names(modelos_gamlss),
  Media = sapply(residuos_gamlss, mean),
  Variancia = sapply(residuos_gamlss, var),
  Minimo = sapply(residuos_gamlss, min),
  Maximo = sapply(residuos_gamlss, max),
  Modulo_maior_3 = sapply(
    residuos_gamlss, function(r) sum(abs(r) > 3)
  ),
  row.names = NULL
)

print(resumo_residuos_gamlss, digits = 4, row.names = FALSE)


### 8.3 DIAGNÓSTICO DOS MODELOS

# Limite comum dos worm plots
limite_wp <- 1.15 * max(sapply(
  residuos_gamlss,
  function(r) {
    max(
      abs(sort(r) - qnorm(ppoints(length(r)))),
      12 / sqrt(length(r))
    )
  }
))

# Painel comparativo de worm plots
png(
  file.path(pasta_gamlss, "00_wormplots_comparacao.png"),
  width = 4500, height = 1650, res = 300,
  bg = "white"
)

par(mfrow = c(1, 3), pty = "s", mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (nome in names(modelos_gamlss)) {
  wp(
    modelos_gamlss[[nome]],
    ylim.all = limite_wp,
    pch = 16,
    cex = 0.55,
    col = verde,
    main = titulos_gamlss[[nome]]
  )
}

dev.off()

# Comparação dos gráficos quantil-quantil
limite_residuos <- range(unlist(residuos_gamlss))

png(
  file.path(pasta_gamlss, "00_qqplot_comparacao.png"),
  width = 4500, height = 1650, res = 300,
  bg = "white"
)

par(mfrow = c(1, 3), pty = "s", mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (nome in names(modelos_gamlss)) {
  
  r <- residuos_gamlss[[nome]]
  
  qqnorm(
    r,
    main = titulos_gamlss[[nome]],
    xlab = "Quantis teóricos da N(0,1)",
    ylab = "Resíduo quantílico",
    ylim = limite_residuos,
    pch = 16,
    cex = 0.55,
    col = adjustcolor(verde, alpha.f = 0.65)
  )
  grid(col = "gray88", lty = "dotted")
  abline(a = 0, b = 1, col = azul_apoio, lwd = 2)
}

dev.off()

# Painel comparativo de bucket plots
png(
  file.path(pasta_gamlss, "00_bucketplots_comparacao.png"),
  width = 4500, height = 1650, res = 300,
  bg = "white"
)

par(mfrow = c(1, 3), pty = "s", mar = c(4.5, 4.5, 3, 1.5), las = 1)

for (nome in names(modelos_gamlss)) {
  bp(
    modelos_gamlss[[nome]],
    main = titulos_gamlss[[nome]]
  )
}

dev.off()

# Painéis individuais de diagnóstico
for (nome in names(modelos_gamlss)) {
  
  png(
    file.path(pasta_gamlss, paste0("01_diagnostico_", nome, ".png")),
    width = 3600, height = 2700, res = 300,
    bg = "white"
  )
  
  plot(
    modelos_gamlss[[nome]],
    parameters = par(
      mfrow = c(2, 2),
      mar = c(4.5, 4.5, 3, 1.5),
      las = 1,
      pch = 16,
      cex = 0.55,
      col = adjustcolor(verde, alpha.f = 0.65)
    )
  )
  
  dev.off()
}

# Worm plots individuais
for (nome in names(modelos_gamlss)) {
  
  png(
    file.path(pasta_gamlss, paste0("02_wormplot_", nome, ".png")),
    width = 2400, height = 2400, res = 300,
    bg = "white"
  )
  
  par(pty = "s", mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  wp(
    modelos_gamlss[[nome]],
    ylim.all = limite_wp,
    pch = 16,
    cex = 0.6,
    col = verde,
    main = paste("Worm plot -", titulos_gamlss[[nome]])
  )
  
  dev.off()
}

# Bucket plots individuais
for (nome in names(modelos_gamlss)) {
  
  png(
    file.path(pasta_gamlss, paste0("03_bucketplot_", nome, ".png")),
    width = 2400, height = 2400, res = 300,
    bg = "white"
  )
  
  par(pty = "s", mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  bp(
    modelos_gamlss[[nome]],
    main = paste("Bucket plot -", titulos_gamlss[[nome]])
  )
  
  dev.off()
}

# Resíduos por covariável numérica
numericas <- c("area", "yearc")
rotulos_numericas <- list(
  expression("Área útil (" * m^2 * ")"),
  "Ano de construção"
)
titulos_numericas <- c(
  "Resíduos e área",
  "Resíduos e ano de construção"
)

for (nome in names(modelos_gamlss)) {
  
  r <- residuos_gamlss[[nome]]
  
  png(
    file.path(pasta_gamlss, paste0("04_residuos_numericas_", nome, ".png")),
    width = 3600, height = 1800, res = 300,
    bg = "white"
  )
  
  par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  for (j in seq_along(numericas)) {
    
    plot(
      dados_rent[[numericas[j]]], r,
      main = titulos_numericas[j],
      xlab = rotulos_numericas[[j]],
      ylab = "Resíduo quantílico",
      ylim = limite_residuos,
      pch = 16,
      cex = 0.55,
      col = adjustcolor(verde, alpha.f = 0.65)
    )
    
    abline(h = 0, col = cinza, lwd = 1.8)
    abline(h = c(-2, 2), col = azul_apoio, lty = 2)
  }
  
  dev.off()
}

# Boxplots dos resíduos por categoria
categoricas <- c("location", "bath", "kitchen", "cheating")
titulos_categoricas <- c(
  "Resíduos por localização",
  "Resíduos por banheiro",
  "Resíduos por cozinha",
  "Resíduos por aquecimento"
)

for (nome in names(modelos_gamlss)) {
  
  r <- residuos_gamlss[[nome]]
  
  png(
    file.path(pasta_gamlss, paste0("05_residuos_categorias_", nome, ".png")),
    width = 3600, height = 2700, res = 300,
    bg = "white"
  )
  
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5), las = 1)
  
  for (j in seq_along(categoricas)) {
    
    boxplot(
      r ~ dados_rent[[categoricas[j]]],
      main = titulos_categoricas[j],
      xlab = "",
      ylab = "Resíduo quantílico",
      outline = FALSE,
      col = verde_caixa,
      border = "gray15"
    )
    
    abline(h = 0, col = cinza, lty = 2, lwd = 1.5)
  }
  
  dev.off()
}


### 8.4 OBSERVAÇÕES COM RESÍDUOS EXTREMOS

# Dez maiores resíduos em módulo
for (nome in names(modelos_gamlss)) {
  
  r <- residuos_gamlss[[nome]]
  ordem <- head(order(abs(r), decreasing = TRUE), 10)
  
  cat("\nModelo:", nome, "\n")
  
  print(
    data.frame(
      Observacao = rownames(dados_rent)[ordem],
      Aluguel = dados_rent$rent[ordem],
      Residuo = round(r[ordem], 4)
    ),
    row.names = FALSE
  )
}



### 9. COMPARAÇÃO FINAL E INTERPRETAÇÃO

library(gamlss)

# Pasta dos gráficos
pasta_final <- file.path(
  pasta_base, "graficos", "comparacao_final"
)

dir.create(
  pasta_final,
  recursive = TRUE,
  showWarnings = FALSE
)

verde <- "#006633"
verde_caixa <- "#4D9973"
azul_apoio <- "#003366"
cinza <- "gray40"


### 9.1 COMPARAÇÃO FINAL

# Modelos com verossimilhança completa
modelos_finais <- list(
  Normal_identidade = normal_selecionado,
  Normal_log = normal_log_sel,
  Gama_constante = gama_sel,
  Inversa_gaussiana = inversa_sel,
  Gama_variavel = gama_precisao_sel,
  BCCG = modelo_bccg,
  BCPE = modelo_bcpe
)

# Número de observações
observacoes_finais <- sapply(
  modelos_finais,
  function(m) {
    if (inherits(m, "gamlss")) m$N else nobs(m)
  }
)

stopifnot(length(unique(observacoes_finais)) == 1)

# Comparação pelo AIC
comparacao_final <- data.frame(
  Modelo = names(modelos_finais),
  Observacoes = unname(observacoes_finais),
  Parametros = sapply(
    modelos_finais,
    function(m) if (inherits(m, "gamlss")) m$df.fit else m$rank
  ),
  AIC = sapply(modelos_finais, AIC),
  row.names = NULL
)

comparacao_final <- comparacao_final[
  order(comparacao_final$AIC),
]

comparacao_final$Delta_AIC <- round(
  comparacao_final$AIC - min(comparacao_final$AIC), 2
)

comparacao_final$AIC <- round(comparacao_final$AIC, 2)

print(comparacao_final, row.names = FALSE)

# Gráfico comparativo do AIC
ordem_plot <- order(comparacao_final$AIC, decreasing = TRUE)
dados_aic <- comparacao_final[ordem_plot, ]

rotulos_modelos <- c(
  Normal_identidade = "Normal (identidade)",
  Normal_log = "Normal (log)",
  Gama_constante = "Gama (precisão constante)",
  Inversa_gaussiana = "Normal Inversa (log)",
  Gama_variavel = "Gama (precisão variável)",
  BCCG = "BCCG (selecionado)",
  BCPE = "BCPE"
)

cores_aic <- ifelse(
  dados_aic$Modelo == "BCCG",
  verde,
  verde_caixa
)

png(
  file.path(pasta_final, "01_comparacao_aic.png"),
  width = 3200, height = 2000,
  res = 300, bg = "white"
)

par(mar = c(4.5, 11.5, 3, 4.5), las = 1)

faixa_aic <- range(dados_aic$AIC)
limite_x_aic <- c(
  faixa_aic[1] - 0.15 * diff(faixa_aic),
  faixa_aic[2] + 0.18 * diff(faixa_aic)
)

barras <- barplot(
  dados_aic$AIC,
  names.arg = rotulos_modelos[dados_aic$Modelo],
  horiz = TRUE,
  xlim = limite_x_aic,
  xpd = FALSE,
  col = cores_aic,
  border = verde,
  xlab = "Critério de Informação de Akaike (AIC)",
  main = "Comparação do AIC entre os modelos candidatos"
)

grid(nx = NULL, ny = NA, col = "gray88", lty = "dotted")

text(
  x = dados_aic$AIC,
  y = barras,
  labels = format(dados_aic$AIC, big.mark = ".", decimal.mark = ","),
  pos = 4,
  cex = 0.85,
  col = "gray15"
)

dev.off()


### 9.2 MODELO ESCOLHIDO

# BCCG com todas as observações
modelo_final_rent <- modelo_bccg

# Estrutura dos parâmetros
formula(modelo_final_rent, what = "mu")
formula(modelo_final_rent, what = "sigma")
formula(modelo_final_rent, what = "nu")

# Convergência e tamanho da amostra
data.frame(
  Observacoes = modelo_final_rent$N,
  Convergiu = modelo_final_rent$converged,
  Parametros = modelo_final_rent$df.fit,
  AIC = AIC(modelo_final_rent)
)

# Categorias de referência
lapply(
  dados_rent[c("location", "bath", "kitchen", "cheating")],
  levels
)

summary(modelo_final_rent)


### 9.3 COEFICIENTES E INTERVALOS DE CONFIANÇA

# Coeficientes dos submodelos
beta_mu <- coef(modelo_final_rent, what = "mu")
beta_sigma <- coef(modelo_final_rent, what = "sigma")
beta_nu <- coef(modelo_final_rent, what = "nu")

# Matriz de covariâncias
vcov_final <- vcov(modelo_final_rent)

# Ordem dos parâmetros: mu, sigma e nu
beta_final <- c(beta_mu, beta_sigma, beta_nu)
erro_final <- sqrt(diag(vcov_final))

stopifnot(length(beta_final) == length(erro_final))

# Intervalos aproximados de Wald
critico <- qnorm(0.975)

tabela_parametros <- data.frame(
  Parametro = rep(
    c("mu", "sigma", "nu"),
    c(length(beta_mu), length(beta_sigma), length(beta_nu))
  ),
  Termo = names(beta_final),
  Estimativa = unname(beta_final),
  Erro_padrao = unname(erro_final),
  IC95_inferior = unname(beta_final - critico * erro_final),
  IC95_superior = unname(beta_final + critico * erro_final),
  row.names = NULL
)

tabela_parametros[, 3:6] <- round(
  tabela_parametros[, 3:6], 6
)

print(tabela_parametros, row.names = FALSE)


### 9.4 INTERPRETAÇÃO DO PARÂMETRO DE LOCALIZAÇÃO

# Unidades das comparações
termos_mu <- c(
  "area",
  "yearc",
  "locationBoa",
  "locationExcelente",
  "bathPremium",
  "kitchenPremium",
  "cheatingPresente"
)

unidades_mu <- c(10, 10, 1, 1, 1, 1, 1)

comparacoes_mu <- c(
  "Aumento de 10 m² na área",
  "Construção 10 anos mais recente",
  "Localização boa versus média",
  "Localização excelente versus média",
  "Banheiro premium versus padrão",
  "Cozinha premium versus padrão",
  "Aquecimento presente versus ausente"
)

# Erros padrão de mu
erro_mu <- erro_final[seq_along(beta_mu)]
names(erro_mu) <- names(beta_mu)

# Variações percentuais em mu
estimativa_mu <- beta_mu[termos_mu] * unidades_mu
ep_mu <- erro_mu[termos_mu] * unidades_mu

efeitos_mu <- data.frame(
  Comparacao = comparacoes_mu,
  Variacao_percentual_mu = unname(
    100 * (exp(estimativa_mu) - 1)
  ),
  IC95_inferior = unname(
    100 * (exp(estimativa_mu - critico * ep_mu) - 1)
  ),
  IC95_superior = unname(
    100 * (exp(estimativa_mu + critico * ep_mu) - 1)
  )
)

efeitos_mu[, 2:4] <- round(efeitos_mu[, 2:4], 2)

print(efeitos_mu, row.names = FALSE)


### 9.5 INTERPRETAÇÃO DO PARÂMETRO DE ESCALA

# Unidades das comparações
termos_sigma <- c(
  "area",
  "yearc",
  "locationBoa",
  "locationExcelente",
  "cheatingPresente"
)

unidades_sigma <- c(10, 10, 1, 1, 1)

comparacoes_sigma <- c(
  "Aumento de 10 m² na área",
  "Construção 10 anos mais recente",
  "Localização boa versus média",
  "Localização excelente versus média",
  "Aquecimento presente versus ausente"
)

# Erros padrão de sigma
indices_sigma <- length(beta_mu) + seq_along(beta_sigma)
erro_sigma <- erro_final[indices_sigma]
names(erro_sigma) <- names(beta_sigma)

# Variações percentuais em sigma
estimativa_sigma <- beta_sigma[termos_sigma] * unidades_sigma
ep_sigma <- erro_sigma[termos_sigma] * unidades_sigma

efeitos_sigma <- data.frame(
  Comparacao = comparacoes_sigma,
  Variacao_percentual_sigma = unname(
    100 * (exp(estimativa_sigma) - 1)
  ),
  IC95_inferior = unname(
    100 * (exp(estimativa_sigma - critico * ep_sigma) - 1)
  ),
  IC95_superior = unname(
    100 * (exp(estimativa_sigma + critico * ep_sigma) - 1)
  )
)

efeitos_sigma[, 2:4] <- round(efeitos_sigma[, 2:4], 2)

print(efeitos_sigma, row.names = FALSE)

# Painel gráfico dos efeitos percentuais (IC 95%)
png(
  file.path(pasta_final, "02_efeitos_modelo_final.png"),
  width = 4200, height = 1900,
  res = 300, bg = "white"
)

par(mfrow = c(1, 2), mar = c(4.5, 13.5, 3, 1.5), las = 1)

# Submodelo de localização (mu)
idx_mu <- rev(seq_len(nrow(efeitos_mu)))
lim_mu <- range(c(0, efeitos_mu$IC95_inferior, efeitos_mu$IC95_superior))

plot(
  efeitos_mu$Variacao_percentual_mu[idx_mu],
  seq_along(idx_mu),
  xlim = c(lim_mu[1] - 3, lim_mu[2] + 5),
  ylim = c(0.5, length(idx_mu) + 0.5),
  yaxt = "n",
  pch = 16, cex = 1.1, col = verde,
  xlab = "Variação percentual em mu (%)",
  ylab = "",
  main = "Efeitos sobre a localização (mu)"
)
grid(nx = NULL, ny = NA, col = "gray88", lty = "dotted")
abline(v = 0, col = azul_apoio, lty = 2, lwd = 1.5)
segments(
  x0 = efeitos_mu$IC95_inferior[idx_mu],
  y0 = seq_along(idx_mu),
  x1 = efeitos_mu$IC95_superior[idx_mu],
  y1 = seq_along(idx_mu),
  col = verde, lwd = 2
)
axis(2, at = seq_along(idx_mu), labels = efeitos_mu$Comparacao[idx_mu], cex.axis = 0.85)

# Submodelo de escala (sigma)
idx_sig <- rev(seq_len(nrow(efeitos_sigma)))
lim_sig <- range(c(0, efeitos_sigma$IC95_inferior, efeitos_sigma$IC95_superior))

plot(
  efeitos_sigma$Variacao_percentual_sigma[idx_sig],
  seq_along(idx_sig),
  xlim = c(lim_sig[1] - 5, lim_sig[2] + 5),
  ylim = c(0.5, length(idx_sig) + 0.5),
  yaxt = "n",
  pch = 16, cex = 1.1, col = verde,
  xlab = "Variação percentual em sigma (%)",
  ylab = "",
  main = "Efeitos sobre a escala (sigma)"
)
grid(nx = NULL, ny = NA, col = "gray88", lty = "dotted")
abline(v = 0, col = azul_apoio, lty = 2, lwd = 1.5)
segments(
  x0 = efeitos_sigma$IC95_inferior[idx_sig],
  y0 = seq_along(idx_sig),
  x1 = efeitos_sigma$IC95_superior[idx_sig],
  y1 = seq_along(idx_sig),
  col = verde, lwd = 2
)
axis(2, at = seq_along(idx_sig), labels = efeitos_sigma$Comparacao[idx_sig], cex.axis = 0.85)

dev.off()
