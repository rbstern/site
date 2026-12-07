# Estimador de densidade por núcleo (KDE): comparação entre núcleos usuais.
#
# Duas perguntas:
#   1. O formato do núcleo muda muito a qualidade da estimativa?
#   2. E a janela (bandwidth)?

library(tidyverse)

set.seed(42)

# ---------------------------------------------------------------------
# 1. A densidade que queremos estimar: mistura de duas normais.
# ---------------------------------------------------------------------

densidade = function(x) {
  0.6 * dnorm(x, mean = 0, sd = 1) + 0.4 * dnorm(x, mean = 3, sd = 0.5)
}

gera_amostra = function(n) {
  primeira = rbinom(n, size = 1, prob = 0.6)
  ifelse(primeira == 1, rnorm(n, mean = 0, sd = 1), rnorm(n, mean = 3, sd = 0.5))
}

# Todas as densidades são avaliadas nesta grade de pontos.
grade = seq(-5, 8, length.out = 512)
f = densidade(grade)

nucleos = c("gaussian", "epanechnikov", "biweight", "triangular", "rectangular")

# Estimativa de f na grade, a partir de uma amostra, um núcleo e uma janela.
# Em density(), a janela é o desvio padrão do núcleo, e não a metade do seu
# suporte. Assim, uma mesma janela tem o mesmo significado para todos os
# núcleos, e a comparação abaixo é justa.
estima = function(amostra, nucleo, janela) {
  ajuste = density(amostra, kernel = nucleo, bw = janela,
                   from = min(grade), to = max(grade), n = length(grade))
  ajuste$y
}

# ---------------------------------------------------------------------
# 2. Uma amostra: as estimativas obtidas com cada núcleo.
# ---------------------------------------------------------------------

amostra = gera_amostra(200)

estimativas = NULL
for (nucleo in nucleos) {
  estimativas = rbind(
    estimativas,
    tibble(x = grade, f_chapeu = estima(amostra, nucleo, janela = 0.3),
           nucleo = nucleo)
  )
}

ggplot(estimativas, aes(x = x, y = f_chapeu, color = nucleo)) +
  geom_line() +
  geom_function(fun = densidade, color = "black", linetype = "dashed") +
  labs(x = "x", y = "densidade", color = "núcleo",
       title = "Estimativas com janela 0.3 (tracejado: densidade verdadeira)") +
  theme_bw()

# ---------------------------------------------------------------------
# 3. Medida de erro: erro quadrático integrado (ISE) de uma estimativa.
# ---------------------------------------------------------------------

ise = function(f_chapeu) sum((f_chapeu - f)^2) * (grade[2] - grade[1])

# ---------------------------------------------------------------------
# 4. MISE: o ISE médio, sobre várias amostras, para cada núcleo e janela.
# ---------------------------------------------------------------------

n = 200
n_amostras = 200
janelas = seq(0.05, 0.60, by = 0.01)

amostras = list()
for (ii in 1:n_amostras) {
  amostras[[ii]] = gera_amostra(n)
}

resultados = expand.grid(nucleo = nucleos, janela = janelas,
                         stringsAsFactors = FALSE)
resultados$mise = NA

for (linha in 1:nrow(resultados)) {
  erros = rep(NA, n_amostras)
  for (ii in 1:n_amostras) {
    erros[ii] = ise(estima(amostras[[ii]],
                           resultados$nucleo[linha],
                           resultados$janela[linha]))
  }
  resultados$mise[linha] = mean(erros)
}

ggplot(resultados, aes(x = janela, y = mise, color = nucleo)) +
  geom_line() +
  labs(x = "janela", y = "MISE", color = "núcleo",
       title = "As curvas quase se sobrepõem, mas cada uma é bem inclinada") +
  theme_bw()

# ---------------------------------------------------------------------
# 5. Comparação entre os núcleos, cada um com a sua melhor janela.
# ---------------------------------------------------------------------

melhores = resultados |>
  slice_min(mise, by = nucleo) |>
  mutate(eficiencia = min(mise) / mise) |>
  arrange(desc(eficiencia))

melhores

# O pior núcleo perde poucos por cento para o melhor. Já usar uma janela
# ruim com o melhor núcleo custa muito mais:
melhor_janela = melhores$janela[1]
melhor_nucleo = melhores$nucleo[1]

for (janela in c(melhor_janela / 2, melhor_janela, 2 * melhor_janela)) {
  erros = rep(NA, n_amostras)
  for (ii in 1:n_amostras) {
    erros[ii] = ise(estima(amostras[[ii]], melhor_nucleo, janela))
  }
  cat("janela", janela, "- MISE", mean(erros), "\n")
}

# ---------------------------------------------------------------------
# 6. O que a teoria prevê.
# ---------------------------------------------------------------------

# Para a janela ótima, o MISE é proporcional a
# C(K) = (R(K)^4 mu_2(K)^2)^(1/5), em que R(K) = int K(x)^2 dx e
# mu_2(K) = int x^2 K(x) dx. A eficiência de K é C(K_epanechnikov) / C(K).
K = list(
  gaussian = function(x) dnorm(x),
  epanechnikov = function(x) 0.75 * (1 - x^2) * (abs(x) <= 1),
  biweight = function(x) (15 / 16) * (1 - x^2)^2 * (abs(x) <= 1),
  triangular = function(x) (1 - abs(x)) * (abs(x) <= 1),
  rectangular = function(x) 0.5 * (abs(x) <= 1)
)

custo = rep(NA, length(nucleos))
names(custo) = nucleos
for (nucleo in nucleos) {
  r = integrate(function(x) K[[nucleo]](x)^2, -Inf, Inf)$value
  mu_2 = integrate(function(x) x^2 * K[[nucleo]](x), -Inf, Inf)$value
  custo[nucleo] = (r^4 * mu_2^2)^(1 / 5)
}

comparacao = tibble(
  nucleo = nucleos,
  eficiencia_teorica = min(custo) / custo
) |>
  left_join(melhores |> select(nucleo, eficiencia), by = "nucleo") |>
  arrange(desc(eficiencia_teorica))

comparacao
