library(tidyverse)
library(readxl)
library(ggplot2)
library(ggrepel)
library(broom)
library(dplyr)

# ============================================================
# IMPORTAR A BASE E REORGANIZAR AS VARIÁVEIS
# ============================================================

dadosoriginais <- read_excel(
  'C:/Users/gui19/Downloads/Trabalho guto/Socio Desenvolvimento/Pesquisa/Arquivos Finais/relatorioPesquisaalterado.csv.xlsx'
)

dados <- dadosoriginais

# Unir Assistência e Previdência em Proteção Social
dados <- dados %>%
  mutate(
    tema_protecao = case_when(
      tema_assist == 1 | tema_prev == 1 ~ 1,
      tema_assist == 0 & tema_prev == 0 ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  select(-tema_assist, -tema_prev)

# Identificar as cinco variáveis temáticas
variaveis_tema <- c(
  "tema_form",
  "tema_credito",
  "tema_cuidado",
  "tema_protecao",
  "tema_mulher"
)

# Dicionário de nomes
nomes_temas <- c(
  tema_form = "Formalização",
  tema_credito = "Crédito",
  tema_cuidado = "Cuidado",
  tema_protecao = "Proteção social",
  tema_mulher = "Mulheres"
)


# ============================================================
# 1. FREQUÊNCIA DOS TEMAS
# ============================================================

tabela_temas <- dados %>%
  summarise(
    across(
      all_of(variaveis_tema),
      ~ sum(.x == 1, na.rm = TRUE)
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variavel",
    values_to = "frequencia"
  ) %>%
  mutate(
    porcentagem = frequencia / nrow(dados) * 100,
    tema = recode(variavel, !!!nomes_temas),
    porcentagem = paste0(
      format(round(porcentagem, 1), decimal.mark = ","),
      "%"
    ),
    frequencia = as.character(frequencia)
  ) %>%
  select(tema, frequencia, porcentagem)

print(tabela_temas)

# Gráfico
grafico_temas <- ggplot(
  tabela_temas,
  aes(y = factor(tema, levels = rev(tema)))
) +
  geom_text(
    aes(x = 1, label = tema),
    hjust = 0,
    size = 5
  ) +
  geom_text(
    aes(x = 5, label = frequencia),
    size = 5
  ) +
  geom_text(
    aes(x = 7, label = porcentagem),
    size = 5
  ) +
  annotate(
    "text", x = 1, y = 5.7,
    label = "TEMA", hjust = 0,
    fontface = "bold", size = 5
  ) +
  annotate(
    "text", x = 5, y = 5.7,
    label = "N", fontface = "bold", size = 5
  ) +
  annotate(
    "text", x = 7, y = 5.7,
    label = "%", fontface = "bold", size = 5
  ) +
  coord_cartesian(
    xlim = c(1, 7.5),
    ylim = c(0.5, 6)
  ) +
  labs(
    title = "Distribuição temática das proposições",
    subtitle = paste("Total de proposições:", nrow(dados))
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      size = 16, face = "bold", hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 11, hjust = 0.5
    ),
    plot.margin = margin(20, 30, 20, 30)
  )

print(grafico_temas)

ggsave(
  "distribuicao_tematicas.png",
  grafico_temas,
  width = 9,
  height = 5,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 2. QUANTIDADE DE TEMAS POR PROPOSIÇÃO
# ============================================================

dados_com_temas <- dados %>%
  mutate(
    n_temas = rowSums(
      across(all_of(variaveis_tema)),
      na.rm = TRUE
    )
  )

distribuicao_combinacoes <- dados_com_temas %>%
  count(n_temas) %>%
  complete(
    n_temas = 0:5,
    fill = list(n = 0)
  ) %>%
  mutate(
    porcentagem = n / sum(n) * 100
  )

print(distribuicao_combinacoes)

# Gráfico
grafico_combinacoes <- ggplot(
  distribuicao_combinacoes,
  aes(y = factor(n_temas, levels = rev(sort(n_temas))))
) +
  geom_text(
    aes(x = 1, label = paste(n_temas, "tema(s)")),
    hjust = 0,
    size = 5
  ) +
  geom_text(
    aes(x = 5, label = n),
    size = 5
  ) +
  geom_text(
    aes(x = 7, label = sprintf("%.1f%%", porcentagem)),
    size = 5
  ) +
  annotate(
    "text", x = 1, y = 7,
    label = "NÚMERO DE TEMAS", hjust = 0,
    fontface = "bold", size = 5
  ) +
  annotate(
    "text", x = 5, y = 7,
    label = "N", fontface = "bold", size = 5
  ) +
  annotate(
    "text", x = 7, y = 7,
    label = "%", fontface = "bold", size = 5
  ) +
  coord_cartesian(
    xlim = c(1, 7.5),
    ylim = c(0.5, 7.3)
  ) +
  labs(
    title = "Distribuição das proposições por número de temas",
    subtitle = paste("Total de proposições:", nrow(dados))
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      size = 16, face = "bold", hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 11, hjust = 0.5
    ),
    plot.margin = margin(20, 30, 20, 30)
  )

print(grafico_combinacoes)

ggsave(
  "distribuicao_combinacoes.png",
  grafico_combinacoes,
  width = 9,
  height = 5,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 3. DISTRIBUIÇÃO DO NÚMERO DE TEMAS POR TEMÁTICA
# ============================================================

distribuicao_por_tema <- dados_com_temas %>%
  pivot_longer(
    cols = all_of(variaveis_tema),
    names_to = "tema",
    values_to = "presente"
  ) %>%
  filter(presente == 1) %>%
  count(tema, n_temas, name = "frequencia") %>%
  group_by(tema) %>%
  complete(
    n_temas = 1:5,
    fill = list(frequencia = 0)
  ) %>%
  mutate(
    total_tema = sum(frequencia),
    probabilidade = frequencia / total_tema,
    porcentagem = probabilidade * 100
  ) %>%
  ungroup()

# Tabela
tabela_probabilidades <- distribuicao_por_tema %>%
  mutate(
    tema = recode(tema, !!!nomes_temas),
    porcentagem = round(porcentagem, 1)
  ) %>%
  select(tema, n_temas, porcentagem) %>%
  pivot_wider(
    names_from = n_temas,
    values_from = porcentagem,
    names_glue = "{n_temas}_temas"
  ) %>%
  arrange(tema)

print(tabela_probabilidades)

# Preparar dados para o gráfico
dados_grafico_prob <- distribuicao_por_tema %>%
  mutate(
    tema = recode(tema, !!!nomes_temas),
    tema = factor(tema, levels = rev(nomes_temas))
  )

# Gráfico
grafico_probabilidades <- ggplot(
  dados_grafico_prob,
  aes(
    y = tema,
    x = factor(n_temas),
    label = sprintf("%.1f%%", porcentagem)
  )
) +
  geom_text(size = 4.5) +
  geom_text(
    data = dados_grafico_prob %>%
      distinct(tema),
    aes(y = tema, x = 0, label = tema),
    inherit.aes = FALSE,
    hjust = 0,
    size = 4.5
  ) +
  annotate(
    "text", x = 0, y = 5.7,
    label = "TEMA", hjust = 0,
    fontface = "bold", size = 4.5
  ) +
  annotate(
    "text", x = 1, y = 5.7,
    label = "1 TEMA", fontface = "bold", size = 4
  ) +
  annotate(
    "text", x = 2, y = 5.7,
    label = "2 TEMAS", fontface = "bold", size = 4
  ) +
  annotate(
    "text", x = 3, y = 5.7,
    label = "3 TEMAS", fontface = "bold", size = 4
  ) +
  annotate(
    "text", x = 4, y = 5.7,
    label = "4 TEMAS", fontface = "bold", size = 4
  ) +
  annotate(
    "text", x = 5, y = 5.7,
    label = "5 TEMAS", fontface = "bold", size = 4
  ) +
  scale_x_discrete(
    limits = as.character(1:5),
    position = "bottom"
  ) +
  coord_cartesian(
    xlim = c(-0.5, 5.5),
    ylim = c(0.5, 6)
  ) +
  labs(
    title = "Distribuição do número de temas por temática",
    subtitle = "Porcentagem de proposições de cada temática segundo o número total de temas"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      size = 16, face = "bold", hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 10, hjust = 0.5
    ),
    plot.margin = margin(20, 30, 20, 30)
  )

print(grafico_probabilidades)

ggsave(
  "distribuicao_por_tema.png",
  grafico_probabilidades,
  width = 11,
  height = 5,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 4. COMPOSIÇÃO TEMÁTICA DOS GRUPOS
# ============================================================

distribuicao_grupos <- dados_com_temas %>%
  pivot_longer(
    cols = all_of(variaveis_tema),
    names_to = "tema",
    values_to = "presente"
  ) %>%
  filter(presente == 1) %>%
  count(n_temas, tema, name = "frequencia") %>%
  group_by(n_temas) %>%
  mutate(
    total_grupo = sum(
      dados_com_temas$n_temas == first(n_temas)
    ),
    porcentagem = frequencia / total_grupo * 100
  ) %>%
  ungroup() %>%
  mutate(
    tema = recode(tema, !!!nomes_temas),
    porcentagem = round(porcentagem, 1)
  )

# Tabela
tabela_composicao <- distribuicao_grupos %>%
  select(n_temas, tema, porcentagem) %>%
  pivot_wider(
    names_from = n_temas,
    values_from = porcentagem,
    values_fill = 0,
    names_glue = "{n_temas}_temas"
  )

print(tabela_composicao)

# Gráfico
dados_grafico_composicao <- distribuicao_grupos %>%
  mutate(
    tema = factor(tema, levels = rev(nomes_temas))
  )

grafico_composicao <- ggplot(
  dados_grafico_composicao,
  aes(
    y = tema,
    x = factor(n_temas),
    label = sprintf("%.1f%%", porcentagem)
  )
) +
  geom_text(size = 4.5) +
  geom_text(
    data = dados_grafico_composicao %>%
      distinct(tema),
    aes(y = tema, x = 0, label = tema),
    inherit.aes = FALSE,
    hjust = 0,
    size = 4.5
  ) +
  annotate(
    "text", x = 0, y = 5.7,
    label = "TEMA", hjust = 0,
    fontface = "bold", size = 4.5
  ) +
  annotate(
    "text", x = 1, y = 5.7,
    label = "1 TEMA", fontface = "bold", size = 4
  ) +
  annotate(
    "text", x = 2, y = 5.7,
    label = "2 TEMAS", fontface = "bold", size = 4
  ) +
  annotate(
    "text", x = 3, y = 5.7,
    label = "3 TEMAS", fontface = "bold", size = 4
  ) +
  annotate(
    "text", x = 4, y = 5.7,
    label = "4 TEMAS", fontface = "bold", size = 4
  ) +
  annotate(
    "text", x = 5, y = 5.7,
    label = "5 TEMAS", fontface = "bold", size = 4
  ) +
  scale_x_discrete(
    limits = as.character(1:5),
    position = "bottom"
  ) +
  coord_cartesian(
    xlim = c(-0.5, 5.5),
    ylim = c(0.5, 6)
  ) +
  labs(
    title = "Composição temática dos grupos de proposições",
    subtitle = "Porcentagem de proposições de cada grupo que contempla cada temática"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      size = 16, face = "bold", hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 10, hjust = 0.5
    ),
    plot.margin = margin(20, 30, 20, 30)
  )

print(grafico_composicao)

ggsave(
  "composicao_grupos.png",
  grafico_composicao,
  width = 11,
  height = 5,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 5. COMBINAÇÕES TEMÁTICAS MAIS FREQUENTES
# ============================================================

agrupamentos <- dados %>%
  mutate(
    combinacao = purrr::pmap_chr(
      select(., all_of(variaveis_tema)),
      function(...) {
        valores <- c(...)
        
        temas_presentes <- variaveis_tema[
          !is.na(valores) & valores == 1
        ]
        
        if (length(temas_presentes) == 0) {
          "Sem classificação temática"
        } else {
          paste(
            nomes_temas[temas_presentes],
            collapse = " + "
          )
        }
      }
    )
  )

frequencia_agrupamentos <- agrupamentos %>%
  count(combinacao, name = "frequencia", sort = TRUE) %>%
  mutate(
    porcentagem = round(
      frequencia / nrow(dados) * 100,
      1
    )
  )

print(frequencia_agrupamentos, n = Inf)

# Gráfico
grafico_agrupamentos <- ggplot(
  frequencia_agrupamentos,
  aes(y = factor(combinacao, levels = rev(combinacao)))
) +
  geom_text(
    aes(x = 1, label = combinacao),
    hjust = 0,
    size = 4.2
  ) +
  geom_text(
    aes(x = 8, label = frequencia),
    size = 4.2
  ) +
  geom_text(
    aes(x = 10, label = sprintf("%.1f%%", porcentagem)),
    size = 4.2
  ) +
  annotate(
    "text", x = 1,
    y = nrow(frequencia_agrupamentos) + 1,
    label = "COMBINAÇÃO TEMÁTICA",
    hjust = 0, fontface = "bold", size = 4.2
  ) +
  annotate(
    "text", x = 8,
    y = nrow(frequencia_agrupamentos) + 1,
    label = "N", fontface = "bold", size = 4.2
  ) +
  annotate(
    "text", x = 10,
    y = nrow(frequencia_agrupamentos) + 1,
    label = "%", fontface = "bold", size = 4.2
  ) +
  coord_cartesian(
    xlim = c(1, 10.5),
    ylim = c(
      0.5,
      nrow(frequencia_agrupamentos) + 1.3
    )
  ) +
  labs(
    title = "Frequência das combinações temáticas",
    subtitle = paste("Total de proposições:", nrow(dados))
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      size = 16, face = "bold", hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 11, hjust = 0.5
    ),
    plot.margin = margin(20, 30, 20, 30)
  )

print(grafico_agrupamentos)

ggsave(
  "frequencia_agrupamentos.png",
  grafico_agrupamentos,
  width = 13,
  height = max(5, nrow(frequencia_agrupamentos) * 0.55),
  dpi = 300,
  bg = "white"
)


# ============================================================
# 6. MATRIZ PHI
# ============================================================

# Ajuste anterior: todo caso de cuidado também será
# considerado positivo em mulheres.
dados_phi <- dados %>%
  mutate(
    tema_mulher = if_else(
      tema_cuidado == 1,
      1,
      tema_mulher
    )
  )

matriz_phi <- cor(
  dados_phi %>% select(all_of(variaveis_tema)),
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Visualizar os valores
round(matriz_phi, 2)

# Transformar em formato longo
matriz_long <- as.data.frame(as.table(matriz_phi)) %>%
  rename(
    tema_1 = Var1,
    tema_2 = Var2,
    correlacao = Freq
  ) %>%
  mutate(
    tema_1 = recode(as.character(tema_1), !!!nomes_temas),
    tema_2 = recode(as.character(tema_2), !!!nomes_temas)
  )

# Mapa de calor
grafico_phi <- ggplot(
  matriz_long,
  aes(x = tema_1, y = tema_2, fill = correlacao)
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = round(correlacao, 2)),
    size = 4
  ) +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Associação entre os temas das proposições",
    subtitle = "Coeficiente Phi — classificação ajustada",
    x = NULL,
    y = NULL,
    fill = "Phi"
  ) +
  coord_equal() +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45, hjust = 1
    ),
    panel.grid = element_blank()
  )

print(grafico_phi)

ggsave(
  "matriz_phi.png",
  grafico_phi,
  width = 8,
  height = 7,
  dpi = 300
)


# ============================================================
# 7. TESTE EXATO DE FISHER
# ============================================================

# Todas as combinações possíveis entre os cinco temas
pares <- combn(
  variaveis_tema,
  2,
  simplify = FALSE
)

resultados_fisher <- purrr::map_dfr(
  pares,
  function(par) {
    
    v1 <- par[1]
    v2 <- par[2]
    
    tab <- table(
      factor(dados[[v1]], levels = 0:1),
      factor(dados[[v2]], levels = 0:1)
    )
    
    teste <- fisher.test(tab)
    
    tibble(
      tema_1 = nomes_temas[v1],
      tema_2 = nomes_temas[v2],
      odds_ratio = unname(teste$estimate),
      valor_p = teste$p.value
    )
  }
) %>%
  mutate(
    valor_p_ajustado = p.adjust(
      valor_p,
      method = "BH"
    )
  ) %>%
  arrange(valor_p_ajustado)

print(resultados_fisher, n = Inf)

# Gráfico
resultados_fisher_grafico <- resultados_fisher %>%
  mutate(
    comparacao = paste(tema_1, "×", tema_2),
    comparacao = factor(
      comparacao,
      levels = rev(comparacao)
    )
  )

grafico_fisher <- ggplot(
  resultados_fisher_grafico
) +
  geom_text(
    aes(
      y = comparacao,
      x = 1,
      label = comparacao
    ),
    hjust = 0,
    size = 3.8
  ) +
  geom_text(
    aes(
      y = comparacao,
      x = 8,
      label = sprintf("%.3f", odds_ratio)
    ),
    size = 3.8
  ) +
  geom_text(
    aes(
      y = comparacao,
      x = 10,
      label = sprintf("%.4f", valor_p)
    ),
    size = 3.8
  ) +
  geom_text(
    aes(
      y = comparacao,
      x = 12,
      label = sprintf("%.4f", valor_p_ajustado)
    ),
    size = 3.8
  ) +
  annotate(
    "text", x = 1, y = 11,
    label = "COMPARAÇÃO TEMÁTICA",
    hjust = 0, fontface = "bold", size = 3.8
  ) +
  annotate(
    "text", x = 8, y = 11,
    label = "ODDS RATIO",
    fontface = "bold", size = 3.8
  ) +
  annotate(
    "text", x = 10, y = 11,
    label = "P-VALOR",
    fontface = "bold", size = 3.8
  ) +
  annotate(
    "text", x = 12, y = 11,
    label = "P-AJUSTADO",
    fontface = "bold", size = 3.8
  ) +
  coord_cartesian(
    xlim = c(1, 13),
    ylim = c(0.5, 11.3)
  ) +
  labs(
    title = "Associação entre as temáticas das proposições",
    subtitle = "Teste exato de Fisher e correção de Benjamini-Hochberg"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      size = 16, face = "bold", hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 10, hjust = 0.5
    ),
    plot.margin = margin(20, 30, 20, 30)
  )

print(grafico_fisher)

ggsave(
  "resultados_fisher.png",
  grafico_fisher,
  width = 14,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ============================================================
# # MATRIZ PHI DA PROTECAO SOCIAL
# ============================================================L
variaveis_comparacao <- c(
  "tema_credito",
  "tema_cuidado",
  "tema_mulher"
)

nomes_comparacao <- c(
  tema_credito = "Crédito",
  tema_cuidado = "Cuidado",
  tema_mulher = "Mulheres"
)

# Função para calcular Phi dentro de cada grupo de formalização
calcular_phi_form <- function(base, grupo) {
  
  base_grupo <- base %>%
    filter(tema_form == grupo) %>%
    select(tema_protecao, all_of(variaveis_comparacao))
  
  map_dfr(variaveis_comparacao, function(variavel) {
    
    dados_par <- base_grupo %>%
      select(tema_protecao, all_of(variavel)) %>%
      drop_na()
    
    phi <- cor(
      dados_par$tema_protecao,
      dados_par[[variavel]],
      method = "pearson"
    )
    
    tibble(
      tema = nomes_comparacao[variavel],
      phi = phi,
      n = nrow(dados_par),
      formalizacao = if_else(
        grupo == 1,
        "Formalização = 1",
        "Formalização = 0"
      )
    )
  })
}

# Calcular para os dois grupos
phi_form_1 <- calcular_phi_form(dados, 1)
phi_form_0 <- calcular_phi_form(dados, 0)

# Unir resultados
tabela_phi_form <- bind_rows(
  phi_form_1,
  phi_form_0
) %>%
  mutate(phi = round(phi, 3))

# Visualizar tabela
print(tabela_phi_form)

# GRÁFICO
grafico_phi_form <- ggplot(
  tabela_phi_form,
  aes(
    x = tema,
    y = formalizacao,
    fill = phi
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = sprintf("%.3f", phi)),
    size = 4
  ) +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Correlação Phi entre proteção social e outros temas",
    subtitle = "Comparação por presença de formalização",
    x = NULL,
    y = NULL,
    fill = "Phi"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.text = element_text(size = 11)
  )

print(grafico_phi_form)

# Salvar PNG
ggsave(
  "correlacao_phi_protecao_por_formalizacao.png",
  plot = grafico_phi_form,
  width = 10,
  height = 5,
  dpi = 300
)

# ============================================================
# PARTIDOS: FREQUÊNCIA DE PROPOSIÇÕES X IDEOLOGIA
# ============================================================

# CLASSIFICAÇÃO IDEOLÓGICA

ideologia_partidos <- tribble(
  ~partido, ~ideologia,
  "PSTU", 0.51,
  "PCO", 0.55,
  "PCB", 0.69,
  "PSOL", 1.41,
  "UP", 1.63,
  "PCDOB", 1.78,
  "PT", 2.68,
  "PSB", 3.59,
  "REDE", 3.69,
  "PDT", 3.86,
  "PV", 4.12,
  "SDD", 6.01,
  "CDD", 6.17,
  "AVANTE", 6.47,
  "MDB", 6.50,
  "PMN", 6.74,
  "PSDB", 6.76,
  "PSD", 6.94,
  "PMB", 7.29,
  "PODE", 7.44,
  "PROS", 7.45,
  "PRTB", 7.49,
  "AGIR", 7.55,
  "PTB", 7.72,
  "PP", 8.15,
  "DC", 8.21,
  "REP", 8.33,
  "PSC", 8.41,
  "UNIAO", 8.49,
  "PATRI", 8.60,
  "NOVO", 8.67,
  "PL", 8.80
)


# PADRONIZAR SIGLAS

dados_partidos <- dados %>%
  filter(!is.na(partido)) %>%
  mutate(
    partido = stringr::str_to_upper(
      stringr::str_squish(as.character(partido))
    ),
    partido = recode(
      partido,
      "UNIÃO BRASIL" = "UNIAO",
      "UNIAO BRASIL" = "UNIAO",
      "REPUBLICANOS" = "REP",
      "REPUBLIC" = "REP",
      "SOLIDARIEDADE" = "SDD",
      "CIDADANIA" = "CDD",
      "PODEMOS" = "PODE",
      "REDE SUSTENTABILIDADE" = "REDE",
      "PARTIDO DOS TRABALHADORES" = "PT",
      "PARTIDO LIBERAL" = "PL",
      .default = partido
    )
  )

# TABELA DE FREQUÊNCIA DOS PARTIDOS

tabela_frequencia_partidos <- dados_partidos %>%
  count(partido, name = "n_proposicoes") %>%
  arrange(desc(n_proposicoes))

# Visualizar números brutos
print(tabela_frequencia_partidos, n = Inf)


# INCORPORAR CLASSIFICAÇÃO IDEOLÓGICA

frequencia_partidos <- tabela_frequencia_partidos %>%
  left_join(
    ideologia_partidos,
    by = "partido"
  )

# Conferir partidos sem classificação
partidos_sem_classificacao <- frequencia_partidos %>%
  filter(is.na(ideologia))

print(partidos_sem_classificacao)

# Separar partidos classificados
dados_grafico <- frequencia_partidos %>%
  filter(!is.na(ideologia))

# GRÁFICO DE DISPERSÃO

grafico_partidos <- ggplot(
  dados_grafico,
  aes(
    x = ideologia,
    y = n_proposicoes
  )
) +
  geom_vline(
    xintercept = 5,
    linetype = "dashed",
    color = "gray60",
    linewidth = 0.5
  ) +
  geom_point(
    size = 3,
    color = "#2166AC",
    alpha = 0.8
  ) +
  geom_text_repel(
    aes(label = partido),
    size = 3.5,
    box.padding = 0.5,
    point.padding = 0.4,
    max.overlaps = Inf,
    force = 2,
    seed = 123
  ) +
  scale_x_continuous(
    limits = c(0, 10),
    breaks = 0:10
  ) +
  scale_y_continuous(
    breaks = scales::pretty_breaks()
  ) +
  labs(
    title = "Produção legislativa sobre informalidade por partido",
    subtitle = "Frequência de proposições segundo posicionamento ideológico",
    x = "Posicionamento ideológico (0 = esquerda; 10 = direita)",
    y = "Quantidade de proposições",
    caption = paste(
      "Fonte: elaboração própria com base no banco de proposições",
      "e em Bolognesi et al. (2025)."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40"),
    panel.grid.minor = element_blank(),
    axis.text = element_text(size = 10)
  )

# Visualizar
print(grafico_partidos)

# SALVAR PNG

ggsave(
  "partidos_ideologia_frequencia.png",
  plot = grafico_partidos,
  width = 12,
  height = 8,
  dpi = 300
)

# ============================================================
# PARTIDOS: FREQUÊNCIA DE PROPOSIÇÕES X IDEOLOGIA
# ============================================================

# 1. Número de deputados por UF e região
regioes <- tribble(
  ~uf, ~regiao,
  "AC", "Norte", "AP", "Norte", "AM", "Norte",
  "PA", "Norte", "RO", "Norte", "RR", "Norte", "TO", "Norte",
  "AL", "Nordeste", "BA", "Nordeste", "CE", "Nordeste",
  "MA", "Nordeste", "PB", "Nordeste", "PE", "Nordeste",
  "PI", "Nordeste", "RN", "Nordeste", "SE", "Nordeste",
  "DF", "Centro-Oeste", "GO", "Centro-Oeste",
  "MT", "Centro-Oeste", "MS", "Centro-Oeste",
  "ES", "Sudeste", "MG", "Sudeste", "RJ", "Sudeste",
  "SP", "Sudeste",
  "PR", "Sul", "RS", "Sul", "SC", "Sul"
)

deputados_regiao <- tribble(
  ~regiao, ~deputados,
  "Norte", 65,
  "Nordeste", 151,
  "Centro-Oeste", 41,
  "Sudeste", 179,
  "Sul", 77
)

# 2. Identificar UFs não classificadas
ufs_nao_classificadas <- dados %>%
  filter(!is.na(uf)) %>%
  mutate(uf = str_to_upper(str_squish(as.character(uf)))) %>%
  anti_join(regioes, by = "uf") %>%
  distinct(uf)

print(ufs_nao_classificadas)

# 3. Construir tabela regional
tabela_regioes <- dados %>%
  filter(!is.na(uf)) %>%
  mutate(uf = str_to_upper(str_squish(as.character(uf)))) %>%
  left_join(regioes, by = "uf") %>%
  filter(!is.na(regiao)) %>%
  count(regiao, name = "proposicoes") %>%
  complete(
    regiao = deputados_regiao$regiao,
    fill = list(proposicoes = 0)
  ) %>%
  left_join(deputados_regiao, by = "regiao") %>%
  mutate(
    proposicoes_por_deputado = proposicoes / deputados,
    porcentagem_total = proposicoes / sum(proposicoes) * 100
  ) %>%
  mutate(
    regiao = factor(
      regiao,
      levels = c("Norte", "Nordeste", "Centro-Oeste", "Sudeste", "Sul")
    )
  ) %>%
  arrange(regiao) %>%
  mutate(
    proposicoes_por_deputado = round(proposicoes_por_deputado, 2),
    porcentagem_total = round(porcentagem_total, 2)
  )

# 4. Exibir tabela
print(tabela_regioes, n = Inf)

# 5. Preparar dados para o PNG
tabela_png <- tabela_regioes %>%
  mutate(
    y = rev(seq_len(n())),
    texto_proposicoes = as.character(proposicoes),
    texto_deputados = as.character(deputados),
    texto_razao = sprintf("%.2f", proposicoes_por_deputado),
    texto_porcentagem = paste0(
      format(porcentagem_total, nsmall = 2), "%"
    )
  )

# 6. Construir visualização da tabela
grafico_regioes <- ggplot() +
  
  geom_text(
    data = tabela_png,
    aes(x = 0.7, y = y, label = regiao),
    hjust = 0,
    size = 4
  ) +
  
  geom_text(
    data = tabela_png,
    aes(x = 3.5, y = y, label = texto_proposicoes),
    size = 4
  ) +
  
  geom_text(
    data = tabela_png,
    aes(x = 5.2, y = y, label = texto_deputados),
    size = 4
  ) +
  
  geom_text(
    data = tabela_png,
    aes(x = 7.2, y = y, label = texto_razao),
    size = 4
  ) +
  
  geom_text(
    data = tabela_png,
    aes(x = 9.2, y = y, label = texto_porcentagem),
    size = 4
  ) +
  
  annotate(
    "text", x = 0.7, y = nrow(tabela_png) + 1,
    label = "Região", hjust = 0, fontface = "bold", size = 4
  ) +
  
  annotate(
    "text", x = 3.5, y = nrow(tabela_png) + 1,
    label = "Proposições", fontface = "bold", size = 4
  ) +
  
  annotate(
    "text", x = 5.2, y = nrow(tabela_png) + 1,
    label = "Deputados", fontface = "bold", size = 4
  ) +
  
  annotate(
    "text", x = 7.2, y = nrow(tabela_png) + 1,
    label = "Prop./deputado", fontface = "bold", size = 4
  ) +
  
  annotate(
    "text", x = 9.2, y = nrow(tabela_png) + 1,
    label = "% do total", fontface = "bold", size = 4
  ) +
  
  annotate(
    "segment",
    x = 0.5, xend = 9.5,
    y = nrow(tabela_png) + 0.6,
    yend = nrow(tabela_png) + 0.6
  ) +
  
  labs(
    title = "Distribuição regional das proposições",
    subtitle = "Frequência absoluta e proposições por cadeira parlamentar",
    caption = paste(
      "Fonte: elaboração própria.",
      "Número de cadeiras: Câmara dos Deputados."
    )
  ) +
  
  coord_cartesian(
    xlim = c(0.3, 9.7),
    ylim = c(0.5, nrow(tabela_png) + 1.5),
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    plot.title = element_text(
      face = "bold", size = 16
    ),
    plot.subtitle = element_text(
      color = "gray40", size = 11
    ),
    plot.caption = element_text(
      color = "gray50", size = 9
    ),
    plot.margin = margin(15, 20, 15, 20)
  )

# 7. Exibir gráfico
print(grafico_regioes)

# 8. Exportar PNG
ggsave(
  "distribuicao_regional.png",
  plot = grafico_regioes,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# ============================================================
# ESTADOS E REGIÕES
# ============================================================

# 1. Número de deputados federais por UF
deputados_uf <- tribble(
  ~uf, ~estado, ~deputados,
  "AC", "Acre", 8,
  "AL", "Alagoas", 9,
  "AP", "Amapá", 8,
  "AM", "Amazonas", 8,
  "BA", "Bahia", 39,
  "CE", "Ceará", 22,
  "DF", "Distrito Federal", 8,
  "ES", "Espírito Santo", 10,
  "GO", "Goiás", 17,
  "MA", "Maranhão", 18,
  "MT", "Mato Grosso", 8,
  "MS", "Mato Grosso do Sul", 8,
  "MG", "Minas Gerais", 53,
  "PA", "Pará", 17,
  "PB", "Paraíba", 12,
  "PR", "Paraná", 30,
  "PE", "Pernambuco", 25,
  "PI", "Piauí", 10,
  "RJ", "Rio de Janeiro", 46,
  "RN", "Rio Grande do Norte", 8,
  "RS", "Rio Grande do Sul", 31,
  "RO", "Rondônia", 8,
  "RR", "Roraima", 8,
  "SC", "Santa Catarina", 16,
  "SP", "São Paulo", 70,
  "SE", "Sergipe", 8,
  "TO", "Tocantins", 8
)

# 2. Verificar UFs não reconhecidas
ufs_nao_classificadas <- dados %>%
  filter(!is.na(uf)) %>%
  mutate(uf = str_to_upper(str_squish(as.character(uf)))) %>%
  anti_join(deputados_uf, by = "uf") %>%
  distinct(uf)

print(ufs_nao_classificadas)

# 3. Construir tabela por estado
tabela_estados <- dados %>%
  filter(!is.na(uf)) %>%
  mutate(uf = str_to_upper(str_squish(as.character(uf)))) %>%
  count(uf, name = "proposicoes") %>%
  right_join(deputados_uf, by = "uf") %>%
  mutate(
    proposicoes = replace_na(proposicoes, 0),
    porcentagem_total = proposicoes / sum(proposicoes) * 100,
    proposicoes_por_deputado = proposicoes / deputados
  ) %>%
  arrange(desc(proposicoes_por_deputado)) %>%
  mutate(
    porcentagem_total = round(porcentagem_total, 2),
    proposicoes_por_deputado = round(proposicoes_por_deputado, 2)
  )

# 4. Exibir tabela
print(tabela_estados, n = Inf)

# 5. Preparar dados para o PNG
tabela_png <- tabela_estados %>%
  filter(proposicoes > 0) %>%
  mutate(
    y = rev(seq_len(n())),
    texto_proposicoes = as.character(proposicoes),
    texto_deputados = as.character(deputados),
    texto_razao = sprintf("%.2f", proposicoes_por_deputado),
    texto_porcentagem = paste0(
      format(porcentagem_total, nsmall = 2), "%"
    )
  )
# 6. Construir visualização
grafico_estados <- ggplot() +
  
  geom_text(
    data = tabela_png,
    aes(x = 0.7, y = y, label = estado),
    hjust = 0,
    size = 3.5
  ) +
  
  geom_text(
    data = tabela_png,
    aes(x = 4.5, y = y, label = texto_proposicoes),
    size = 3.5
  ) +
  
  geom_text(
    data = tabela_png,
    aes(x = 6.2, y = y, label = texto_deputados),
    size = 3.5
  ) +
  
  geom_text(
    data = tabela_png,
    aes(x = 8.2, y = y, label = texto_razao),
    size = 3.5
  ) +
  
  geom_text(
    data = tabela_png,
    aes(x = 10.2, y = y, label = texto_porcentagem),
    size = 3.5
  ) +
  
  annotate(
    "text", x = 0.7, y = nrow(tabela_png) + 1,
    label = "Estado", hjust = 0,
    fontface = "bold", size = 3.8
  ) +
  
  annotate(
    "text", x = 4.5, y = nrow(tabela_png) + 1,
    label = "Proposições",
    fontface = "bold", size = 3.8
  ) +
  
  annotate(
    "text", x = 6.2, y = nrow(tabela_png) + 1,
    label = "Deputados",
    fontface = "bold", size = 3.8
  ) +
  
  annotate(
    "text", x = 8.2, y = nrow(tabela_png) + 1,
    label = "Prop./deputado",
    fontface = "bold", size = 3.8
  ) +
  
  annotate(
    "text", x = 10.2, y = nrow(tabela_png) + 1,
    label = "% do total",
    fontface = "bold", size = 3.8
  ) +
  
  annotate(
    "segment",
    x = 0.5, xend = 10.5,
    y = nrow(tabela_png) + 0.6,
    yend = nrow(tabela_png) + 0.6
  ) +
  
  labs(
    title = "Distribuição estadual das proposições",
    subtitle = "Frequência absoluta e proposições por cadeira parlamentar",
    caption = paste(
      "Fonte: elaboração própria.",
      "Número de cadeiras: Câmara dos Deputados (eleições de 2026)."
    )
  ) +
  
  coord_cartesian(
    xlim = c(0.3, 10.7),
    ylim = c(0.5, nrow(tabela_png) + 1.5),
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(color = "gray40", size = 11),
    plot.caption = element_text(color = "gray50", size = 9),
    plot.margin = margin(15, 20, 15, 20)
  )

# 7. Exibir gráfico
print(grafico_estados)

# 8. Exportar PNG
ggsave(
  "distribuicao_estadual.png",
  plot = grafico_estados,
  width = 12,
  height = 10,
  dpi = 300,
  bg = "white"
)

# ============================================================
# REGIÃO E PARTIDO/IDEOLOGIA EM CONTRASTE COM OS EMAS
# ============================================================

# ===========perfil tematico das regioes
# 1. Associar cada proposição à sua região
dados_regiao <- dados %>%
  mutate(
    uf = str_to_upper(str_squish(as.character(uf)))
  ) %>%
  left_join(regioes, by = "uf") %>%
  filter(!is.na(regiao))

# 2. Calcular proporção de cada tema por região
matriz_regional <- dados_regiao %>%
  group_by(regiao) %>%
  summarise(
    n = n(),
    across(
      all_of(variaveis_tema),
      ~ mean(.x == 1, na.rm = TRUE) * 100
    ),
    .groups = "drop"
  ) %>%
  mutate(
    across(all_of(variaveis_tema), ~ round(.x, 1))
  )

# 4. Conferir tabela
print(matriz_regional)

# 5. Transformar para formato longo
dados_heatmap <- matriz_regional %>%
  pivot_longer(
    cols = all_of(variaveis_tema),
    names_to = "tema",
    values_to = "porcentagem"
  ) %>%
  mutate(
    tema = recode(tema, !!!nomes_temas),
    regiao = factor(
      regiao,
      levels = c(
        "Norte", "Nordeste", "Centro-Oeste",
        "Sudeste", "Sul"
      )
    )
  )

# 6. Criar heatmap
grafico_heatmap <- ggplot(
  dados_heatmap,
  aes(x = tema, y = regiao, fill = porcentagem)
) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(
    aes(label = paste0(porcentagem, "%")),
    size = 4
  ) +
  scale_fill_gradient(
    low = "#F1F5F9",
    high = "#2166AC",
    limits = c(0, 100),
    name = "Proposições (%)"
  ) +
  labs(
    title = "Perfil temático das proposições por região",
    subtitle = "Percentual de proposições regionais que abordam cada tema",
    x = NULL,
    y = NULL,
    caption = "Fonte: elaboração própria com base no banco de proposições."
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "gray40"),
    axis.text = element_text(size = 11),
    axis.text.x = element_text(face = "bold"),
    panel.grid = element_blank(),
    legend.position = "right"
  )

# 7. Exibir
print(grafico_heatmap)

# 8. Exportar PNG
ggsave(
  "heatmap_tematico_regional.png",
  plot = grafico_heatmap,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# =======perfil tematico dos partidos
matriz_partidos <- dados_partidos %>%
  group_by(partido) %>%
  summarise(
    n = n(),
    across(
      all_of(variaveis_tema),
      ~ if (all(is.na(.x))) NA_real_ else
        mean(.x == 1, na.rm = TRUE) * 100
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(n))

# Conferir tabela
print(matriz_partidos, n = Inf)

# Transformar para formato longo
dados_heatmap_partidos <- matriz_partidos %>%
  pivot_longer(
    cols = all_of(variaveis_tema),
    names_to = "tema",
    values_to = "porcentagem"
  ) %>%
  mutate(
    tema = recode(tema, !!!nomes_temas),
    partido = paste0(partido, " (n=", n, ")"),
    partido = factor(
      partido,
      levels = rev(unique(partido))
    )
  )

# Gráfico
grafico_heatmap_partidos <- ggplot(
  dados_heatmap_partidos,
  aes(x = tema, y = partido, fill = porcentagem)
) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(
    aes(
      label = ifelse(
        is.na(porcentagem),
        "—",
        paste0(round(porcentagem, 1), "%")
      )
    ),
    size = 3
  ) +
  scale_fill_gradient(
    low = "#F1F5F9",
    high = "#2166AC",
    limits = c(0, 100),
    name = "Proposições (%)",
    na.value = "gray90"
  ) +
  labs(
    title = "Perfil temático das proposições por partido",
    subtitle = "Percentual de proposições de cada partido que aborda cada tema",
    x = NULL,
    y = NULL,
    caption = "Fonte: elaboração própria."
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "gray40"),
    axis.text.x = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.grid = element_blank(),
    legend.position = "right"
  )

print(grafico_heatmap_partidos)

# Exportar
ggsave(
  "heatmap_tematico_partidos.png",
  plot = grafico_heatmap_partidos,
  width = 11,
  height = 9,
  dpi = 300,
  bg = "white"
)

# ==========tema por ideologia
# Calcular proporções por partido
dados_ideologia <- dados_partidos %>%
  group_by(partido) %>%
  summarise(
    n = n(),
    across(
      all_of(variaveis_tema),
      ~ if (all(is.na(.x))) NA_real_ else
        mean(.x == 1, na.rm = TRUE) * 100
    ),
    .groups = "drop"
  ) %>%
  left_join(ideologia_partidos, by = "partido")

# Identificar partidos sem classificação ideológica
partidos_sem_ideologia <- dados_ideologia %>%
  filter(is.na(ideologia))

print(partidos_sem_ideologia)

# Transformar para formato longo
dados_grafico_ideologia <- dados_ideologia %>%
  filter(!is.na(ideologia)) %>%
  pivot_longer(
    cols = all_of(variaveis_tema),
    names_to = "tema",
    values_to = "porcentagem"
  ) %>%
  filter(!is.na(porcentagem)) %>%
  mutate(
    tema = recode(tema, !!!nomes_temas)
  )

# Construir gráfico
grafico_ideologia <- ggplot(
  dados_grafico_ideologia,
  aes(
    x = ideologia,
    y = porcentagem,
    size = n
  )
) +
  geom_vline(
    xintercept = 5,
    linetype = "dashed",
    color = "gray60"
  ) +
  geom_point(
    color = "#2166AC",
    alpha = 0.75
  ) +
  geom_text_repel(
    aes(label = partido),
    size = 3,
    max.overlaps = Inf,
    seed = 123
  ) +
  facet_wrap(~ tema, ncol = 2) +
  scale_x_continuous(
    limits = c(0, 10),
    breaks = 0:10
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20)
  ) +
  scale_size_continuous(
    range = c(2, 6),
    name = "Nº de proposições"
  ) +
  labs(
    title = "Ideologia partidária e perfil temático",
    subtitle = "Proporção de proposições que abordam cada tema",
    x = "Posicionamento ideológico (0 = esquerda; 10 = direita)",
    y = "Proposições do partido que abordam o tema (%)",
    caption = paste(
      "Fonte: elaboração própria e Bolognesi et al. (2025).",
      "Cada ponto representa um partido."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "gray40"),
    strip.text = element_text(face = "bold", size = 11),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

print(grafico_ideologia)

# Exportar
ggsave(
  "ideologia_perfil_tematico.png",
  plot = grafico_ideologia,
  width = 13,
  height = 10,
  dpi = 300,
  bg = "white"
)

# ========= SPEARMAN
# TEMAS QUE QUEREMOS INVESTIGAR
variaveis_teste <- c(
  "tema_protecao",
  "tema_cuidado",
  "tema_credito",
  "tema_form",
  "tema_mulher"
)

nomes_temas <- c(
  tema_protecao = "Proteção social",
  tema_cuidado = "Cuidado",
  tema_credito = "Crédito",
  tema_form = "Formalização",
  tema_mulher = "Mulheres"
)

# 1. CALCULAR PROPORÇÃO TEMÁTICA DE CADA PARTIDO
proporcoes_partidos <- dados_partidos %>%
  select(partido, all_of(variaveis_teste)) %>%
  pivot_longer(
    cols = all_of(variaveis_teste),
    names_to = "tema",
    values_to = "valor"
  ) %>%
  group_by(partido, tema) %>%
  summarise(
    n_proposicoes = sum(!is.na(valor)),
    proporcao = if (all(is.na(valor))) {
      NA_real_
    } else {
      mean(valor == 1, na.rm = TRUE) * 100
    },
    .groups = "drop"
  ) %>%
  left_join(ideologia_partidos, by = "partido") %>%
  filter(
    !is.na(ideologia),
    !is.na(proporcao)
  )

# 2. CORRELAÇÕES DE SPEARMAN
resultados_spearman <- proporcoes_partidos %>%
  group_by(tema) %>%
  group_modify(~ {
    teste <- cor.test(
      .x$ideologia,
      .x$proporcao,
      method = "spearman",
      exact = FALSE,
      alternative = "two.sided"
    )
    
    tibble(
      rho = unname(teste$estimate),
      p_valor = teste$p.value,
      n_partidos = nrow(.x),
      n_proposicoes = sum(.x$n_proposicoes)
    )
  }) %>%
  ungroup() %>%
  mutate(
    p_ajustado = p.adjust(p_valor, method = "BH"),
    tema = recode(tema, !!!nomes_temas)
  ) %>%
  arrange(p_valor)

# 3. EXIBIR RESULTADOS
print(resultados_spearman, n = Inf)

# 4. PREPARAR TABELA PARA PNG
tabela_png <- resultados_spearman %>%
  mutate(
    rho = formatC(rho, format = "f", digits = 3,
                  decimal.mark = ","),
    p = ifelse(
      p_valor < 0.001, "<0,001",
      formatC(p_valor, format = "f", digits = 3,
              decimal.mark = ",")
    ),
    p_BH = ifelse(
      p_ajustado < 0.001, "<0,001",
      formatC(p_ajustado, format = "f", digits = 3,
              decimal.mark = ",")
    ),
    n_partidos = as.character(n_partidos),
    n_proposicoes = as.character(n_proposicoes),
    linha = row_number()
  )

# POSICIONAMENTO DINÂMICO
n_linhas <- nrow(tabela_png)

colunas <- tibble(
  coluna = c("tema", "rho", "n_partidos", "n_proposicoes", "p", "p_BH"),
  rotulo = c("Tema", "ρ de Spearman", "N partidos",
             "N proposições", "p-valor", "p-BH"),
  x = c(0.5, 3.0, 5.3, 7.5, 9.5, 11.3)
)

valores <- tabela_png %>%
  select(tema, rho, n_partidos, n_proposicoes, p, p_BH, linha) %>%
  pivot_longer(
    cols = c(tema, rho, n_partidos, n_proposicoes, p, p_BH),
    names_to = "coluna",
    values_to = "valor"
  ) %>%
  left_join(colunas, by = "coluna") %>%
  mutate(y = n_linhas - linha + 1)

cabecalhos <- colunas %>%
  mutate(y = n_linhas + 1.5)

grafico_spearman <- ggplot() +
  geom_text(
    data = valores,
    aes(x = x, y = y, label = valor),
    size = 3.8
  ) +
  geom_text(
    data = cabecalhos,
    aes(x = x, y = y, label = rotulo),
    fontface = "bold",
    size = 3.8
  ) +
  geom_hline(
    yintercept = n_linhas + 1,
    color = "grey60",
    linewidth = 0.4
  ) +
  scale_x_continuous(
    limits = c(0, 12.5),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0.5, n_linhas + 2),
    expand = c(0, 0)
  ) +
  labs(
    title = "Ideologia partidária e distribuição temática",
    subtitle = "Correlações de Spearman entre ideologia e proporção temática",
    caption = "ρ = coeficiente de Spearman; p-BH = p-valor ajustado pelo método Benjamini-Hochberg."
  ) +
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0),
    plot.subtitle = element_text(size = 11, color = "grey40", hjust = 0),
    plot.caption = element_text(size = 9, color = "grey50", hjust = 0),
    plot.margin = margin(20, 25, 25, 25)
  )

ggsave(
  "correlacoes_spearman_ideologia.png",
  plot = grafico_spearman,
  width = 13,
  height = 5,
  dpi = 300,
  bg = "white"
)

#================ REGRESSÃO
# 1. PREPARAR OS DADOS
dados_modelo <- dados_partidos %>%
  left_join(ideologia_partidos, by = "partido") %>%
  filter(!is.na(ideologia))

# 2. ESTIMAR OS MODELOS
modelo_form <- glm(
  tema_form ~ ideologia,
  data = dados_modelo,
  family = binomial(link = "logit")
)

modelo_credito <- glm(
  tema_credito ~ ideologia,
  data = dados_modelo,
  family = binomial(link = "logit")
)

modelo_protecao <- glm(
  tema_protecao ~ ideologia,
  data = dados_modelo,
  family = binomial(link = "logit")
)

# 3. EXTRAIR RESULTADOS
resultados_modelos <- bind_rows(
  tidy(modelo_form, conf.int = TRUE, exponentiate = TRUE) %>%
    mutate(tema = "Formalização"),
  
  tidy(modelo_credito, conf.int = TRUE, exponentiate = TRUE) %>%
    mutate(tema = "Crédito"),
  
  tidy(modelo_protecao, conf.int = TRUE, exponentiate = TRUE) %>%
    mutate(tema = "Proteção social")
) %>%
  filter(term == "ideologia") %>%
  select(
    tema,
    odds_ratio = estimate,
    erro_padrao = std.error,
    p_valor = p.value,
    intervalo_inferior = conf.low,
    intervalo_superior = conf.high
  ) %>%
  mutate(
    p_ajustado = p.adjust(p_valor, method = "BH")
  )

# 4. EXIBIR RESULTADOS
print(resultados_modelos, n = Inf)

# 5. PREPARAR TABELA PARA PNG
tabela_png <- resultados_modelos %>%
  mutate(
    OR = formatC(
      odds_ratio, format = "f", digits = 3,
      decimal.mark = ","
    ),
    EP = formatC(
      erro_padrao, format = "f", digits = 3,
      decimal.mark = ","
    ),
    p = ifelse(
      p_valor < 0.001, "<0,001",
      formatC(p_valor, format = "f", digits = 3,
              decimal.mark = ",")
    ),
    p_BH = ifelse(
      p_ajustado < 0.001, "<0,001",
      formatC(p_ajustado, format = "f", digits = 3,
              decimal.mark = ",")
    ),
    IC = paste0(
      formatC(intervalo_inferior, format = "f",
              digits = 3, decimal.mark = ","),
      " – ",
      formatC(intervalo_superior, format = "f",
              digits = 3, decimal.mark = ",")
    ),
    linha = row_number()
  )

# 6. POSICIONAMENTO DAS COLUNAS
colunas <- tibble(
  coluna = c("tema", "OR", "EP", "p", "p_BH", "IC"),
  rotulo = c(
    "Tema", "Odds ratio", "Erro-padrão",
    "p-valor", "p-BH", "IC 95%"
  ),
  x = c(0.5, 3.0, 5.2, 7.2, 9.0, 11.0)
)

valores <- tabela_png %>%
  select(tema, OR, EP, p, p_BH, IC, linha) %>%
  pivot_longer(
    cols = c(tema, OR, EP, p, p_BH, IC),
    names_to = "coluna",
    values_to = "valor"
  ) %>%
  left_join(colunas, by = "coluna") %>%
  mutate(y = 4 - linha)

cabecalhos <- colunas %>%
  mutate(y = 4.5)

# 7. CONSTRUIR GRÁFICO
grafico_modelos <- ggplot() +
  geom_text(
    data = valores,
    aes(x = x, y = y, label = valor),
    size = 3.8
  ) +
  geom_text(
    data = cabecalhos,
    aes(x = x, y = y, label = rotulo),
    fontface = "bold",
    size = 3.8
  ) +
  geom_hline(
    yintercept = 4.15,
    color = "grey60",
    linewidth = 0.4
  ) +
  scale_x_continuous(
    limits = c(0, 12.5),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0.4, 5),
    expand = c(0, 0)
  ) +
  labs(
    title = "Ideologia partidária e presença dos temas",
    subtitle = "Regressões logísticas binárias",
    caption = paste(
      "OR = odds ratio; EP = erro-padrão;",
      "IC = intervalo de confiança de 95%;",
      "p-BH = p-valor ajustado por Benjamini-Hochberg."
    )
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      face = "bold", size = 16, hjust = 0
    ),
    plot.subtitle = element_text(
      size = 11, color = "grey40", hjust = 0
    ),
    plot.caption = element_text(
      size = 9, color = "grey50", hjust = 0
    ),
    plot.margin = margin(20, 25, 25, 25)
  )

# 8. SALVAR PNG
ggsave(
  "modelos_logisticos_ideologia.png",
  plot = grafico_modelos,
  width = 13,
  height = 5.5,
  dpi = 300,
  bg = "white"
)

# ===============================================================
dados_teste %>%
  group_by(regiao) %>%
  summarise(
    media_ideologia = mean(ideologia, na.rm = TRUE)
  ) %>%
  mutate(
    regiao = factor(
      regiao,
      levels = c("Nordeste", "Norte", "Sudeste", "Sul")
    )
  ) %>%
  ggplot(aes(x = regiao, y = media_ideologia)) +
  geom_col(fill = "#526D82", width = 0.65) +
  geom_text(
    aes(label = round(media_ideologia, 2)),
    vjust = -0.5,
    size = 4
  ) +
  labs(
    title = "Ideologia média das proposições por região",
    subtitle = "Valores mais altos indicam posições mais à direita",
    x = NULL,
    y = "Média de ideologia"
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, 2)
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

