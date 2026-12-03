# Análise completa
# Para além da variável isolada: técnicas para a descrição da covariação linguística

# Entradas (na pasta de trabalho): det.xlsx, pro.xlsx, cli.xlsx, pos.xlsx, Dados_Sociais.xlsx
# Saídas (pasta resultados/): base final, tabelas, gráficos e sessionInfo.txt

# 1. Pacotes

library(readxl)
library(tidyverse)
library(openxlsx)
library(lme4)
library(broom.mixed)
library(car)
library(Hmisc)
library(cluster)
library(factoextra)

# Criar diretório para os resultados
dir.create("resultados", showWarnings = FALSE)
dir.create("resultados/figuras", showWarnings = FALSE)

# Definir as variáveis e os níveis
variaveis     <- c("ART", "pro2PS", "cli2PS", "pos2PS")
niveis_desloc <- c("Deslocamento 1", "Deslocamento 2", "Deslocamento 3",
                   "Deslocamento 4", "Alagoas", "Bahia")

# 2. Ler as planilhas

ART         <- read_excel("det.xlsx")
pro2PS      <- read_excel("pro.xlsx")
cli2PS      <- read_excel("cli.xlsx")
pos2PS      <- read_excel("pos.xlsx")
sociais_raw <- read_excel("Dados_Sociais.xlsx")

# 3. Organizar as informações sociais

sociais_cols <- c("amostra", "deslocamento", "tempo", "genero", "idade", "idade_c")

sociais <- sociais_raw %>%
  mutate(
    informante   = as.factor(informante),
    informante2  = as.factor(informante2),
    across(c(amostra, deslocamento, tempo, genero), as.factor),
    tempo        = factor(tempo, levels = c("início", "final")),
    deslocamento = factor(deslocamento, levels = niveis_desloc),
    idade_c      = as.numeric(scale(idade, scale = FALSE))
  )

# 4. Extrair as taxas de frequência por falante

# Taxa (%) de uso da variante de aplicação e número de ocorrências por falante.
freq <- function(df, valor, nome) {
  df %>%
    filter(!is.na(VD)) %>%
    group_by(informante) %>%
    summarise(!!paste0("n_", nome) := n(),
              !!nome := mean(VD == valor) * 100,
              .groups = "drop")
}

freqs <- freq(ART,    "ausência", "ART") %>%
  full_join(freq(pro2PS, "você", "pro2PS"), by = "informante") %>%
  full_join(freq(cli2PS, "te",   "cli2PS"), by = "informante") %>%
  full_join(freq(pos2PS, "seu",  "pos2PS"), by = "informante")

# 5. Selecionar os falantes com as quatro medidas

min_ocorrencias <- 1   # mínimo de ocorrências de cada variável por falante

informantes_completos <- freqs %>%
  filter(if_all(all_of(variaveis), ~ !is.na(.x)),
         if_all(starts_with("n_"), ~ .x >= min_ocorrencias)) %>%
  pull(informante)

sociais <- sociais %>%
  filter(informante %in% informantes_completos)

# 6. Documentar as ocorrências e as variantes (Tabela 1 do artigo)

resumir_fenomeno <- function(df, nome_fenomeno) {
  df %>%
    filter(!is.na(VD)) %>%
    count(VD, name = "Aplicação") %>%
    mutate(
      Fenômeno = nome_fenomeno,
      Total    = sum(Aplicação),
      `%`      = paste0(gsub("\\.", ",", round((Aplicação / Total) * 100, 1)), "%")
    ) %>%
    select(Fenômeno, Variante = VD, Aplicação, Total, `%`)
}

tabela_variantes <- bind_rows(
  resumir_fenomeno(ART,    "ART"),
  resumir_fenomeno(pro2PS, "pro2PS"),
  resumir_fenomeno(cli2PS, "cli2PS"),
  resumir_fenomeno(pos2PS, "pos2PS")
)

resumo_ocorrencias <- map_dfr(
  list(ART = ART, pro2PS = pro2PS, cli2PS = cli2PS, pos2PS = pos2PS),
  ~ tibble(
    ocorrencias_total       = sum(!is.na(.x$VD)),
    falantes_com_ocorrencia = n_distinct(.x$informante[!is.na(.x$VD)])
  ),
  .id = "variavel"
) %>%
  mutate(falantes_analisados = length(informantes_completos),
         falantes_corpus     = n_distinct(sociais_raw$informante))

wb <- createWorkbook()
addWorksheet(wb, "resumo");      writeData(wb, "resumo", resumo_ocorrencias)
addWorksheet(wb, "variantes");   writeData(wb, "variantes", tabela_variantes)
addWorksheet(wb, "por_falante"); writeData(wb, "por_falante", freqs)
saveWorkbook(wb, "resultados/ocorrencias_por_variavel.xlsx", overwrite = TRUE)

# 7. Preparar os dados para os modelos

# Remover colunas sociais duplicadas, juntar as informações sociais e preparar a VD
prep <- function(df, vd_levels = NULL, keep = NULL) {
  df <- df %>%
    select(-any_of(sociais_cols)) %>%
    mutate(across(where(is.character), as.factor)) %>%
    left_join(sociais, by = "informante") %>%
    filter(!is.na(VD), informante %in% informantes_completos)
  if (!is.null(keep))      df <- filter(df, VD %in% keep)
  if (!is.null(vd_levels)) df <- mutate(df, VD = factor(VD, levels = vd_levels))
  df
}

# O primeiro nível de VD é a referência; o segundo é a variante de aplicação
ART2    <- prep(ART,    vd_levels = c("presença", "ausência"))
pro2PS2 <- prep(pro2PS, vd_levels = c("cê", "você"), keep = c("cê", "você"))
cli2PS2 <- prep(cli2PS, vd_levels = c("lhe", "te"))
pos2PS2 <- prep(pos2PS, vd_levels = c("teu", "seu"))

# 8. Ajustar os modelos nulos (apenas intercepto e efeito aleatório de falante)

ajustar_modelo <- function(data, rotulo) {
  message("\n=========== ", rotulo, " ===========")
  m <- glmer(VD ~ 1 + (1 | informante),
             family  = binomial(link = "logit"),
             data    = data,
             control = glmerControl(optimizer = "bobyqa",
                                    optCtrl = list(maxfun = 2e5)))
  print(summary(m))
  m
}

modelos <- list(
  ART    = ajustar_modelo(ART2,    "Artigo antes de possessivo"),
  pro2PS = ajustar_modelo(pro2PS2, "Pronome pessoal de 2PS"),
  cli2PS = ajustar_modelo(cli2PS2, "Clítico de 2PS"),
  pos2PS = ajustar_modelo(pos2PS2, "Possessivo de 2PS")
)

# 9. Extrair os desvios de log odds por falante (ranef)

extrair_logs <- function(lista_modelos) {
  imap(lista_modelos, ~
         ranef(.x)$informante %>%
         as.data.frame() %>%
         rownames_to_column("informante") %>%
         rename(!!paste0(.y, "_log") := `(Intercept)`)
  ) %>%
    reduce(full_join, by = "informante")
}

montar_base <- function(logs) {
  sociais %>%
    select(informante, informante2, amostra, deslocamento, tempo,
           genero, idade, idade_c) %>%
    left_join(select(freqs, informante, all_of(variaveis)), by = "informante") %>%
    left_join(logs, by = "informante") %>%
    arrange(informante)
}

dados <- montar_base(extrair_logs(modelos))
write.xlsx(dados, "resultados/dados.xlsx", rowNames = FALSE)

# 10. Análise de sensibilidade: modelos com previsores sociais

fixos_sociais <- "deslocamento + tempo + genero + idade_c"
controle      <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))

dados_mod <- list(ART = ART2, pro2PS = pro2PS2, cli2PS = cli2PS2, pos2PS = pos2PS2)

modelos_completos <- imap(dados_mod, ~
  glmer(as.formula(paste("VD ~", fixos_sociais, "+ (1 | informante)")),
        family = binomial(link = "logit"), data = .x, control = controle))

comparacao <- imap_dfr(dados_mod, function(data, rotulo) {
  m0 <- glmer(VD ~ 1 + (1 | informante), family = binomial(link = "logit"),
              data = data, control = controle)
  m1 <- glmer(as.formula(paste("VD ~", fixos_sociais, "+ (1 | informante)")),
              family = binomial(link = "logit"), data = data, control = controle)
  a  <- anova(m0, m1)
  tibble(modelo = rotulo,
         AIC_nulo = AIC(m0), AIC_cheio = AIC(m1), delta_AIC = AIC(m1) - AIC(m0),
         LRT = a$Chisq[2], gl = a$Df[2], p = a$`Pr(>Chisq)`[2])
})
print(comparacao)

efeitos_fixos <- imap_dfr(modelos_completos, ~
  tidy(.x, effects = "fixed", conf.int = TRUE, exponentiate = TRUE) %>%
    mutate(modelo = .y, .before = 1))

dados_sens <- montar_base(extrair_logs(modelos_completos))

wb <- createWorkbook()
addWorksheet(wb, "comparacao");    writeData(wb, "comparacao", comparacao)
addWorksheet(wb, "efeitos_fixos"); writeData(wb, "efeitos_fixos", efeitos_fixos)
saveWorkbook(wb, "resultados/comparacao_modelos.xlsx", overwrite = TRUE)

# 11. Correlação: funções

# Correlação completa, com correção para comparações múltiplas e matrizes.
cor_completa <- function(dados, vars,
                         method_cor = "spearman",
                         method_adj = "holm",
                         rotulo     = "Geral") {

  dados_vars <- dados %>% select(all_of(vars)) %>% drop_na()
  m <- suppressWarnings(rcorr(as.matrix(dados_vars), type = method_cor))

  # Anular r e p dos pares com variável constante (desvio padrão zero)
  constante <- apply(dados_vars, 2, function(x) sd(x) == 0)
  invalido  <- outer(constante, constante, "|")
  diag(invalido) <- FALSE
  m$r[invalido] <- NA
  m$P[invalido] <- NA

  idx     <- which(lower.tri(m$r), arr.ind = TRUE)
  p_bruto <- m$P[idx]
  p_adj   <- p.adjust(p_bruto, method = method_adj)

  sig <- function(p) case_when(p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", TRUE ~ "ns")

  tabela <- tibble(
    metodo       = method_cor,
    analise      = rotulo,
    n_total      = nrow(dados_vars),
    par          = paste(rownames(m$r)[idx[, 1]], colnames(m$r)[idx[, 2]], sep = " × "),
    n            = m$n[idx],
    r            = round(m$r[idx], 3),
    p_bruto      = round(p_bruto, 4),
    p_ajustado   = round(p_adj, 4),
    sig_bruto    = sig(p_bruto),
    sig_ajustado = sig(p_adj)
  )

  p_adj_mat <- matrix(NA, nrow(m$P), ncol(m$P), dimnames = dimnames(m$P))
  p_adj_mat[lower.tri(p_adj_mat)] <- p_adj

  list(tabela = tabela, r = m$r, p_bruto = m$P,
       p_ajustado = p_adj_mat, n = m$n,
       method_cor = method_cor, method_adj = method_adj)
}

# Recortes por deslocamento (exploratórios)
excluidos_d4_bahia <- c("JES4FF (2019)", "VIC4MI (2019)", "ROB4MI (2019)",
                        "MEL (2023)", "LAR19 (2023)", "HEL (2023)")

definir_recortes <- function(dados) {
  list(
    "Sergipe (1+2+3)"        = filter(dados, deslocamento %in% c("Deslocamento 1", "Deslocamento 2", "Deslocamento 3")),
    "Deslocamento 1"         = filter(dados, deslocamento == "Deslocamento 1"),
    "Deslocamento 2"         = filter(dados, deslocamento == "Deslocamento 2"),
    "Deslocamento 3"         = filter(dados, deslocamento == "Deslocamento 3"),
    "Deslocamento 4 + Bahia" = dados %>%
      filter(deslocamento %in% c("Deslocamento 4", "Bahia")) %>%
      filter(!informante2 %in% excluidos_d4_bahia),
    "Alagoas"                = filter(dados, deslocamento == "Alagoas")
  )
}

# Todas as análises para um método (pearson ou spearman)
rodar_analises <- function(dados, vars, method_cor) {

  res_geral <- cor_completa(dados, vars, method_cor, method_adj = "holm", rotulo = "Geral")

  res_amostra <- dados %>%
    group_split(amostra) %>%
    set_names(map_chr(., ~ as.character(unique(.x$amostra)))) %>%
    imap(~ cor_completa(.x, vars, method_cor, method_adj = "BH",
                        rotulo = paste("Amostra:", .y)))

  res_desloc <- imap(definir_recortes(dados),
                     ~ cor_completa(.x, vars, method_cor, method_adj = "BH", rotulo = .y))

  list(geral = res_geral, amostra = res_amostra, desloc = res_desloc)
}

# Assimetria e curtose (momentos amostrais)
assimetria <- function(x) { x <- x[!is.na(x)]; m <- mean(x); mean((x - m)^3) / mean((x - m)^2)^1.5 }
curtose    <- function(x) { x <- x[!is.na(x)]; m <- mean(x); mean((x - m)^4) / mean((x - m)^2)^2 }

# Diagnóstico da distribuição: Shapiro-Wilk, assimetria, curtose e histogramas
diagnosticar <- function(dados, vars, nome) {
  tabela <- map_dfr(vars, ~ tibble(
    variavel   = .x,
    shapiro_p  = shapiro.test(dados[[.x]])$p.value,
    assimetria = assimetria(dados[[.x]]),
    curtose    = curtose(dados[[.x]])
  ))
  print(tabela)
  write_csv(tabela, paste0("resultados/diagnostico_distribuicao_", nome, ".csv"))

  png(paste0("resultados/histogramas_", nome, ".png"), width = 1600, height = 1200, res = 200)
  par(mfrow = c(2, 2))
  walk(vars, ~ hist(dados[[.x]], main = .x, xlab = .x, col = "steelblue"))
  dev.off()
  tabela
}

# Tabelas no formato do artigo (Spearman e Pearson lado a lado)
tabela_larga <- function(tab) {
  esp <- tab %>% filter(metodo == "spearman") %>%
    select(analise, par, n, rho = r, p_rho = p_bruto, p_adj_rho = p_ajustado,
           sig_rho = sig_bruto, sig_adj_rho = sig_ajustado)
  per <- tab %>% filter(metodo == "pearson") %>%
    select(analise, par, r, p_r = p_bruto, p_adj_r = p_ajustado,
           sig_r = sig_bruto, sig_adj_r = sig_ajustado)
  left_join(esp, per, by = c("analise", "par"))
}

# Nome de aba válido no Excel (sem : / \ ? * [ ] e com até 31 caracteres)
nome_aba <- function(texto) substr(gsub("[:/\\\\?*\\[\\]]", "", texto), 1, 31)

# Salvar tabela comparativa, significativos e matrizes
salvar_correlacoes <- function(res_pearson, res_spearman, arquivo, sufixo_r = "") {

  achatar <- function(res) {
    bind_rows(res$geral$tabela,
              map_dfr(res$amostra, "tabela"),
              map_dfr(res$desloc,  "tabela"))
  }

  tabela_final <- bind_rows(achatar(res_pearson), achatar(res_spearman)) %>%
    arrange(metodo, analise, par)

  wb <- createWorkbook()
  addWorksheet(wb, "Tabela comparativa"); writeData(wb, "Tabela comparativa", tabela_final)
  addWorksheet(wb, "Pearson signif.")
  writeData(wb, "Pearson signif.",  filter(tabela_final, metodo == "pearson",  sig_ajustado != "ns"))
  addWorksheet(wb, "Spearman signif.")
  writeData(wb, "Spearman signif.", filter(tabela_final, metodo == "spearman", sig_ajustado != "ns"))

  gravar_matrizes <- function(wb, resultados, prefixo) {
    todas <- c(list(Geral = resultados$geral), resultados$amostra, resultados$desloc)
    abas  <- make.unique(nome_aba(paste(prefixo, names(todas))), sep = "_")
    for (i in seq_along(todas)) {
      nome <- names(todas)[i]; aba <- abas[i]; res <- todas[[i]]
      n_r  <- nrow(res$r)
      addWorksheet(wb, aba)
      writeData(wb, aba, paste0("r", sufixo_r, ": ", nome),  startRow = 1)
      writeData(wb, aba, res$r,          startRow = 2,           rowNames = TRUE)
      writeData(wb, aba, paste("p bruto:", nome),            startRow = n_r + 4)
      writeData(wb, aba, res$p_bruto,    startRow = n_r + 5,     rowNames = TRUE)
      writeData(wb, aba, paste("p ajustado:", nome),         startRow = 2 * n_r + 7)
      writeData(wb, aba, res$p_ajustado, startRow = 2 * n_r + 8, rowNames = TRUE)
      writeData(wb, aba, paste("n:", nome),                  startRow = 3 * n_r + 10)
      writeData(wb, aba, res$n,          startRow = 3 * n_r + 11, rowNames = TRUE)
    }
  }
  gravar_matrizes(wb, res_pearson,  "P")
  gravar_matrizes(wb, res_spearman, "S")

  saveWorkbook(wb, arquivo, overwrite = TRUE)
  tabela_final
}

# Rodar o conjunto completo de análises para uma base (proporções ou log odds)
analisar_conjunto <- function(dados, nome, sufixo_r = "") {
  message("\n########## ", nome, " ##########")
  diagnosticar(dados, variaveis, nome)

  res_pearson  <- rodar_analises(dados, variaveis, "pearson")
  res_spearman <- rodar_analises(dados, variaveis, "spearman")

  tabela <- salvar_correlacoes(res_pearson, res_spearman,
                               paste0("resultados/correlacoes_", nome, ".xlsx"), sufixo_r)
  larga <- tabela_larga(tabela)

  # Tabela 2: conjunto geral (todos os pares)
  write_csv(filter(larga, analise == "Geral"),
            paste0("resultados/tabela_geral_", nome, ".csv"))
  # Tabela 3: recortes, apenas pares significativos após o ajuste em pelo menos um método
  write_csv(filter(larga, analise != "Geral", sig_adj_rho != "ns" | sig_adj_r != "ns"),
            paste0("resultados/tabela_subgrupos_", nome, ".csv"))

  print(larga, n = Inf, width = Inf)
  invisible(list(pearson = res_pearson, spearman = res_spearman, tabela = tabela))
}

# 12. Correlação: análises

# Taxas de frequência (proporções)
dados_prop <- dados %>%
  select(informante, informante2, amostra, deslocamento, tempo, genero, idade,
         all_of(variaveis))
res_prop <- analisar_conjunto(dados_prop, "proporcoes")

# Log odds (desvios de falante em relação ao intercepto)
log_para_base <- function(base) {
  base %>%
    select(informante, informante2, amostra, deslocamento, tempo, genero, idade,
           all_of(paste0(variaveis, "_log"))) %>%
    rename_with(~ sub("_log$", "", .x), all_of(paste0(variaveis, "_log")))
}
res_log <- analisar_conjunto(log_para_base(dados), "logodds", sufixo_r = " (log odds)")

# Sensibilidade: log odds dos modelos com previsores sociais
res_log_sens <- analisar_conjunto(log_para_base(dados_sens), "logodds_sensibilidade", sufixo_r = " (log odds, modelo completo)")

# 13. Agrupamento (k-medoids): funções

dados <- dados %>%
  mutate(across(where(is.character), as.factor),
         deslocamento = factor(deslocamento, levels = niveis_desloc)) %>%
  droplevels()   # eliminar níveis sem falantes (por exemplo, de gênero)

# Soma dos quadrados intragrupo (em torno dos medoides) e silhueta média, por k
avaliar_k <- function(objeto, ks = 2:8, diss = FALSE) {
  d <- if (diss) as.matrix(objeto) else as.matrix(dist(objeto))
  map_dfr(ks, function(k) {
    m <- if (diss) pam(objeto, k = k, diss = TRUE) else pam(objeto, k = k)
    wss <- sum(map_dbl(seq_len(k), function(g) {
      sum(d[m$clustering == g, m$id.med[g]]^2)
    }))
    tibble(k = k, WSS = wss, silhueta_media = m$silinfo$avg.width)
  })
}

grafico_k <- function(avaliacao, variavel, rotulo_y, titulo) {
  ggplot(avaliacao, aes(x = k, y = .data[[variavel]])) +
    geom_line() + geom_point(size = 3) +
    scale_x_continuous(breaks = avaliacao$k) +
    labs(x = "Número de clusters", y = rotulo_y, title = titulo) +
    theme_minimal()
}

# Resumo de cada cluster (medianas, composição social e idade média)
contar <- function(x, niveis, rotulos = niveis) {
  tab <- table(factor(x, levels = niveis))
  paste(paste0(rotulos, ": ", tab), collapse = "; ")
}

resumir_clusters <- function(dados, coluna) {
  dados %>%
    group_by(cluster = .data[[coluna]]) %>%
    summarise(
      Quantidade           = n(),
      `Ausência de artigo (Md)` = median(ART),
      `Pronome você (Md)`  = median(pro2PS),
      `Clítico te (Md)`    = median(cli2PS),
      `Possessivo seu (Md)` = median(pos2PS),
      Deslocamento = contar(deslocamento, niveis_desloc,
                            c("D1", "D2", "D3", "D4", "AL", "BA")),
      `Tempo no curso` = contar(tempo, c("início", "final"), c("Início", "Final")),
      `Gênero`         = contar(genero, c("feminino", "masculino"), c("Feminino", "Masculino")),
      `Idade (M)`      = round(mean(idade), 2),
      .groups = "drop"
    ) %>%
    mutate(cluster = paste("Grupo", cluster)) %>%
    pivot_longer(-cluster, names_to = "Característica", values_to = "valor",
                 values_transform = as.character) %>%
    pivot_wider(names_from = cluster, values_from = valor)
}

# Índice de Rand ajustado entre duas partições
indice_rand_ajustado <- function(x, y) {
  tab <- table(x, y); n <- sum(tab)
  c2  <- function(z) z * (z - 1) / 2
  soma_celulas <- sum(c2(tab))
  soma_linhas  <- sum(c2(rowSums(tab)))
  soma_colunas <- sum(c2(colSums(tab)))
  esperado     <- soma_linhas * soma_colunas / c2(n)
  (soma_celulas - esperado) / (0.5 * (soma_linhas + soma_colunas) - esperado)
}

# Associação entre cluster e variável social: qui-quadrado com p simulado
# (células esparsas), V de Cramér e índice de Rand ajustado
associar <- function(dados, coluna_cluster, coluna_social, conjunto) {
  tab <- table(dados[[coluna_social]], dados[[coluna_cluster]])
  set.seed(2026)
  teste <- suppressWarnings(chisq.test(tab, simulate.p.value = TRUE, B = 10000))
  tibble(
    conjunto   = conjunto,
    variavel   = coluna_social,
    qui2       = unname(teste$statistic),
    p_simulado = teste$p.value,
    V_Cramer   = sqrt(unname(teste$statistic) / (sum(tab) * (min(dim(tab)) - 1))),
    ARI        = indice_rand_ajustado(dados[[coluna_social]], dados[[coluna_cluster]])
  )
}

# Proporção de falantes de cada perfil de deslocamento no cluster modal
# (hipótese de coesão: pelo menos 75% do perfil em um mesmo cluster)
coesao <- function(dados, coluna_cluster, conjunto) {
  tab <- table(dados$deslocamento, dados[[coluna_cluster]])
  tibble(
    conjunto        = conjunto,
    deslocamento    = rownames(tab),
    n               = rowSums(tab),
    cluster_modal   = paste("Grupo", colnames(tab)[apply(tab, 1, which.max)]),
    proporcao_modal = apply(tab, 1, max) / rowSums(tab),
    atinge_limiar   = proporcao_modal >= 0.75
  )
}

# 14. Agrupamento: conjunto DB (dados básicos, distância euclidiana)

dados_db <- dados %>% select(all_of(variaveis))
df <- scale(dados_db)                      # padronizar (média 0, desvio padrão 1)
rownames(df) <- dados$informante2          # identificar os falantes

av_db <- avaliar_k(df) %>% mutate(conjunto = "DB", .before = 1)
print(av_db)

grafico_db_cotovelo <- fviz_nbclust(df, FUNcluster = pam, method = "wss", k.max = 8) +
  labs(x = "Número de clusters", y = "Soma dos quadrados intragrupo", title = NULL) +
  theme_minimal()
grafico_db_silhueta <- fviz_nbclust(df, FUNcluster = pam, method = "silhouette", k.max = 8) +
  labs(x = "Número de clusters", y = "Largura média da silhueta", title = NULL) +
  theme_minimal()

kmed <- pam(df, k = 5)                     # k = 5: maior silhueta média no DB
print(kmed)
dados$cluster <- factor(kmed$clustering, levels = 1:5)

grafico_cluster_db <- fviz_cluster(kmed, data = df, repel = TRUE, labelsize = 6,
                                   geom = "point", pointsize = 2, show.clust.cent = TRUE,
                                   main = FALSE, palette = "jco",
                                   ggtheme = theme_minimal(), ellipse.type = "convex")

# 15. Agrupamento: conjunto DS (dados sociais, distância de Gower)
# O deslocamento fica fora do cálculo para evitar circularidade.

dados_ds <- dados %>%
  select(all_of(variaveis), tempo, genero, idade) %>%
  mutate(tempo = as.factor(tempo), genero = as.factor(genero), idade = as.numeric(idade))

dist_gower <- daisy(dados_ds, metric = "gower")
mat_gower  <- as.matrix(dist_gower)

av_ds <- avaliar_k(dist_gower, diss = TRUE) %>% mutate(conjunto = "DS", .before = 1)
print(av_ds)

grafico_ds_cotovelo <- grafico_k(av_ds, "WSS",
                                 "Soma das dissimilaridades quadráticas intragrupo",
                                 "Método do cotovelo - distância de Gower")
grafico_ds_silhueta <- grafico_k(av_ds, "silhueta_media",
                                 "Largura média da silhueta",
                                 "Silhueta média - distância de Gower")

km <- pam(dist_gower, k = 5, diss = TRUE)  # k = 5, como no DB, para comparação
print(km)
dados$cluster2 <- factor(km$clustering, levels = 1:5)

# Associar a matriz de distâncias ao objeto pam (exigido por algumas versões do factoextra)
km$data <- mat_gower
grafico_cluster_ds <- fviz_cluster(km, geom = "point", repel = TRUE,
                                   main = FALSE, pointsize = 2, show.clust.cent = TRUE,
                                   palette = "jco", ellipse.type = "convex",
                                   ggtheme = theme_minimal())

# 16. Agrupamento: variância explicada, sínteses, associações e coesão

# fviz_cluster projeta os dados nos componentes principais (com centragem e escala)
variancia <- function(x) round(100 * summary(prcomp(x, scale = TRUE, center = TRUE))$importance[2, 1:2], 1)
var_db <- variancia(df)
var_ds <- variancia(mat_gower)
message("Variância explicada (%) - DB: ", paste(var_db, collapse = " e "),
        " | DS: ", paste(var_ds, collapse = " e "))

quadro_db <- resumir_clusters(dados, "cluster")
quadro_ds <- resumir_clusters(dados, "cluster2")

contingencias <- list(
  "DB desloc" = table(dados$deslocamento, dados$cluster),
  "DB tempo"  = table(dados$tempo,        dados$cluster),
  "DB genero" = table(dados$genero,       dados$cluster),
  "DS desloc" = table(dados$deslocamento, dados$cluster2),
  "DS tempo"  = table(dados$tempo,        dados$cluster2),
  "DS genero" = table(dados$genero,       dados$cluster2)
)

associacoes <- bind_rows(
  map_dfr(c("deslocamento", "tempo", "genero"), ~ associar(dados, "cluster",  .x, "DB")),
  map_dfr(c("deslocamento", "tempo", "genero"), ~ associar(dados, "cluster2", .x, "DS"))
)
print(associacoes)

coesoes <- bind_rows(coesao(dados, "cluster", "DB"), coesao(dados, "cluster2", "DS"))
print(coesoes, n = Inf)

# 17. Salvar resultados do agrupamento

write_csv(bind_rows(av_db, av_ds), "resultados/avaliacao_k.csv")
write_csv(associacoes,             "resultados/associacao_clusters.csv")
write_csv(coesoes,                 "resultados/coesao_deslocamento.csv")

wb <- createWorkbook()
addWorksheet(wb, "Quadro 3 (DB)"); writeData(wb, "Quadro 3 (DB)", quadro_db)
addWorksheet(wb, "Quadro 4 (DS)"); writeData(wb, "Quadro 4 (DS)", quadro_ds)
for (nome in names(contingencias)) {
  addWorksheet(wb, nome)
  writeData(wb, nome, as.data.frame.matrix(contingencias[[nome]]), rowNames = TRUE)
}
saveWorkbook(wb, "resultados/quadros_clusters.xlsx", overwrite = TRUE)

write.xlsx(dados, "resultados/dados_com_clusters.xlsx", rowNames = FALSE)

salvar_grafico <- function(grafico, arquivo) {
  ggsave(file.path("resultados/figuras", arquivo), plot = grafico,
         width = 25, height = 20, units = "cm", dpi = 300)
}
salvar_grafico(grafico_db_cotovelo, "Cotovelo DB.jpeg")
salvar_grafico(grafico_db_silhueta, "Silhueta DB.jpeg")
salvar_grafico(grafico_cluster_db,  "Cluster DB.jpeg")
salvar_grafico(grafico_ds_cotovelo, "Cotovelo DS.jpeg")
salvar_grafico(grafico_ds_silhueta, "Silhueta DS.jpeg")
salvar_grafico(grafico_cluster_ds,  "Cluster DS.jpeg")

# 18. Versões do R e dos pacotes (para citação no artigo)

writeLines(capture.output(sessionInfo()), "resultados/sessionInfo.txt")
