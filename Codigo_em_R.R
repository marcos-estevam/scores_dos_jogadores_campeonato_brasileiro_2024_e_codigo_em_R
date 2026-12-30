### Trabalho de Conclusão de Curso: Scores de força dos times de futebol e projeção da classificação ###
###                                 do Campeonato Brasileiro Série A utilizando o sistema Elo        ###

# ============================================================================
# 1. PACOTES
# ============================================================================

library(jsonlite)
library(tidyverse)
library(purrr)
library(tidyr)
library(rio)
library(nnet)
library(lmtest)
library(car)
library(readxl)

# ============================================================================
# 2. EXTRAÇÃO DE DADOS
# ============================================================================

# Web Scraping
for (i in "https://raw.githubusercontent.com/adaoduque/Brasileirao_Dataset/master/data/brasileirao-2024.json") {
  ano <- sub(".*brasileirao-(\\d+).*", "\\1", i)
  download.file(url = i, destfile = paste("brasileirao_", ano, ".json", sep = ""), mode = "wb")
}

# Transformar os dados JSON em um Data Frame
dados_campeonato_brasileiro_2024 <- fromJSON("brasileirao_2024.json", flatten = TRUE)

df_campeonato_brasileiro_2024 <- do.call(rbind, lapply(1:length(dados_campeonato_brasileiro_2024), function(i) {
  rodada <- dados_campeonato_brasileiro_2024[[i]]
  rodada$rodada <- i
  rodada
}))

df_campeonato_brasileiro_2024 <- df_campeonato_brasileiro_2024 %>%
  select(rodada, everything())

# ============================================================================
# 3. CRIAÇÃO DA TABELA DE GOLS
# ============================================================================

goals_table <- list()
for (i in 1:nrow(df_campeonato_brasileiro_2024)) {
  home_goals <- df_campeonato_brasileiro_2024$goalsPlayer.home[[i]]
  
  if (length(home_goals) > 0) {
    for (j in 1:nrow(home_goals)) {
      player  <- home_goals$player[j]
      minutes <- home_goals$gols[[j]]
      
      for (m in minutes) {
        goals_table[[length(goals_table) + 1]] <- data.frame(
          rodada = df_campeonato_brasileiro_2024$rodada[i],
          match  = paste(df_campeonato_brasileiro_2024$clubs.home[i], "x",
                         df_campeonato_brasileiro_2024$clubs.away[i]),
          team   = df_campeonato_brasileiro_2024$clubs.home[i],
          player = player,
          minute = m
        )
      }
    }
  }
  
  away_goals <- df_campeonato_brasileiro_2024$goalsPlayer.away[[i]]
  
  if (length(away_goals) > 0) {
    for (j in 1:nrow(away_goals)) {
      player  <- away_goals$player[j]
      minutes <- away_goals$gols[[j]]
      
      for (m in minutes) {
        goals_table[[length(goals_table) + 1]] <- data.frame(
          rodada = df_campeonato_brasileiro_2024$rodada[i],
          match  = paste(df_campeonato_brasileiro_2024$clubs.home[i], "x",
                         df_campeonato_brasileiro_2024$clubs.away[i]),
          team   = df_campeonato_brasileiro_2024$clubs.away[i],
          player = player,
          minute = m
        )
      }
    }
  }
}

goals_df_campeonato_brasileiro_2024 <- do.call(rbind, goals_table)
goals_df_campeonato_brasileiro_2024 <- goals_df_campeonato_brasileiro_2024 %>%
  mutate(ano = 2024) %>%
  relocate(last_col())

# Removendo as colunas 5, 18 e 19
df_campeonato_brasileiro_2024 <- df_campeonato_brasileiro_2024[, -c(5, 18, 19)]

df_campeonato_brasileiro_2024 <- df_campeonato_brasileiro_2024 %>%
  mutate(ano = 2024) %>%
  relocate(last_col()) %>%
  relocate(4, .before = 3)

# ============================================================================
# 4. CONTAGEM DE CARTÕES E CORREÇÃO DOS ESQUEMAS TÁTICOS
# ============================================================================

df_cards <- df_campeonato_brasileiro_2024 %>%
  distinct(ano, rodada, clubs.home, clubs.away,
           cards.home.yellow, cards.home.red,
           cards.away.yellow, cards.away.red) %>%
  mutate(
    cartoes_amarelos_home  = sapply(cards.home.yellow, function(x) if (is.data.frame(x)) nrow(x) else 0),
    cartoes_vermelhos_home = sapply(cards.home.red,    function(x) if (is.data.frame(x)) nrow(x) else 0),
    cartoes_amarelos_away  = sapply(cards.away.yellow, function(x) if (is.data.frame(x)) nrow(x) else 0),
    cartoes_vermelhos_away = sapply(cards.away.red,    function(x) if (is.data.frame(x)) nrow(x) else 0)
  ) %>%
  select(-cards.home.yellow, -cards.home.red, -cards.away.yellow, -cards.away.red)

count_rows <- function(x) {
  if (is.null(x) || !is.data.frame(x)) return(0L)
  nrow(x)
}

df_wide <- df_campeonato_brasileiro_2024 %>%
  mutate(
    home_Cartoesamarelos  = map_int(cards.home.yellow, count_rows),
    home_Cartoesvermelhos = map_int(cards.home.red,    count_rows),
    away_Cartoesamarelos  = map_int(cards.away.yellow, count_rows),
    away_Cartoesvermelhos = map_int(cards.away.red,    count_rows)
  ) %>%
  select(-cards.home.yellow, -cards.home.red, -cards.away.yellow, -cards.away.red)

colunas_repetidas <- c("cartoes_amarelos_home",
                       "cartoes_vermelhos_home",
                       "cartoes_amarelos_away",
                       "cartoes_vermelhos_away")

df_modelo <- df_wide %>%
  left_join(df_cards, by = c("ano", "rodada", "clubs.home", "clubs.away")) %>%
  mutate(
    goals.home = as.numeric(goals.home),
    goals.away = as.numeric(goals.away)
  ) %>%
  mutate(across(starts_with("home_") | starts_with("away_"), as.numeric)) %>%
  select(-any_of(colunas_repetidas))

df_modelo <- df_modelo %>%
  mutate(
    formation.home = ifelse(row_number() == 377 & is.na(formation.home), "4-5-1", formation.home),
    formation.away = ifelse(row_number() == 377 & is.na(formation.away), "3-5-2", formation.away)
  ) # Corrigir NAs nos esquemas táticos (aparece NA somente na linha 377)

# ============================================================================
# 5. SCORE DOS JOGADORES
# ============================================================================

verificar_colunas <- function(df, nome_banco,
                              colunas_obrigatorias = c("Player", "Position", "Squad", "Score_Final")) {
  faltantes <- setdiff(colunas_obrigatorias, names(df))
  if (length(faltantes) > 0) {
    stop(sprintf(
      "'%s' nao tem as colunas obrigatorias: %s.\nColunas disponiveis: %s\nConfira o arquivo .xlsx e ajuste 'colunas_obrigatorias' se o nome for outro.",
      nome_banco, paste(faltantes, collapse = ", "),
      paste(names(df), collapse = ", ")
    ))
  }
  df %>% select(all_of(colunas_obrigatorias))
}

# Chamadas (permanecem iguais, pois o default da função já cobre as 4 colunas)
banco_atacantes <- verificar_colunas(import("scores_atacantes.xlsx"), "banco_atacantes")
banco_goleiros  <- verificar_colunas(import("scores_goleiros.xlsx"),  "banco_goleiros")
banco_laterais  <- verificar_colunas(import("scores_laterais.xlsx"),  "banco_laterais")
banco_meias     <- verificar_colunas(import("scores_meias.xlsx"),     "banco_meias")
banco_pontas    <- verificar_colunas(import("scores_pontas.xlsx"),    "banco_pontas")
banco_volantes  <- verificar_colunas(import("scores_volantes.xlsx"),  "banco_volantes")
banco_zagueiros <- verificar_colunas(import("scores_zagueiros.xlsx"), "banco_zagueiros")

# O jogador "GUILHERME GOMES", que está como "Left Midfield" é volante,
# então é necessário movê-lo para o banco dos Volantes antes de criar o "banco_jogadores_score_final"
jogador_volante <- banco_meias %>%
  filter(Player == "GUILHERME GOMES") %>%
  mutate(Position = "Defensive Midfield")

banco_meias <- banco_meias %>%
  filter(Player != "GUILHERME GOMES")

banco_volantes <- bind_rows(banco_volantes, jogador_volante)

# Criando  o "banco_jogadores_score_final"
banco_jogadores_score_final <- bind_rows(
  banco_goleiros  %>% mutate(grupo = "goleiros"),
  banco_zagueiros %>% mutate(grupo = "zagueiros"),
  banco_laterais  %>% mutate(grupo = case_when(
    str_detect(Position, "Left-Back")  ~ "lateral_esquerdo",
    str_detect(Position, "Right-Back") ~ "lateral_direito"
  )),
  banco_volantes  %>% mutate(grupo = case_when(
    str_detect(Position, "Central Midfield") ~ "meia_central",
    str_detect(Position, "Defensive Midfield") ~ "volante"
  )),
  banco_meias     %>% mutate(grupo = "meia_atacante"),
  banco_pontas %>% mutate(grupo = case_when(
    str_detect(Position, "Left Winger") ~ "ponta_esquerda",
    str_detect(Position, "Right Winger") ~ "ponta_direita"
  )),
  banco_atacantes    %>% mutate(
    Position = case_when(
      str_detect(Position, "Striker") ~ "Centre-Forward",
      TRUE ~ Position
    ),
    grupo = "centroavante"
  )
)

# ============================================================================
# 6. FUNÇÃO GLOBAL DE NORMALIZAÇÃO DE NOMES
# ============================================================================

normalizar_nomes_times <- function(x) {
  x <- trimws(enc2utf8(x))
  
  nomes_substitutos <- c(
    "Ath Paranaense"      = "Athletico-PR",
    "Atlético Mineiro"    = "Atlético-MG",
    "Atl Goianiense"      = "Atlético-GO",
    "Botafogo (RJ)"       = "Botafogo",
    "Vitória"             = "EC Vitória",
    "RB Bragantino"       = "Bragantino"
  )
  
  for (de in names(nomes_substitutos)) {
    x[x == de] <- nomes_substitutos[[de]]
  }
  
  return(x)
}

# ============================================================================
# 7. SCORE DOS TÉCNICOS
# ============================================================================

dados_mercado <- data.frame(
  time = c("Palmeiras", "Flamengo", "Cruzeiro", "Corinthians", "Vasco da Gama",
           "Bahia", "Fluminense", "Botafogo", "Atlético-MG", "Grêmio",
           "Bragantino", "Cuiabá", "São Paulo", "Internacional", "Athletico-PR",
           "EC Vitória", "Criciúma", "Fortaleza", "Atlético-GO", "Juventude"),
  valor_milhoes = c(220.25, 164.50, 64.75, 113.80, 69.90,
                    58.85, 110.05, 71.00, 88.70, 77.50,
                    72.40, 26.30, 91.05, 100.20, 69.00,
                    25.43, 13.68, 36.70, 21.50, 16.30)
) # valor de mercado dos times antes de começar o campeonato brasileiro (medida ex ante)

dados_mercado <- dados_mercado %>%
  mutate(time = normalizar_nomes_times(time))

nomes_json <- sort(unique(c(df_modelo$clubs.home, df_modelo$clubs.away)))
cat("Mismatches restantes em dados_mercado:\n")
print(setdiff(nomes_json, dados_mercado$time))

mandante <- df_modelo %>%
  select(rodada, date, clubs.home, coach.home, goals.home, goals.away) %>%
  mutate(
    time    = clubs.home,
    tecnico = coach.home,
    pontos  = case_when(
      goals.home > goals.away  ~ 3,
      goals.home == goals.away ~ 1,
      TRUE ~ 0
    )
  ) %>%
  select(rodada, date, time, tecnico, pontos)

visitante <- df_modelo %>%
  select(rodada, date, clubs.away, coach.away, goals.away, goals.home) %>%
  mutate(
    time    = clubs.away,
    tecnico = coach.away,
    pontos  = case_when(
      goals.away > goals.home  ~ 3,
      goals.away == goals.home ~ 1,
      TRUE ~ 0
    )
  ) %>%
  select(rodada, date, time, tecnico, pontos)

dados_comandos <- bind_rows(mandante, visitante)

dados_tecnico <- dados_comandos %>%
  group_by(time, tecnico) %>%
  summarise(
    pontos_sob_comando = sum(pontos),
    n_jogos            = n(),
    .groups = "drop"
  ) %>%
  filter(n_jogos >= 10) %>%
  mutate(pts_pct = pontos_sob_comando / (n_jogos * 3))

dados_tecnico <- dados_tecnico %>%
  left_join(dados_mercado %>% select(time, valor_milhoes),
            by = "time")

cat("Técnicos sem valor de mercado correspondente:",
    sum(is.na(dados_tecnico$valor_milhoes)), "\n")

# ============================================================================
# 8. REGRESSÃO OLS LINEAR
# ============================================================================

dados_reg <- dados_tecnico %>% filter(!is.na(valor_milhoes))

modelo_tecnico <- lm(pts_pct ~ valor_milhoes, data = dados_reg)

cat("\n===== Modelo OLS — Score do Técnico =====\n")
print(summary(modelo_tecnico))

# ============================================================================
# BLOCO 1: ANÁLISE DE RESÍDUOS DO OLS (validação do modelo)
# ============================================================================

cat("\n===== ANÁLISE DE RESÍDUOS DO MODELO OLS =====\n")

shapiro_test <- shapiro.test(residuals(modelo_tecnico))
cat("Shapiro-Wilk p-valor:", round(shapiro_test$p.value, 6), "\n")
if (shapiro_test$p.value > 0.05) {
  cat("Resíduos aproximadamente normais\n")
} else {
  cat("Resíduos não apresentam normalidade (discutir no TCC)\n")
}

bp_test <- bptest(modelo_tecnico)
cat("Breusch-Pagan p-valor:", round(bp_test$p.value, 6), "\n")
if (bp_test$p.value > 0.05) {
  cat("Homocedasticidade (variância constante)\n")
} else {
  cat("Heterocedasticidade (usar erros robustos se necessário)\n")
}

cat("R² do modelo:", round(summary(modelo_tecnico)$r.squared, 4), "\n")

# ============================================================================
# 9. RESÍDUO PADRONIZADO → SCORE DOS TÉCNICOS
# ============================================================================

dados_reg <- dados_reg %>%
  mutate(
    residuo       = residuals(modelo_tecnico),
    score_tecnico = as.numeric(scale(residuo))
  )

dados_tecnico_completo <- dados_tecnico %>%
  left_join(dados_reg %>% select(time, tecnico, score_tecnico),
            by = c("time", "tecnico"))

# Checagem: agora todos os técnicos devem ter score (nenhum NA)
cat("Técnicos sem score:", sum(is.na(dados_tecnico_completo$score_tecnico)), "\n")

cat("\n--- Ranking de score dos técnicos ---\n")
dados_tecnico_completo %>%
  select(time, tecnico, n_jogos, pts_pct, score_tecnico) %>%
  arrange(desc(score_tecnico)) %>%
  print(n = 29)

# ============================================================================
# BLOCO 2: VERIFICAÇÃO DA CORRELAÇÃO (validação do score)
# ============================================================================

cat("\n===== VERIFICAÇÃO DA CORRELAÇÃO =====\n")

correlacao_pearson <- cor(dados_tecnico_completo$score_tecnico,
                          dados_tecnico_completo$pts_pct,
                          use = "complete.obs")

correlacao_spearman <- cor(dados_tecnico_completo$score_tecnico,
                           dados_tecnico_completo$pts_pct,
                           method = "spearman",
                           use = "complete.obs")

cat("Correlação de Pearson:", round(correlacao_pearson, 4), "\n")
cat("Correlação de Spearman:", round(correlacao_spearman, 4), "\n")

teste_cor <- cor.test(dados_tecnico_completo$score_tecnico,
                      dados_tecnico_completo$pts_pct,
                      method = "pearson")

cat("p-valor:", teste_cor$p.value, "\n")

if (correlacao_pearson < 0.4) {
  cat("Score captura eficiência relativa, não apenas desempenho\n")
} else if (correlacao_pearson < 0.6) {
  cat("Correlação moderada — discutir no TCC\n")
} else {
  cat("Correlação alta — score pode refletir desempenho\n")
}

# ============================================================================
# 10. AGREGAÇÃO DO SCORE DOS JOGADORES POR TIME
# ============================================================================

score_jogadores_time <- banco_jogadores_score_final %>%
  mutate(Squad = normalizar_nomes_times(Squad)) %>%
  filter(!is.na(Score_Final)) %>%
  group_by(Squad) %>%
  summarise(
    score_medio_time = mean(Score_Final, na.rm = TRUE),
    n_jogadores       = n(),
    .groups = "drop"
  )

cat("\nMismatches entre os times do campeonato e o banco de jogadores:\n")
print(setdiff(nomes_json, score_jogadores_time$Squad))

score_posicao_time <- banco_jogadores_score_final %>%
  mutate(Squad = normalizar_nomes_times(Squad)) %>%
  filter(!is.na(Score_Final)) %>%
  group_by(Squad, grupo) %>%
  summarise(score_medio = mean(Score_Final), .groups = "drop") %>%
  pivot_wider(names_from = grupo, values_from = score_medio,
              names_prefix = "score_")

cat("\nMismatches entre os times do campeonato e o banco por posição:\n")
print(setdiff(nomes_json, score_posicao_time$Squad))

cat("\nNAs por linha de jogadores:\n")
print(colSums(is.na(score_posicao_time)))

# ============================================================================
# 10.1 IMPUTAÇÃO: média da liga para posições sem jogador no time
# ============================================================================

cols_score <- names(score_posicao_time)[startsWith(names(score_posicao_time), "score_")]

# (a) Registrar o que será imputado
imputados <- score_posicao_time %>%
  pivot_longer(all_of(cols_score), names_to = "posicao", values_to = "score") %>%
  filter(is.na(score)) %>%
  select(Squad, posicao)

cat("\nCélulas time x posição imputadas:", nrow(imputados), "\n")
print(imputados, n = Inf)

# (b) Imputar a média da liga (média das médias dos times) em cada posição
score_posicao_time <- score_posicao_time %>%
  mutate(across(all_of(cols_score),
                ~ replace_na(.x, mean(.x, na.rm = TRUE))))

# (c) Conferência: não deve sobrar nenhum NA
print(colSums(is.na(score_posicao_time)))

# ============================================================================
# 11. CONSOLIDAÇÃO DA BASE PARA APLICAÇÃO DO SISTEMA ELO
# ============================================================================

score_time_join   <- score_jogadores_time %>% select(Squad, score_medio_time)
score_tecnico_join <- dados_tecnico_completo %>% select(time, tecnico, score_tecnico)

dados_modelo_final <- df_modelo %>%
  select(rodada, date, clubs.home, clubs.away, coach.home, coach.away,
         goals.home, goals.away, formation.home, formation.away) %>%
  left_join(score_time_join, by = c("clubs.home" = "Squad")) %>%
  rename(score_jogadores_home = score_medio_time) %>%
  left_join(score_time_join, by = c("clubs.away" = "Squad")) %>%
  rename(score_jogadores_away = score_medio_time) %>%
  left_join(score_tecnico_join, by = c("clubs.home" = "time", "coach.home" = "tecnico")) %>%
  rename(score_tecnico_home = score_tecnico) %>%
  left_join(score_tecnico_join, by = c("clubs.away" = "time", "coach.away" = "tecnico")) %>%
  rename(score_tecnico_away = score_tecnico)

dados_modelo_final <- dados_modelo_final %>%
  left_join(score_posicao_time %>% rename_with(~ paste0(.x, "_home"), -Squad),
            by = c("clubs.home" = "Squad")) %>%
  left_join(score_posicao_time %>% rename_with(~ paste0(.x, "_away"), -Squad),
            by = c("clubs.away" = "Squad"))

cat("\n===== NAs por variável explicativa (antes da imputação) =====\n")
print(colSums(is.na(dados_modelo_final %>%
                      select(score_jogadores_home, score_jogadores_away,
                             score_tecnico_home, score_tecnico_away))))

# nome de técnico ausente também viraria "técnico curto"
cat("Nomes de técnico ausentes (mandante/visitante):",
    sum(is.na(dados_modelo_final$coach.home)),
    sum(is.na(dados_modelo_final$coach.away)), "\n")

# Imputação do score neutro
dados_modelo_final <- dados_modelo_final %>%
  mutate(
    tecnico_curto_home = is.na(score_tecnico_home),
    tecnico_curto_away = is.na(score_tecnico_away),
    score_tecnico_home = replace_na(score_tecnico_home, 0),
    score_tecnico_away = replace_na(score_tecnico_away, 0)
  )

cat("Partidas com pelo menos um técnico imputado (score = 0):",
    sum(dados_modelo_final$tecnico_curto_home | dados_modelo_final$tecnico_curto_away), "\n")
cat("Partidas com os dois técnicos imputados:",
    sum(dados_modelo_final$tecnico_curto_home & dados_modelo_final$tecnico_curto_away), "\n")

# ============================================================================
# 12. VARIÁVEL RESPOSTA
# ============================================================================
dados_modelo_final <- dados_modelo_final %>%
  mutate(
    Y = case_when(
      goals.home >  goals.away ~ "1",   # Vitória do mandante
      goals.home == goals.away ~ "0",   # Empate
      goals.home <  goals.away ~ "-1"   # Vitória do visitante
    ),
    Y = factor(Y, levels = c("0", "1", "-1"))  # "0" = referência
  )

# ============================================================================
# 12.1 MATRIZ Δ (gerada uma única vez): x_mandante - x_visitante
# ============================================================================

vars_base <- c("tecnico", "goleiros", "zagueiros",
               "lateral_esquerdo", "lateral_direito",
               "volante", "meia_central", "meia_atacante",
               "ponta_esquerda", "ponta_direita", "centroavante")   # x1 ... x11

vars_diff <- paste0("diff_score_", vars_base)

delta <- map(vars_base, ~ dados_modelo_final[[paste0("score_", .x, "_home")]] -
               dados_modelo_final[[paste0("score_", .x, "_away")]]) %>%
  set_names(vars_diff) %>%
  as_tibble()

dados_modelo_final <- bind_cols(dados_modelo_final, delta)

dados_modelo_final_completo <- dados_modelo_final %>%
  filter(if_all(all_of(vars_diff), ~ !is.na(.x)))

cat("\nPartidas utilizadas:", nrow(dados_modelo_final_completo),
    "de", nrow(dados_modelo_final),
    "(", round(100 * nrow(dados_modelo_final_completo) / nrow(dados_modelo_final), 1), "%)\n")

if (nrow(dados_modelo_final_completo) < nrow(dados_modelo_final)) {
  cat("ATENÇÃO: ainda há partidas com NA em algum Δ. Investigar:\n")
  print(colSums(is.na(dados_modelo_final %>% select(all_of(vars_diff)))))
}

# ============================================================================
# 12.2 PADRONIZAÇÃO DOS Δ: z = (Δ - média(Δ)) / dp(Δ)
# ============================================================================

# Média e dp guardados para reportar no TCC e converter coeficientes
# de volta à escala original
mu_diff <- dados_modelo_final_completo %>%
  summarise(across(all_of(vars_diff), mean)) %>% unlist()
sd_diff <- dados_modelo_final_completo %>%
  summarise(across(all_of(vars_diff), sd)) %>% unlist()

cat("\nMédias dos Δ:\n"); print(round(mu_diff, 4))
cat("\nDesvios-padrão dos Δ:\n"); print(round(sd_diff, 3))

dados_modelo_final_completo <- dados_modelo_final_completo %>%
  mutate(across(all_of(vars_diff),
                ~ (.x - mean(.x)) / sd(.x),
                .names = "{.col}_pad"))

# Conferência: média ~ 0 e dp = 1 em todas as colunas
dados_modelo_final_completo %>%
  summarise(across(ends_with("_pad"),
                   list(media = mean, dp = sd),
                   .names = "{.col}__{.fn}")) %>%
  pivot_longer(everything(),
               names_to = c("variavel", ".value"),
               names_sep = "__") %>%
  mutate(across(c(media, dp), ~ round(.x, 4))) %>%
  print(n = Inf)

# ============================================================================
# 12.3 AGREGAÇÃO POR SETOR DO CAMPO E SOMA DO TIME
# ============================================================================
dados_modelo_final_completo <- dados_modelo_final_completo %>%
  mutate(
    diff_score_defesa = diff_score_zagueiros + diff_score_lateral_esquerdo +
      diff_score_lateral_direito,
    diff_score_meio   = diff_score_volante + diff_score_meia_central +
      diff_score_meia_atacante,
    diff_score_ataque = diff_score_ponta_esquerda + diff_score_ponta_direita +
      diff_score_centroavante,
    diff_score_total  = diff_score_goleiros + diff_score_defesa +
      diff_score_meio + diff_score_ataque
  )

vars_agreg <- paste0("diff_score_", c("defesa", "meio", "ataque", "total"))

dados_modelo_final_completo <- dados_modelo_final_completo %>%
  mutate(across(all_of(vars_agreg), ~ (.x - mean(.x)) / sd(.x), .names = "{.col}_pad"))

# Conferência: correlação entre os preditores padronizados
dados_modelo_final_completo %>%
  select(diff_score_tecnico_pad, diff_score_goleiros_pad,
         diff_score_defesa_pad, diff_score_meio_pad,
         diff_score_ataque_pad, diff_score_total_pad) %>%
  cor() %>% round(3) %>% print()

# ============================================================================
# 13. IMPLEMENTAÇÃO DO SISTEMA ELO E PROJEÇÃO DA CLASSIFICAÇÃO
# ============================================================================

# 13.1 Leitura dos dados
nsim <- 10000L
set.seed(20241124)

d <- dados_modelo_final_completo
d$data <- as.Date(d$date, "%d/%m/%y")
d <- d[order(d$data), ]

campos <- c("data", "clubs.home", "clubs.away",
            "coach.home", "coach.away", "goals.home", "goals.away",
            "score_jogadores_home", "score_jogadores_away",
            "score_tecnico_home", "score_tecnico_away")

stopifnot(nrow(d) == 380L,
          all(complete.cases(d[campos])),
          all(format(d$data, "%Y") == "2024"))

clubes <- sort(unique(c(d$clubs.home, d$clubs.away)))
m <- match(d$clubs.home, clubes)
v <- match(d$clubs.away, clubes)
gm <- d$goals.home
gv <- d$goals.away

stopifnot(length(clubes) == 20L,
          all(m != v),
          !anyDuplicated(data.frame(m, v)),
          !anyDuplicated(data.frame(data = rep(d$data, 2), clube = c(m, v))),
          all(gm >= 0 & gv >= 0 & gm == trunc(gm) & gv == trunc(gv)))

# 13.2 Cálculo do ELO jogo a jogo (K = 24, vantagem de jogar em casa = +60)
elo <- rep(1500, 20)
delta_elo <- numeric(380)

for (j in seq_len(380)) {
  delta_elo[j] <- elo[m[j]] - elo[v[j]]
  esperado <- 1 / (1 + 10^(-(delta_elo[j] + 60) / 400))
  ajuste <- 24 * ((sign(gm[j] - gv[j]) + 1) / 2 - esperado)
  elo[m[j]] <- elo[m[j]] + ajuste
  elo[v[j]] <- elo[v[j]] - ajuste
}

# 13.3 Última observação de elenco e técnico por clube
longa <- rbind(
  data.frame(data = d$data, clube = d$clubs.home,
             tecnico = d$coach.home, elenco = d$score_jogadores_home,
             nota = d$score_tecnico_home),
  data.frame(data = d$data, clube = d$clubs.away,
             tecnico = d$coach.away, elenco = d$score_jogadores_away,
             nota = d$score_tecnico_away)
)
longa <- longa[order(longa$data, decreasing = TRUE), ]
fim <- longa[match(clubes, longa$clube), ]

# 13.4 Suavização do técnico: n / (n + 8)
n_tecnico <- vapply(seq_along(clubes), function(i) {
  sum(longa$clube == clubes[i] &
        toupper(longa$tecnico) == toupper(fim$tecnico[i]))
}, numeric(1))
tec <- fim$nota * n_tecnico / (n_tecnico + 8)

# 13.5 Composição do score composto e padronização
comp <- cbind(elo, elenco = fim$elenco, tecnico = tec)
stopifnot(all(apply(comp, 2, sd) > 0))
z <- scale(comp)

# 13.6 Modelo Poisson para gols
cal <- d$data >= as.Date("2024-05-12")
gols <- data.frame(gols = c(gm[cal], gv[cal]),
                   mando = rep(c(1, 0), each = sum(cal)),
                   diferenca = c(delta_elo[cal], -delta_elo[cal]) / 400)
ajuste <- glm(gols ~ mando + diferenca, poisson(), data = gols)
stopifnot(ajuste$converged, all(is.finite(coef(ajuste))))
print(summary(ajuste))

# 13.7 Cenários de pesos
pesos <- rbind(Elo = c(1, 0, 0),
               Elo_elenco = c(.75, .25, 0),
               Elo_elenco_tecnico = c(.60, .25, .15))

# 13.8 Função de projeção por Monte Carlo
projetar <- function(cenario) {
  escore <- drop(z %*% pesos[cenario, ])
  forca <- mean(elo) + sd(elo) * escore
  dif <- (forca[m] - forca[v]) / 400
  
  lm <- predict(ajuste, data.frame(mando = 1, diferenca = dif),
                type = "response")
  lv <- predict(ajuste, data.frame(mando = 0, diferenca = -dif),
                type = "response")
  
  pos <- pontos <- matrix(0L, nsim, 20)
  
  for (s in seq_len(nsim)) {
    casa <- rpois(380, lm)
    fora <- rpois(380, lv)
    
    pts <- vit <- gp <- sg <- numeric(20)
    h2h <- matrix(0, 20, 20)
    
    for (j in seq_len(380)) {
      a <- m[j]; b <- v[j]
      saldo <- casa[j] - fora[j]
      pts[a] <- pts[a] + 3 * (saldo > 0) + (saldo == 0)
      pts[b] <- pts[b] + 3 * (saldo < 0) + (saldo == 0)
      vit[a] <- vit[a] + (saldo > 0)
      vit[b] <- vit[b] + (saldo < 0)
      gp[a] <- gp[a] + casa[j]
      gp[b] <- gp[b] + fora[j]
      sg[a] <- sg[a] + saldo
      sg[b] <- sg[b] - saldo
      h2h[a, b] <- h2h[a, b] + saldo
      h2h[b, a] <- h2h[b, a] - saldo
    }
    
    confronto <- numeric(20)
    grupos <- split(seq_len(20), paste(pts, vit, sg, gp))
    for (g in grupos) {
      if (length(g) == 2L) confronto[g] <- h2h[cbind(g, rev(g))]
    }
    
    ordem <- order(-pts, -vit, -sg, -gp, -confronto, runif(20))
    pos[s, ordem] <- seq_len(20)
    pontos[s, ] <- pts
  }
  
  q <- apply(pos, 2, quantile, probs = c(.10, .50, .90), type = 2)
  
  res <- data.frame(cenario, clube = clubes, tecnico = fim$tecnico,
                    elo, elenco = fim$elenco, tecnico_ajustado = tec, escore,
                    ranking_forca = rank(-escore, ties.method = "first"),
                    pontos_esperados = colMeans(pontos), posicao_media = colMeans(pos),
                    p10 = q[1, ], mediana = q[2, ], p90 = q[3, ],
                    prob_titulo = colMeans(pos == 1L), prob_g4 = colMeans(pos <= 4L),
                    prob_z4 = colMeans(pos >= 17L))
  
  res <- res[order(-res$pontos_esperados, res$ranking_forca), ]
  res$ordem_projetada <- seq_len(20)
  res
}

# 13.9 Executa os três cenários
resultado <- do.call(rbind, lapply(rownames(pesos), projetar))
write.csv(resultado, "projecao_classificacao_R.csv", row.names = FALSE)

# ============================================================================
# 14. COMPARAÇÃO COM A CLASSIFICAÇÃO REAL DA CBF
# ============================================================================

real <- data.frame(clube = c(
  "Botafogo", "Palmeiras", "Flamengo", "Fortaleza", "Internacional",
  "São Paulo", "Corinthians", "Bahia", "Cruzeiro", "Vasco da Gama",
  "EC Vitória", "Atlético-MG", "Fluminense", "Grêmio", "Juventude",
  "Bragantino", "Athletico-PR", "Criciúma", "Atlético-GO", "Cuiabá"),
  posicao_real = seq_len(20),
  pontos_reais = c(79, 73, 70, 68, 65, 59, 56, 53, 52, 50,
                   47, 47, 46, 45, 45, 44, 42, 38, 30, 30))

comparacao <- merge(resultado, real, by = "clube")
stopifnot(nrow(comparacao) == 60L)

metricas <- do.call(rbind, lapply(split(comparacao, comparacao$cenario),
                                  function(x) {
                                    p <- x$ordem_projetada
                                    r <- x$posicao_real
                                    data.frame(cenario = x$cenario[1],
                                               exatas = sum(p == r),
                                               erro_posicao = mean(abs(p - r)),
                                               spearman = cor(p, r, method = "spearman"),
                                               erro_pontos = mean(abs(x$pontos_esperados - x$pontos_reais)),
                                               g4 = sum(p <= 4 & r <= 4),
                                               z4 = sum(p >= 17 & r >= 17))
                                  }))

print(metricas, row.names = FALSE)