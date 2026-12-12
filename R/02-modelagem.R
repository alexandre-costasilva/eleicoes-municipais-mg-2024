################### Check-in 4 ###################
# Introdução à Ciência de Dados | 2026           #
# Eleições Municipais 2024                       #
# Grupo 3 | Alexandre, Aroldo, Pedro e Sâmara    #
##################################################

# 02 - Modelagem dos candidatos a prefeito e a vereador (chamado pelo relatorio.qmd)
#
# A função modelar( ) aplica a mesma sequência aos dois cargos, para que o
# teste seja usado uma única vez, no fim:
#   1. divisão treino/teste (estratificada por eleito);
#   2. validação cruzada k-fold NO TREINO, com as mesmas dobras para todos
#      os candidatos: escolha do modelo linear e do modelo logístico;
#   3. escolha do limiar de classificação pelo custo dos erros, com as
#      previsões fora da dobra (também só no treino);
#   4. ajuste dos modelos finais no treino inteiro;
#   5. avaliação final no teste.
#
# Espera encontrar o objeto `bases` (lido de dados/processados/). Cria os
# objetos `pref` e `ver`. Não grava arquivos.

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
  library(rsample)
  library(yardstick)
  library(performance)
})

# Parâmetros da análise ------------------------------------------------------
semente     <- 2026
prop_treino <- 0.75
n_dobras    <- 10
# Premissa combinada com o cliente: deixar de apoiar uma candidatura que
# venceria (falso negativo) custa o dobro de apoiar uma que perde (falso positivo)
razao_custo <- 2
grade_limiares <- seq(0.02, 0.95, by = 0.01)

rmse <- function(obs, prev) sqrt(mean((obs - prev)^2))

# Custo dos erros para cada limiar
custos_limiar <- function(df, limiares, razao) {
  obs <- df$eleito == "sim"
  map_dfr(limiares, \(l) {
    prev <- df$.pred_sim >= l
    fn <- sum(!prev & obs)
    fp <- sum(prev & !obs)
    tibble(limiar = l, FN = fn, FP = fp,
           sensibilidade = mean(prev[obs]), especificidade = mean(!prev[!obs]),
           custo_medio = (razao * fn + fp) / nrow(df))
  })
}

# Pontos da curva ROC (sem roc_curve( ) do yardstick, que tenta carregar o
# pacote tune, dependente do data.table; ver Apêndice E do relatório)
curva_roc <- function(prob, obs_sim) {
  u <- sort(unique(prob))
  pos <- rev(cumsum(rev(tabulate(match(prob[obs_sim], u), length(u)))))
  neg <- rev(cumsum(rev(tabulate(match(prob[!obs_sim], u), length(u)))))
  tibble(fpr = c(1, neg / sum(!obs_sim), 0), tpr = c(1, pos / sum(obs_sim), 0))
}

modelar <- function(base, formulas_lm, formulas_glm, perfis, grupo_k = identity) {
  resposta <- all.vars(formulas_lm[[1]])[1]

  # 1. Divisão treino/teste
  set.seed(semente)
  divisao <- initial_split(base, prop = prop_treino, strata = eleito)
  treino  <- training(divisao)
  teste   <- testing(divisao)

  # 2. Dobras da validação cruzada (as mesmas para todos os modelos)
  set.seed(semente)
  dobras <- vfold_cv(treino, v = n_dobras, strata = eleito)

  cv_lm <- map_dfr(seq_along(dobras$splits), \(i) {
    ana <- analysis(dobras$splits[[i]])
    ava <- assessment(dobras$splits[[i]])
    bind_rows(
      tibble(modelo = "Nulo (média)", rmse = rmse(ava[[resposta]], mean(ana[[resposta]]))),
      imap_dfr(formulas_lm, \(f, nome)
        tibble(modelo = nome, rmse = rmse(ava[[resposta]], predict(lm(f, data = ana), ava))))
    ) |> mutate(dobra = i)
  })
  tab_cv_lm <- cv_lm |>
    group_by(modelo) |>
    summarise(rmse_medio = mean(rmse), ep = sd(rmse) / sqrt(n()), .groups = "drop") |>
    mutate(coeficientes = c("Nulo (média)" = 1L,
                            map_int(formulas_lm, \(f) length(coef(lm(f, data = treino)))))[modelo]) |>
    arrange(match(modelo, c("Nulo (média)", names(formulas_lm))))
  nome_lm <- tab_cv_lm |> filter(modelo != "Nulo (média)") |>
    slice_min(rmse_medio, n = 1) |> pull(modelo)

  oof_glm <- map_dfr(seq_along(dobras$splits), \(i) {
    ana <- analysis(dobras$splits[[i]])
    ava <- assessment(dobras$splits[[i]])
    imap_dfr(formulas_glm, \(f, nome) {
      m <- glm(f, data = ana, family = binomial)
      tibble(modelo = nome, dobra = i, eleito = ava$eleito,
             .pred_sim = predict(m, ava, type = "response"))
    })
  })
  tab_cv_glm <- oof_glm |>
    group_by(modelo, dobra) |>
    summarise(auc = roc_auc_vec(eleito, .pred_sim, event_level = "second"), .groups = "drop") |>
    group_by(modelo) |>
    summarise(auc_media = mean(auc), ep = sd(auc) / sqrt(n()), .groups = "drop") |>
    mutate(coeficientes = map_int(modelo, \(m)
      length(coef(glm(formulas_glm[[m]], data = treino, family = binomial))))) |>
    arrange(match(modelo, names(formulas_glm)))
  nome_glm <- tab_cv_glm |> slice_max(auc_media, n = 1) |> pull(modelo)

  # 3. Limiar pelo custo dos erros (previsões fora da dobra)
  oof_final <- oof_glm |> filter(modelo == nome_glm)
  tab_custos <- custos_limiar(oof_final, grade_limiares, razao_custo)
  limiar <- tab_custos |> slice_min(custo_medio, n = 1, with_ties = FALSE) |> pull(limiar)
  tab_limiar_premissa <- map_dfr(c(1, 1.5, 2, 3, 4), \(r) {
    l <- custos_limiar(oof_final, grade_limiares, r) |> slice_min(custo_medio, n = 1, with_ties = FALSE)
    tibble(razao = r, limiar = l$limiar, sensibilidade = l$sensibilidade,
           especificidade = l$especificidade)
  })

  # 4. Modelos finais, ajustados no treino inteiro
  mod_lm  <- lm(formulas_lm[[nome_lm]], data = treino)
  mod_amp <- lm(formulas_lm[["Ampliado"]], data = treino)
  mod_glm <- glm(formulas_glm[[nome_glm]], data = treino, family = binomial)
  stopifnot(nobs(mod_lm) == nrow(treino), nobs(mod_glm) == nrow(treino))

  diag_lm  <- augment(mod_lm, data = treino) |> mutate(.rstudent = rstudent(mod_lm))
  diag_amp <- augment(mod_amp, data = treino)
  p <- length(coef(mod_lm)) - 1
  resumo_diag <- tibble(
    media_hat = (p + 1) / nobs(mod_lm), max_hat = max(diag_lm$.hat),
    n_hat_3x  = sum(diag_lm$.hat > 3 * (p + 1) / nobs(mod_lm)),
    max_cook  = max(diag_lm$.cooksd),
    n_rstud_3 = sum(abs(diag_lm$.rstudent) > 3),
    esperado_rstud_3 = 2 * pnorm(-3) * nobs(mod_lm),
    rstud_3_neg = sum(diag_lm$.rstudent < -3),
    prev_neg = sum(diag_lm$.fitted < 0), prev_neg_amp = sum(diag_amp$.fitted < 0))
  tab_resid_k <- full_join(
    diag_amp |> group_by(k = grupo_k(n_concorrentes)) |>
      summarise(n = n(), ampliado = mean(.resid), .groups = "drop"),
    diag_lm |> group_by(k = grupo_k(n_concorrentes)) |>
      summarise(final = mean(.resid), .groups = "drop"),
    by = "k")

  # Perfis concretos
  ic_media <- predict(mod_lm, perfis, interval = "confidence") |> as_tibble()
  ic_pred  <- predict(mod_lm, perfis, interval = "prediction") |> as_tibble()
  pg <- predict(mod_glm, perfis, type = "link", se.fit = TRUE)
  tab_perfis <- perfis |>
    transmute(cenario, prev = ic_media$fit, ip_inf = ic_pred$lwr, ip_sup = ic_pred$upr,
              prob = plogis(pg$fit),
              prob_inf = plogis(pg$fit - qnorm(0.975) * pg$se.fit),
              prob_sup = plogis(pg$fit + qnorm(0.975) * pg$se.fit))

  # 5. Avaliação final no teste (uma única vez)
  prev_teste <- predict(mod_lm, teste)
  teste_pred <- teste |>
    mutate(.pred_sim = predict(mod_glm, teste, type = "response"),
           previsto  = factor(if_else(.pred_sim >= limiar, "sim", "nao"), levels = c("nao", "sim")))
  matriz <- teste_pred |>
    count(previsto, observado = eleito, .drop = FALSE) |>
    mutate(tipo = case_when(previsto == "sim" & observado == "sim" ~ "VP",
                            previsto == "sim" & observado == "nao" ~ "FP",
                            previsto == "nao" & observado == "sim" ~ "FN",
                            TRUE                                   ~ "VN"))
  y <- teste_pred$eleito; yhat <- teste_pred$previsto
  metricas <- tibble(
    rmse_final = rmse(teste[[resposta]], prev_teste),
    rmse_nulo  = rmse(teste[[resposta]], mean(treino[[resposta]])),
    erro_abs_mediano = median(abs(teste[[resposta]] - prev_teste)),
    acuracia       = accuracy_vec(y, yhat),
    sensibilidade  = sens_vec(y, yhat, event_level = "second"),
    especificidade = spec_vec(y, yhat, event_level = "second"),
    precisao       = precision_vec(y, yhat, event_level = "second"),
    auc            = roc_auc_vec(y, teste_pred$.pred_sim, event_level = "second"),
    acuracia_regua = mean(y == "nao"),
    custo_medio    = (razao_custo * sum(yhat == "nao" & y == "sim") + sum(yhat == "sim" & y == "nao")) / length(y),
    custo_nenhum   = razao_custo * mean(y == "sim"),
    custo_todos    = mean(y == "nao"))

  list(treino = treino, teste = teste, resposta = resposta,
       tab_cv_lm = tab_cv_lm, nome_lm = nome_lm, tab_cv_glm = tab_cv_glm, nome_glm = nome_glm,
       tab_custos = tab_custos, limiar = limiar, tab_limiar_premissa = tab_limiar_premissa,
       mod_lm = mod_lm, mod_glm = mod_glm,
       coef_lm = tidy(mod_lm, conf.int = TRUE),
       ajuste_lm = glance(mod_lm) |> transmute(R2 = r.squared, R2_ajustado = adj.r.squared, RSE = sigma),
       or = tidy(mod_glm, exponentiate = TRUE, conf.int = TRUE),
       lrt = drop1(mod_glm, test = "LRT") |> as_tibble(rownames = "preditor") |>
         filter(preditor != "<none>") |> select(preditor, p.value = `Pr(>Chi)`),
       diag_lm = diag_lm, resumo_diag = resumo_diag, tab_resid_k = tab_resid_k,
       vif_lm = check_collinearity(mod_lm) |> as_tibble() |> select(Term, VIF),
       vif_glm = check_collinearity(mod_glm) |> as_tibble() |> select(Term, VIF),
       top_influentes = diag_lm |> slice_max(.cooksd, n = 3),
       perfis = perfis, tab_perfis = tab_perfis,
       matriz = matriz, metricas = metricas,
       roc_teste = curva_roc(teste_pred$.pred_sim, teste_pred$eleito == "sim"),
       roc_cv = curva_roc(oof_final$.pred_sim, oof_final$eleito == "sim"))
}

# Construtor de perfis (mesmos níveis de fator da base) ----------------------
perfil <- function(base, cenario, ...) {
  v <- list(...)
  out <- tibble(cenario = cenario)
  for (nm in names(v)) {
    out[[nm]] <- if (is.factor(base[[nm]])) factor(v[[nm]], levels = levels(base[[nm]])) else v[[nm]]
  }
  out |> mutate(log10_patrimonio = log10(valor_declarado + 1))
}

# =====================================================================
# PREFEITOS
# =====================================================================
bp <- bases$prefeitos
x_pref <- ~ log10_patrimonio + escolaridade + genero + idade + cor_raca + agremiacao + n_concorrentes

formulas_lm_pref <- list(
  Inicial    = pct_votos ~ log10_patrimonio + escolaridade + genero,
  Ampliado   = update(x_pref, pct_votos ~ .),
  Modificado = update(x_pref, pct_votos ~ . + I(100 / n_concorrentes)),
  `Modificado + reeleição` = update(x_pref, pct_votos ~ . + I(100 / n_concorrentes) + reeleicao)
)
formulas_glm_pref <- list(
  Simples  = eleito ~ log10_patrimonio,
  `Múltiplo` = update(x_pref, eleito ~ .),
  `Múltiplo + reeleição` = update(x_pref, eleito ~ . + reeleicao)
)

ref_pref <- list(genero = "Masculino", idade = 50, escolaridade = "Superior completo",
                 cor_raca = "Branca", agremiacao = "Coligação", reeleicao = "Não",
                 valor_declarado = 3e5, n_concorrentes = 3)
var_pref <- function(cenario, ...) do.call(perfil, c(list(bp, cenario), modifyList(ref_pref, list(...))))
perfis_pref <- bind_rows(
  var_pref("Perfil de referência"),
  var_pref("Busca a reeleição", reeleicao = "Sim"),
  var_pref("Concorre por partido isolado", agremiacao = "Partido isolado"),
  var_pref("Patrimônio 10 vezes maior", valor_declarado = 3e6),
  var_pref("Candidata mulher", genero = "Feminino"),
  var_pref("Cinco candidatos no município", n_concorrentes = 5)
)

pref <- modelar(bp, formulas_lm_pref, formulas_glm_pref, perfis_pref)

# =====================================================================
# VEREADORES
# =====================================================================
bv <- bases$vereadores
x_ver <- ~ log10_patrimonio + escolaridade + genero + idade + cor_raca + agremiacao +
  reeleicao + concorrentes_100 + vagas + tam_lista

formulas_lm_ver <- list(
  Inicial    = log10_pct ~ log10_patrimonio + escolaridade + genero,
  Ampliado   = update(x_ver, log10_pct ~ .),
  Modificado = update(x_ver, log10_pct ~ . + log10(n_concorrentes))
)
formulas_glm_ver <- list(
  Simples  = eleito ~ log10_patrimonio,
  `Múltiplo` = update(x_ver, eleito ~ .)
)

# Município e lista típicos: medianas da base
mun_tipico <- bv |> distinct(NM_UE, n_concorrentes, vagas) |>
  summarise(k = round(median(n_concorrentes)), vagas = round(median(vagas)))
lista_tipica <- round(median(bv$tam_lista))
ref_ver <- list(genero = "Masculino", idade = 45, escolaridade = "Médio completo",
                cor_raca = "Branca", agremiacao = "Partido isolado", reeleicao = "Não",
                valor_declarado = 1e5, n_concorrentes = mun_tipico$k,
                concorrentes_100 = mun_tipico$k / 100, vagas = mun_tipico$vagas,
                tam_lista = lista_tipica)
var_ver <- function(cenario, ...) do.call(perfil, c(list(bv, cenario), modifyList(ref_ver, list(...))))
perfis_ver <- bind_rows(
  var_ver("Perfil de referência"),
  var_ver("Busca a reeleição", reeleicao = "Sim"),
  var_ver("Concorre por federação", agremiacao = "Federação"),
  var_ver("Patrimônio 10 vezes maior", valor_declarado = 1e6),
  var_ver("Candidata mulher", genero = "Feminino"),
  var_ver("Superior completo", escolaridade = "Superior completo")
)

faixas_k <- function(k) cut(k, c(0, 30, 60, 100, 200, Inf),
                            labels = c("Até 30", "31 a 60", "61 a 100", "101 a 200", "Mais de 200"))

ver <- modelar(bv, formulas_lm_ver, formulas_glm_ver, perfis_ver, grupo_k = faixas_k)
