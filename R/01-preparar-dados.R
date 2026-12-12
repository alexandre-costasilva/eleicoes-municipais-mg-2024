################### Check-in 4 ###################
# Introdução à Ciência de Dados | 2026           #
# Eleições Municipais 2024                       #
# Grupo 3 | Alexandre, Aroldo, Pedro e Sâmara    #
##################################################

# 01 - Da base bruta às bases de modelagem (prefeitos e vereadores, MG, 2024)
#
# Lê os quatro arquivos do TSE em dados/brutos/, combina candidatos, bens,
# informações complementares e votação pela chave SQ_CANDIDATO, aplica as
# exclusões e salva em dados/processados/bases_modelagem.rds:
#   $prefeitos, $vereadores            bases de modelagem (um registro por candidato)
#   $fluxo_prefeitos, $fluxo_vereadores tabelas de fluxo da base bruta à de modelagem
#   $excluidos_bens_vereadores          perfil dos vereadores excluídos por bens sem registro
#   $n_bruto                            registros do arquivo de candidaturas
#
# O relatório (relatorio.qmd) chama este script com source( ) quando o
# arquivo processado não existe. Também pode ser rodado sozinho, com o
# projeto aberto: source("R/01-preparar-dados.R")

suppressPackageStartupMessages(library(tidyverse))

pasta_brutos <- file.path("dados", "brutos")
arquivos <- c(cand = "consulta_cand_2024_MG.csv",
              comp = "consulta_cand_complementar_2024_MG.csv",
              bens = "bem_candidato_2024_MG.csv",
              voto = "votacao_candidato_munzona_2024_MG.csv")
faltam <- arquivos[!file.exists(file.path(pasta_brutos, arquivos))]
if (length(faltam) > 0)
  stop("Arquivos do TSE ausentes em dados/brutos/: ", paste(faltam, collapse = ", "),
       ". Rode source(\"R/00-baixar-dados.R\") para baixá-los.")

ler_tse <- function(arquivo) {
  read.csv(file.path(pasta_brutos, arquivo), sep = ";", fileEncoding = "latin1",
           stringsAsFactors = FALSE)
}
eh_ordinaria <- function(x) str_to_upper(x) == "ELEIÇÃO ORDINÁRIA"
calc_idade <- function(dt) {
  idade <- as.integer(lubridate::interval(lubridate::dmy(dt), lubridate::dmy("06/10/2024")) /
                        lubridate::years(1))
  if_else(idade > 120 | idade < 18, NA_integer_, idade)       # erro de cadastro
}

candidatos_tse <- ler_tse(arquivos[["cand"]])
votacao_tse    <- ler_tse(arquivos[["voto"]])
complementar   <- ler_tse(arquivos[["comp"]]) |>
  distinct(SQ_CANDIDATO, .keep_all = TRUE) |>
  select(SQ_CANDIDATO, ST_DECLARAR_BENS, ST_REELEICAO)

# Patrimônio declarado: soma dos bens por candidato
bens_soma <- ler_tse(arquivos[["bens"]]) |>
  filter(eh_ordinaria(NM_TIPO_ELEICAO)) |>
  mutate(VR_BEM_CANDIDATO = as.numeric(gsub(",", ".", VR_BEM_CANDIDATO))) |>
  group_by(SQ_CANDIDATO) |>
  summarise(valor_bens = sum(VR_BEM_CANDIDATO, na.rm = TRUE), .groups = "drop")
maior_soma_bens <- max(bens_soma$valor_bens, na.rm = TRUE)   # citado no relatório
patrimonio <- bens_soma |>
  # Somas acima de R$ 1 bilhão são erro de cadastro (devolutiva do Check-in #2)
  mutate(valor_bens = if_else(valor_bens > 1e9, NA_real_, valor_bens))

# Votos nominais válidos no 1º turno, somados entre as zonas
votos_1t <- function(cargo) {
  votacao_tse |>
    filter(eh_ordinaria(NM_TIPO_ELEICAO), DS_CARGO == cargo, NR_TURNO == 1) |>
    group_by(SQ_CANDIDATO) |>
    summarise(votos_nominais = sum(QT_VOTOS_NOMINAIS, na.rm = TRUE),
              total_votos    = sum(QT_VOTOS_NOMINAIS_VALIDOS, na.rm = TRUE),
              .groups = "drop")
}

# Patrimônio (zero se declarou não possuir bens; ausente se declarou ter bens sem registro)
juntar_bens <- function(df) {
  df |>
    left_join(patrimonio, by = "SQ_CANDIDATO") |>
    left_join(complementar, by = "SQ_CANDIDATO") |>
    mutate(valor_declarado = case_when(
      !is.na(valor_bens)        ~ valor_bens,
      ST_DECLARAR_BENS %in% "N" ~ 0,
      TRUE                      ~ NA_real_))
}

# Variáveis comuns aos dois cargos
preparar_variaveis <- function(df, niveis_agremiacao) {
  df |>
    mutate(
      eleito = factor(if_else(eleito_num == 1L, "sim", "nao"), levels = c("nao", "sim")),
      # +1 unidade em log10 = patrimônio 10 vezes maior; o +1 mantém quem tem R$ 0
      log10_patrimonio = log10(valor_declarado + 1),
      genero = fct_relevel(factor(str_to_sentence(DS_GENERO)), "Masculino"),
      escolaridade = case_when(
        DS_GRAU_INSTRUCAO == "SUPERIOR COMPLETO"       ~ "Superior completo",
        DS_GRAU_INSTRUCAO == "SUPERIOR INCOMPLETO"     ~ "Superior incompleto",
        DS_GRAU_INSTRUCAO == "ENSINO MÉDIO COMPLETO"   ~ "Médio completo",
        DS_GRAU_INSTRUCAO == "ENSINO MÉDIO INCOMPLETO" ~ "Médio incompleto",
        TRUE                                           ~ "Fundamental ou menos"),
      escolaridade = factor(escolaridade, levels = c(
        "Superior completo", "Superior incompleto", "Médio completo",
        "Médio incompleto", "Fundamental ou menos")),
      cor_raca = case_when(
        DS_COR_RACA == "BRANCA" ~ "Branca",
        DS_COR_RACA == "PARDA"  ~ "Parda",
        DS_COR_RACA == "PRETA"  ~ "Preta",
        TRUE                    ~ "Outras ou não informada"),   # amarela, indígena, sem informação
      cor_raca = factor(cor_raca, levels = c("Branca", "Parda", "Preta", "Outras ou não informada")),
      agremiacao = factor(
        recode(TP_AGREMIACAO, "COLIGAÇÃO" = "Coligação", "FEDERAÇÃO" = "Federação",
               "PARTIDO ISOLADO" = "Partido isolado"),
        levels = niveis_agremiacao),
      reeleicao = factor(if_else(ST_REELEICAO == "S", "Sim", "Não"), levels = c("Não", "Sim"))
    )
}

fluxo_tab <- function(etapas, restantes) {
  tibble(etapa = etapas, restantes = restantes) |>
    mutate(excluidas = c(NA, NA, -diff(restantes)[-1]), .after = etapa) |>
    mutate(excluidas = if_else(etapa == "Base de modelagem", NA_integer_, excluidas))
}

# =====================================================================
# PREFEITOS
# =====================================================================
prefeitos_tse <- candidatos_tse |>
  filter(eh_ordinaria(NM_TIPO_ELEICAO), DS_CARGO == "PREFEITO")

# Resultado final (após o 2º turno, onde houve); características do 1º turno
resultado_final <- prefeitos_tse |>
  group_by(SQ_CANDIDATO) |>
  summarise(eleito_num = as.integer(any(DS_SIT_TOT_TURNO == "ELEITO")), .groups = "drop")

municipios_2turno <- prefeitos_tse |> filter(NR_TURNO == 2) |> distinct(NM_UE) |> pull(NM_UE)

prefeitos_1t <- prefeitos_tse |>
  filter(NR_TURNO == 1) |>
  left_join(resultado_final, by = "SQ_CANDIDATO") |>
  mutate(idade = calc_idade(DT_NASCIMENTO))
stopifnot(!anyDuplicated(prefeitos_1t$SQ_CANDIDATO))

p_a <- prefeitos_1t |> filter(DS_SIT_TOT_TURNO != "#NULO")              # sem totalização
p_b <- p_a |> inner_join(votos_1t("Prefeito"), by = "SQ_CANDIDATO")     # sem votos na base
p_c <- p_b |> filter(!(votos_nominais > 0 & total_votos == 0))          # votos anulados

p_completa <- p_c |>
  juntar_bens() |>
  group_by(SG_UE) |>
  mutate(n_concorrentes  = n(),
         n_eleitos_mun   = sum(eleito_num),
         votos_municipio = sum(total_votos),
         pct_votos       = 100 * total_votos / votos_municipio) |>
  ungroup()

p_1 <- p_completa |> filter(n_concorrentes > 1)                         # sem disputa
p_2 <- p_1 |> filter(n_eleitos_mun == 1)                                # vencedor fora da base
p_3 <- p_2 |> filter(!is.na(valor_declarado))                           # bens sem registro
p_4 <- p_3 |> filter(!is.na(idade))                                     # idade inválida

etapas <- c(
  "Base original: todas as candidaturas de MG em 2024 (consulta_cand)",
  "Recorte: candidatos ao cargo em eleição ordinária (prefeito: 1º turno)",
  "Exclusão: candidatura sem votos totalizados (situação \"#NULO\")",
  "Exclusão: candidatura sem registro na base de votação",
  "Exclusão: todos os votos anulados pela Justiça Eleitoral",
  "Exclusão: município com candidato único (sem disputa)",
  "Exclusão: município cujo vencedor ficou fora da base",
  "Exclusão: declarou possuir bens, mas sem registro na base de bens",
  "Exclusão: data de nascimento inválida",
  "Base de modelagem")

fluxo_prefeitos <- fluxo_tab(etapas, c(nrow(candidatos_tse), nrow(prefeitos_1t), nrow(p_a),
                                       nrow(p_b), nrow(p_c), nrow(p_1), nrow(p_2), nrow(p_3),
                                       nrow(p_4), nrow(p_4)))

base_prefeitos <- p_4 |>
  preparar_variaveis(c("Coligação", "Federação", "Partido isolado")) |>
  select(SQ_CANDIDATO, NM_URNA_CANDIDATO, NM_UE, SG_PARTIDO, total_votos, pct_votos, eleito,
         valor_declarado, log10_patrimonio, idade, n_concorrentes,
         genero, escolaridade, cor_raca, agremiacao, reeleicao)
stopifnot(!anyNA(base_prefeitos))

# =====================================================================
# VEREADORES (eleição proporcional, turno único)
# =====================================================================
vereadores_tse <- candidatos_tse |>
  filter(eh_ordinaria(NM_TIPO_ELEICAO), DS_CARGO == "VEREADOR")
stopifnot(!anyDuplicated(vereadores_tse$SQ_CANDIDATO))

v_a <- vereadores_tse |> filter(DS_SIT_TOT_TURNO != "#NULO")
v_b <- v_a |> inner_join(votos_1t("Vereador"), by = "SQ_CANDIDATO")
v_c <- v_b |> filter(!(votos_nominais > 0 & total_votos == 0))

# "Lista": partido isolado ou federação, cujos votos somam para o quociente partidário
v_completa <- v_c |>
  juntar_bens() |>
  mutate(eleito_num = as.integer(DS_SIT_TOT_TURNO %in% c("ELEITO POR QP", "ELEITO POR MÉDIA")),
         idade = calc_idade(DT_NASCIMENTO),
         lista = if_else(TP_AGREMIACAO == "FEDERAÇÃO", NM_FEDERACAO, SG_PARTIDO)) |>
  group_by(SG_UE) |>
  mutate(n_concorrentes  = n(),
         n_eleitos_mun   = sum(eleito_num),   # vagas da câmara
         votos_municipio = sum(total_votos),
         pct_votos       = 100 * total_votos / votos_municipio) |>
  group_by(SG_UE, lista) |>
  mutate(tam_lista = n()) |>
  ungroup()

v_1 <- v_completa |> filter(n_concorrentes > 1)
v_2 <- v_1 |> filter(n_eleitos_mun >= 1)
v_3 <- v_2 |> filter(!is.na(valor_declarado))
v_4 <- v_3 |> filter(!is.na(idade))

fluxo_vereadores <- fluxo_tab(etapas, c(nrow(candidatos_tse), nrow(vereadores_tse), nrow(v_a),
                                        nrow(v_b), nrow(v_c), nrow(v_1), nrow(v_2), nrow(v_3),
                                        nrow(v_4), nrow(v_4)))

# Os excluídos por bens sem registro são diferentes dos mantidos?
excluidos_bens_vereadores <- v_2 |>
  mutate(grupo = if_else(is.na(valor_declarado), "Excluídos (bens sem registro)", "Mantidos")) |>
  group_by(grupo) |>
  summarise(n = n(), prop_eleitos = mean(eleito_num), mediana_votos = median(total_votos),
            prop_mulheres = mean(DS_GENERO == "FEMININO"),
            prop_reeleicao = mean(ST_REELEICAO == "S"), .groups = "drop")

base_vereadores <- v_4 |>
  mutate(vagas = n_eleitos_mun) |>
  preparar_variaveis(c("Partido isolado", "Federação")) |>
  mutate(
    # Resposta numérica em log10: 0 = 1% dos votos; −1 = 0,1%. O +1 voto evita log(0)
    log10_pct = log10(100 * (total_votos + 1) / votos_municipio),
    concorrentes_100 = n_concorrentes / 100) |>
  select(SQ_CANDIDATO, NM_URNA_CANDIDATO, NM_UE, SG_PARTIDO, total_votos, pct_votos, log10_pct,
         eleito, valor_declarado, log10_patrimonio, idade, n_concorrentes, concorrentes_100,
         vagas, tam_lista, genero, escolaridade, cor_raca, agremiacao, reeleicao)
stopifnot(!anyNA(base_vereadores))

# =====================================================================
dir.create(file.path("dados", "processados"), showWarnings = FALSE, recursive = TRUE)
saveRDS(list(prefeitos = base_prefeitos, vereadores = base_vereadores,
             fluxo_prefeitos = fluxo_prefeitos, fluxo_vereadores = fluxo_vereadores,
             excluidos_bens_vereadores = excluidos_bens_vereadores,
             n_bruto = nrow(candidatos_tse), maior_soma_bens = maior_soma_bens,
             municipios_2turno = municipios_2turno),
        file.path("dados", "processados", "bases_modelagem.rds"))
message("Bases salvas: ", nrow(base_prefeitos), " prefeitos e ",
        nrow(base_vereadores), " vereadores.")

rm(bens_soma, candidatos_tse, votacao_tse, complementar, patrimonio, prefeitos_tse, resultado_final,
   prefeitos_1t, p_a, p_b, p_c, p_completa, p_1, p_2, p_3, p_4,
   vereadores_tse, v_a, v_b, v_c, v_completa, v_1, v_2, v_3, v_4)
