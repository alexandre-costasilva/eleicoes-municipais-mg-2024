################### Check-in 4 ###################
# Introdução à Ciência de Dados | 2026           #
# Eleições Municipais 2024                       #
# Grupo 3 | Alexandre, Aroldo, Pedro e Sâmara    #
##################################################

# 00 - Download dos dados brutos (opcional)
#
# Os quatro arquivos do TSE já acompanham o projeto em dados/brutos/.
# Este script só é necessário se a pasta estiver vazia: ele baixa os
# arquivos nacionais do Portal de Dados Abertos do TSE e extrai apenas
# os de Minas Gerais. São cerca de 200 MB de download.
#
# Uso: abrir o projeto (checkin4-grupo-03.Rproj) e rodar
#   source("R/00-baixar-dados.R")

pasta_brutos <- file.path("dados", "brutos")
dir.create(pasta_brutos, showWarnings = FALSE, recursive = TRUE)

base_url <- "https://cdn.tse.jus.br/estatistica/sead/odsele"
conjuntos <- c("consulta_cand", "consulta_cand_complementar",
               "bem_candidato", "votacao_candidato_munzona")

options(timeout = max(1800, getOption("timeout")))

for (conj in conjuntos) {
  arquivo_mg <- paste0(conj, "_2024_MG.csv")
  destino    <- file.path(pasta_brutos, arquivo_mg)
  if (file.exists(destino)) {
    message(arquivo_mg, " já existe; download ignorado.")
    next
  }
  zip_tmp <- tempfile(fileext = ".zip")
  url <- sprintf("%s/%s/%s_2024.zip", base_url, conj, conj)
  message("Baixando ", url)
  download.file(url, zip_tmp, mode = "wb")
  unzip(zip_tmp, files = arquivo_mg, exdir = pasta_brutos)
  unlink(zip_tmp)
  stopifnot(file.exists(destino))
}

message("Dados brutos prontos em ", normalizePath(pasta_brutos))
