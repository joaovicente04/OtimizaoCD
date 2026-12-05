# ============================================================
# 02_consolida_state_of_data_parquet.R
# Harmoniza as 5 edicoes (cada uma tem nomes de colunas diferentes)
# e grava um unico arquivo: dados/processed/state_of_data_2021_2025.parquet
# Uma linha por respondente; nada e filtrado aqui (flag 'valido').
# ============================================================
if (!exists(".setup_ok")) local({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  d <- c(tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NULL),
         if (length(a)) dirname(sub("^--file=", "", a[1])),
         if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
           dirname(rstudioapi::getActiveDocumentContext()$path), "scripts", ".")
  f <- file.path(d, "00_setup.R"); f <- f[file.exists(f)]
  if (!length(f)) stop("00_setup.R nao encontrado. Abra o projeto pela pasta principal.")
  source(f[1])
})

# Dicionario de harmonizacao: variavel padronizada -> trecho do nome original
dic_antigo <- c(id = "('P0', 'id')", uf = "('P1_e_a ", faixa_salarial = "('P2_h ",
                cargo = "('P2_f ", nivel = "('P2_g ", experiencia = "('P2_i ")
dic_novo <- c(id = "0.a_token", uf = "1.i.1_uf_onde_mora", faixa_salarial = "2.h_faixa_salarial",
              cargo = "2.f_cargo_atual", nivel = "2.g_nivel",
              experiencia = "2.i_tempo_de_experiencia_em_dados")
DICIONARIO <- list("2021" = dic_antigo,
                   "2022" = replace(dic_antigo, "uf", "('P1_i_1 "),
                   "2023" = replace(dic_antigo, "uf", "('P1_i_1 "),
                   "2024" = dic_novo, "2025" = dic_novo)

ler_edicao <- function(ano) {
  arq <- file.path(pasta_raw, sprintf("State_of_data_%d.csv", ano))
  nomes <- names(read.csv(arq, nrows = 1, check.names = FALSE, encoding = "UTF-8"))
  col <- vapply(DICIONARIO[[as.character(ano)]], function(p) {
    achou <- nomes[startsWith(nomes, p)]
    if (length(achou) != 1) stop(sprintf("%d: '%s' encontrada %d vezes", ano, p, length(achou)))
    achou
  }, character(1))
  # le apenas as colunas do dicionario (bem mais rapido que ler todas)
  d <- read.csv(arq, check.names = FALSE, encoding = "UTF-8",
                colClasses = ifelse(nomes %in% col, "character", "NULL"))[col]
  names(d) <- names(col)
  d[] <- lapply(d, trimws)
  uf <- toupper(d$uf); uf[!uf %in% UFS_VALIDAS] <- NA       # vazias/invalidas -> NA
  data.frame(ano = as.integer(ano), id = d$id, uf_original = d$uf, uf = uf,
             faixa_salarial = d$faixa_salarial, salario_estimado = faixa_para_valor(d$faixa_salarial),
             cargo = d$cargo, nivel = d$nivel, experiencia = d$experiencia, stringsAsFactors = FALSE)
}

etapa("02. Consolidacao em parquet", {
  exigir(file.path(pasta_raw, sprintf("State_of_data_%d.csv", ANOS_SOD)))
  sod <- do.call(rbind, lapply(ANOS_SOD, ler_edicao))
  sod$valido <- !is.na(sod$uf) & !is.na(sod$salario_estimado)
  destino <- file.path(pasta_saida, "state_of_data_2021_2025.parquet")
  arrow::write_parquet(sod, destino)

  # Validacao: releitura e conferencia por edicao
  volta <- as.data.frame(arrow::read_parquet(destino))
  if (!identical(dim(volta), dim(sod))) stop("parquet relido com dimensoes diferentes")
  resumo <- do.call(rbind, lapply(split(volta, volta$ano), function(d) data.frame(
    ano = d$ano[1], respondentes = nrow(d), faixa_ausente = sum(is.na(d$salario_estimado)),
    uf_ausente_ou_invalida = sum(is.na(d$uf)), validos = sum(d$valido),
    ids_duplicados = sum(duplicated(d$id)))))
  salvar_csv(resumo, "resumo_consolidacao_state_of_data.csv")
  print(resumo, row.names = FALSE)
  cat(sprintf("Parquet: %d linhas x %d colunas (%.1f MB)\n", nrow(volta), ncol(volta),
              file.size(destino) / 1e6))
})
