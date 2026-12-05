# ============================================================
# 01_coleta_state_of_data.R - BASE 1: State of Data Brazil 2021-2025
# Garante que as 5 edicoes estejam em dados/raw e registra um
# manifesto de integridade (MD5, linhas, colunas, data da coleta).
#  - Fonte padrao: arquivos das edicoes distribuidos na disciplina
#    (dados/raw/State_of_data_AAAA.csv).
#  - Opcional: download pela API do Kaggle quando um arquivo falta e
#    existem as variaveis KAGGLE_USERNAME e KAGGLE_KEY (ver README).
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

# Datasets publicos do Kaggle (Data Hackers). So sao usados se o arquivo local faltar.
# Edicoes sem slug confirmado ficam NA: preencha se o grupo usar o download pelo Kaggle.
FONTES_KAGGLE <- c("2021" = "datahackers/state-of-data-2021", "2022" = NA, "2023" = NA,
                   "2024" = "datahackers/state-of-data-brazil-20242025", "2025" = NA)

baixar_kaggle <- function(ano, destino) {
  slug <- FONTES_KAGGLE[[as.character(ano)]]
  usuario <- Sys.getenv("KAGGLE_USERNAME"); chave <- Sys.getenv("KAGGLE_KEY")
  if (is.na(slug) || !nzchar(usuario) || !nzchar(chave)) return(FALSE)
  zip <- tempfile(fileext = ".zip")
  httr2::request(paste0("https://www.kaggle.com/api/v1/datasets/download/", slug)) |>
    httr2::req_auth_basic(usuario, chave) |> httr2::req_timeout(300) |>
    httr2::req_perform(path = zip)
  csvs <- utils::unzip(zip, list = TRUE)$Name
  csv <- csvs[grepl("\\.csv$", csvs, ignore.case = TRUE)][1]
  if (is.na(csv)) return(FALSE)
  utils::unzip(zip, files = csv, exdir = tempdir())
  file.copy(file.path(tempdir(), csv), destino, overwrite = TRUE)
}

etapa("01. Coleta State of Data 2021-2025", {
  arquivos <- file.path(pasta_raw, sprintf("State_of_data_%d.csv", ANOS_SOD))
  for (i in seq_along(ANOS_SOD)) if (!file.exists(arquivos[i])) {
    message("Arquivo ausente: ", basename(arquivos[i]), " - tentando a API do Kaggle...")
    ok <- tryCatch(baixar_kaggle(ANOS_SOD[i], arquivos[i]), error = function(e) FALSE)
    if (!isTRUE(ok)) stop("coloque ", basename(arquivos[i]), " em dados/raw ",
                          "(ou configure KAGGLE_USERNAME/KAGGLE_KEY e o slug da edicao)")
  }
  manifesto <- do.call(rbind, lapply(seq_along(ANOS_SOD), function(i) {
    cab <- names(read.csv(arquivos[i], nrows = 1, check.names = FALSE, encoding = "UTF-8"))
    n <- length(count.fields(arquivos[i], sep = ",", quote = "\"", blank.lines.skip = TRUE,
                             comment.char = ""))
    data.frame(ano = ANOS_SOD[i], arquivo = basename(arquivos[i]),
               bytes = file.size(arquivos[i]), md5 = unname(tools::md5sum(arquivos[i])),
               colunas = length(cab), registros_aprox = n - 1,
               verificado_em = format(Sys.time(), "%Y-%m-%d %H:%M"))
  }))
  write.csv(manifesto, file.path(pasta_raw, "manifesto_state_of_data.csv"), row.names = FALSE)
  print(manifesto[, c("ano", "arquivo", "colunas", "md5")], row.names = FALSE)
})
