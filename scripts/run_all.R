# ============================================================
# run_all.R - executa o projeto inteiro, da coleta ao relatorio.
# No RStudio: abra este arquivo e clique em "Source".
# No terminal: Rscript scripts/run_all.R
# ============================================================
inicio <- Sys.time()
local({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  d <- c(tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NULL),
         if (length(a)) dirname(sub("^--file=", "", a[1])),
         if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
           dirname(rstudioapi::getActiveDocumentContext()$path), "scripts", ".")
  f <- file.path(d, "00_setup.R"); f <- f[file.exists(f)]
  if (!length(f)) stop("00_setup.R nao encontrado. Abra o projeto pela pasta principal.")
  source(f[1])
})

scripts <- c("01_coleta_state_of_data.R", "02_consolida_state_of_data_parquet.R", "03_coleta_dieese.R",
             "04_etl_integracao_analises.R", "05_otimizacao_exata.R",
             "06_heuristica_comparacao_sensibilidade.R")
for (s in scripts) {
  cat("\n==========", s, "==========")
  source(file.path(pasta_projeto, "scripts", s), encoding = "UTF-8")
}

# Relatorio: docs/relatorio.qmd -> docs/relatorio.pdf (requer Quarto + TinyTeX)
etapa("07. Renderizar o relatorio (Quarto)", {
  qmd <- file.path(pasta_projeto, "docs", "relatorio.qmd")
  quarto_bin <- Sys.which("quarto")
  if (requireNamespace("quarto", quietly = TRUE)) {
    quarto::quarto_render(qmd)
  } else if (nzchar(quarto_bin)) {
    status <- system2(quarto_bin, c("render", shQuote(qmd)))
    if (status != 0) stop("quarto render retornou erro ", status)
  } else {
    message("Quarto nao encontrado: os dados e graficos foram gerados, mas o PDF nao.\n",
            "Abra docs/relatorio.qmd no RStudio e clique em 'Render', ou instale o pacote 'quarto'.")
  }
})

r <- ler_csv("resumo_otimizacao.csv")
cat("\n================ RESUMO FINAL ================\n",
    "Otimo (cenario-base): ", r$valor[r$indicador == "Alocacao"], " | ",
    r$valor[r$indicador == "Total de cestas"], " cestas\n",
    sprintf("Tempo total: %.1f s\n", as.numeric(difftime(Sys.time(), inicio, units = "secs"))),
    "Saidas em: ", pasta_saida, "\n==============================================\n", sep = "")
