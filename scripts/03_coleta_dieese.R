# ============================================================
# 03_coleta_dieese.R - BASE 2: DIEESE, Pesquisa Nacional da Cesta Basica
# Coleta programatica (web scraping) da consulta publica do DIEESE:
#   https://www.dieese.org.br/cesta/produto  (POST do formulario)
#   produto = Total da Cesta | tipo = Gasto mensal | todas as cidades | 01/2021 a 12/2024
# Saidas em dados/raw: o HTML bruto (snapshot datado) e a tabela larga em CSV.
# Se o site estiver fora do ar, reutiliza o ultimo snapshot salvo (com aviso).
# Se existir a planilha distribuida em aula (.xls), compara os valores.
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

URL_DIEESE <- "https://www.dieese.org.br/cesta/produto"
PARAMETROS_DIEESE <- list(farinha = "true", produtos = "1", tipoDado = "5", cidades = "0",
                          dataInicial = "012021", dataFinal = "122024")
arq_html <- file.path(pasta_raw, "dieese_cesta_total_2021_2024.html")
arq_csv <- file.path(pasta_raw, "dieese_cesta_total_2021_2024.csv")

# Converte a tabela HTML <table id="dados"> em data.frame largo (mes_ano x cidades)
html_para_tabela <- function(texto_html) {
  doc <- xml2::read_html(texto_html)
  tab <- xml2::xml_find_first(doc, "//table[@id='dados']")
  if (inherits(tab, "xml_missing")) stop("tabela 'dados' nao encontrada no HTML do DIEESE")
  cab <- trimws(xml2::xml_text(xml2::xml_find_all(tab, ".//thead//th")))
  linhas <- xml2::xml_find_all(tab, ".//tbody/tr")
  m <- t(vapply(linhas, function(r) trimws(xml2::xml_text(xml2::xml_find_all(r, "./td"))),
                character(length(cab))))
  num <- function(v) suppressWarnings(as.numeric(gsub(",", ".", gsub("\\.", "", v))))  # "1.234,56"
  out <- data.frame(mes_ano = m[, 1], lapply(as.data.frame(m[, -1]), num), check.names = FALSE)
  names(out)[-1] <- cab[-1]
  out[grepl("^[0-9]{2}-[0-9]{4}$", out$mes_ano), ]
}

etapa("03. Coleta DIEESE (web scraping)", {
  html <- tryCatch({
    resp <- httr2::request(URL_DIEESE) |>
      httr2::req_body_form(!!!PARAMETROS_DIEESE) |>
      httr2::req_user_agent("Projeto academico CEUB (R/httr2)") |>
      httr2::req_timeout(90) |> httr2::req_retry(max_tries = 3) |> httr2::req_perform()
    txt <- httr2::resp_body_string(resp)
    writeLines(txt, arq_html, useBytes = TRUE)
    writeLines(c(paste("url:", URL_DIEESE),
                 paste("parametros:", paste(names(PARAMETROS_DIEESE), PARAMETROS_DIEESE, sep = "=", collapse = "&")),
                 paste("coletado_em:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))),
               file.path(pasta_raw, "dieese_coleta_metadados.txt"))
    cat("Coleta on-line concluida.\n")
    txt
  }, error = function(e) {
    if (!file.exists(arq_html)) stop("site do DIEESE indisponivel e nao ha snapshot salvo: ", conditionMessage(e))
    warning("DIEESE indisponivel (", conditionMessage(e), "). Usando o snapshot salvo em dados/raw.")
    paste(readLines(arq_html, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  })

  dieese_largo <- html_para_tabela(html)
  if (nrow(dieese_largo) != 48) stop("esperados 48 meses (2021-2024); vieram ", nrow(dieese_largo))
  write.csv(dieese_largo, arq_csv, row.names = FALSE, fileEncoding = "UTF-8")
  sp <- dieese_largo[dieese_largo$mes_ano == "01-2021", "São Paulo"]
  if (!isTRUE(abs(sp - 654.15) < 0.01)) warning("Sao Paulo 01-2021 diferente de R$ 654,15")
  cat(sprintf("Tabela DIEESE: %d meses x %d cidades | celulas vazias: %d\n",
              nrow(dieese_largo), ncol(dieese_largo) - 1, sum(is.na(dieese_largo[-1]))))

  # Conferencia com a planilha da aula (se existir): registra cada diferenca
  xls <- file.path(pasta_raw, "dieese_cesta_basica_2021_2024.xls")
  if (file.exists(xls)) {
    x <- as.data.frame(readxl::read_excel(xls, skip = 1, .name_repair = "unique_quiet"))
    x <- x[grepl("^[0-9]{2}-[0-9]{4}$", x[[1]]), ]
    cid <- intersect(names(dieese_largo)[-1], names(x)[-1])
    W <- as.matrix(dieese_largo[cid]); X <- sapply(x[cid], function(v) suppressWarnings(as.numeric(v)))
    dif <- which(abs(W - X) > 0.005 | xor(is.na(W), is.na(X)), arr.ind = TRUE)
    comp <- data.frame(mes_ano = dieese_largo$mes_ano[dif[, 1]], cidade = cid[dif[, 2]],
                       valor_web = W[dif], valor_xls_aula = X[dif])
    comp$diferenca_pct <- var_pct(comp$valor_web, comp$valor_xls_aula)
    salvar_csv(comp, "validacao_dieese_web_vs_xls_aula.csv")
    cat(sprintf("Comparacao com o .xls da aula: %d de %d celulas iguais; %d diferentes (%s)\n",
                sum(!is.na(W)) - nrow(comp), sum(!is.na(W)), nrow(comp),
                if (nrow(comp)) paste(unique(comp$cidade), collapse = ", ") else "nenhuma"))
  }
})
