# ============================================================
# 00_setup.R - configuracao comum a todos os scripts
# Localiza o projeto, instala/carrega pacotes e define as funcoes
# reutilizadas (ETL, formatacao, gravacao e modelo de otimizacao).
# Nao precisa ser executado sozinho: cada script o carrega.
# ============================================================

if (!exists(".setup_ok")) {

# ---------- Etapas com mensagem clara de falha ----------
etapa <- function(nome, expr) {
  cat("\n>>>", nome, "\n")
  tryCatch(expr, error = function(e)
    stop(sprintf("FALHA na etapa '%s': %s", nome, conditionMessage(e)), call. = FALSE))
  invisible(TRUE)
}

# ---------- 1. Localizar a pasta do projeto ----------
etapa("Localizar a pasta do projeto", {
  raiz_valida <- function(p) dir.exists(file.path(p, "dados")) && dir.exists(file.path(p, "scripts"))
  subir <- function(p) {
    if (length(p) != 1 || is.na(p) || !nzchar(p)) return(character())
    p <- normalizePath(path.expand(p), winslash = "/", mustWork = FALSE); out <- p
    for (i in 1:12) { pai <- dirname(p); if (identical(pai, p)) break; p <- pai; out <- c(out, p) }
    out
  }
  partidas <- character()
  for (q in rev(sys.frames())) {                                  # source("...")
    of <- tryCatch(q$ofile, error = function(e) NULL)
    if (is.character(of) && length(of) == 1 && nzchar(of)) partidas <- c(partidas, dirname(of))
  }
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)        # Rscript arquivo.R
  if (length(arg)) partidas <- c(partidas, dirname(sub("^--file=", "", arg[1])))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ctx <- tryCatch(rstudioapi::getActiveDocumentContext()$path, error = function(e) "")
    if (length(ctx) == 1 && nzchar(ctx)) partidas <- c(partidas, dirname(ctx))
  }
  partidas <- c(partidas, getwd())
  pasta_projeto <- Find(raiz_valida, unique(unlist(lapply(partidas, subir))))
  if (is.null(pasta_projeto) && interactive()) {
    message("Selecione qualquer arquivo dentro da pasta 'dados' do projeto.")
    pasta_projeto <- Find(raiz_valida, subir(dirname(tryCatch(file.choose(), error = function(e) ""))))
  }
  if (is.null(pasta_projeto)) stop("pasta do projeto (com 'dados/' e 'scripts/') nao encontrada")
  pasta_projeto <- normalizePath(pasta_projeto, winslash = "/")
  setwd(pasta_projeto)
  pasta_raw <- file.path(pasta_projeto, "dados", "raw")
  pasta_saida <- file.path(pasta_projeto, "dados", "processed")
  dir.create(pasta_raw, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  cat("Projeto:", pasta_projeto, "\n")
})

# ---------- 2. Pacotes ----------
etapa("Instalar/carregar pacotes", {
  pacotes <- c("ggplot2", "lpSolve", "arrow", "httr2", "xml2", "readxl")
  falta <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(falta)) {
    repos <- getOption("repos")
    if (is.null(repos) || !"CRAN" %in% names(repos) || repos[["CRAN"]] == "@CRAN@")
      options(repos = c(CRAN = "https://cloud.r-project.org"))
    message("Instalando: ", paste(falta, collapse = ", "), " (requer internet na 1a vez).")
    install.packages(falta)
  }
  ainda <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(ainda)) stop("nao foi possivel instalar: ", paste(ainda, collapse = ", "))
  suppressPackageStartupMessages({ library(ggplot2); library(lpSolve) })
})

# ---------- 3. Constantes ----------
ANOS_SOD <- 2021:2025            # analise salarial
ANOS_PAINEL <- 2021:2024         # periodo comum com o DIEESE
UFS_VALIDAS <- c("AC", "AL", "AP", "AM", "BA", "CE", "DF", "ES", "GO", "MA", "MT", "MS", "MG",
                 "PA", "PB", "PR", "PE", "PI", "RJ", "RN", "RS", "RO", "RR", "SC", "SP", "SE", "TO")
CAPITAIS_UF <- c("brasilia" = "DF", "campo grande" = "MS", "cuiaba" = "MT", "goiania" = "GO",
  "belo horizonte" = "MG", "rio de janeiro" = "RJ", "sao paulo" = "SP", "vitoria" = "ES",
  "curitiba" = "PR", "florianopolis" = "SC", "porto alegre" = "RS", "belem" = "PA",
  "boa vista" = "RR", "macapa" = "AP", "manaus" = "AM", "palmas" = "TO", "porto velho" = "RO",
  "rio branco" = "AC", "aracaju" = "SE", "fortaleza" = "CE", "joao pessoa" = "PB", "maceio" = "AL",
  "natal" = "RN", "recife" = "PE", "salvador" = "BA", "sao luis" = "MA", "teresina" = "PI")
CORES <- c(exato = "#257de0", heuristico = "#f47230", terceiro = "#00b894",
           aumento = "#2E8B57", reducao = "#C0392B")

# Parametros do modelo (enunciado do problema)
MODELO <- list(ano_ref = 2024, n_contratar = 20, min_ufs = 3, limite_pct = 0.10, piso = 6763.92)

# ---------- 4. Funcoes de ETL e formatacao ----------
# Faixa salarial -> valor (ponto medio; faixas abertas = o proprio limite).
# Corrige 2 erros de digitacao da fonte sobre os NUMEROS extraidos:
#   2025 "R$ 25.001 a R$ 3000" -> 30.000 ; 2023 "R$ 101 a R$ 2.000" -> 1.001
faixa_para_valor <- function(faixa) {
  niveis <- unique(faixa)
  valor <- vapply(niveis, function(f) {
    if (is.na(f) || trimws(f) == "") return(NA_real_)
    n <- as.numeric(gsub("\\.", "", regmatches(f, gregexpr("[0-9.]+", f))[[1]]))
    if (length(n) == 0) return(NA_real_)
    if (length(n) >= 2) {
      if (n[1] == 25001 && n[2] == 3000) n[2] <- 30000
      if (n[1] == 101 && n[2] == 2000) n[1] <- 1001
      return(mean(n[1:2]))
    }
    n[1]
  }, numeric(1), USE.NAMES = FALSE)
  valor[match(faixa, niveis)]
}
stopifnot(isTRUE(all.equal(
  faixa_para_valor(c("Menos de R$ 1.000/mês", "de R$ 4.001/mês a R$ 6.000/mês", "Acima de R$ 40.001/mês",
                     "de R$ 25.001/mês a R$ 3000/mês", "de R$ 101/mês a R$ 2.000/mês", "", NA)),
  c(1000, 5000.5, 40001, 27500.5, 1500.5, NA, NA))))

chave_cidade <- function(x) {         # remove acentos de forma portavel (Win/macOS/Linux)
  x <- iconv(trimws(as.character(x)), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z ]", "", tolower(x))
}
var_pct <- function(final, inicial) (final / inicial - 1) * 100
var_seq <- function(x) c(NA, diff(x) / x[-length(x)] * 100)
fmt_br <- function(x, dig = 2) formatC(x, format = "f", digits = dig, big.mark = ".", decimal.mark = ",")
fmt_pct <- function(x, dig = 2) paste0(fmt_br(x, dig), "%")

salvar_csv <- function(df, nome) {
  write.csv(df, file.path(pasta_saida, nome), row.names = FALSE, fileEncoding = "UTF-8")
  invisible(nome)
}
ler_csv <- function(nome) read.csv(file.path(pasta_saida, nome), encoding = "UTF-8", check.names = FALSE)
salvar_png <- function(grafico, nome, largura = 10, altura = 6) {
  if (interactive()) print(grafico)
  ggsave(file.path(pasta_saida, nome), grafico, width = largura, height = altura, dpi = 300)
  invisible(nome)
}
exigir <- function(...) {             # confere se as etapas anteriores ja geraram os arquivos
  f <- c(...); f <- f[!file.exists(f)]
  if (length(f)) stop("execute antes as etapas anteriores; faltam: ", paste(basename(f), collapse = ", "))
}

# ---------- 5. Modelo de otimizacao (usado pelos scripts 05 e 06) ----------
# Instancia: UFs do ano de referencia com capital no DIEESE e limite >= 1.
montar_instancia <- function(base_integrada, limite_pct = MODELO$limite_pct, piso = MODELO$piso,
                             ano = MODELO$ano_ref) {
  p <- base_integrada[base_integrada$ano == ano,
                      c("uf", "cidade", "respondentes", "salario_tipico", "cesta_media")]
  p$salario_contratacao <- pmax(p$salario_tipico, piso)        # c_i  (custo)
  p$ajustado_piso <- p$salario_tipico < piso
  p$cestas_por_profissional <- p$salario_contratacao / p$cesta_media   # b_i (beneficio)
  p$limite_contratacao <- floor(limite_pct * p$respondentes)  # u_i  (capacidade)
  p <- p[p$limite_contratacao >= 1, ]
  rownames(p) <- NULL
  p
}
# Hipotese de modelagem: orcamento-base = N x media dos c_i ponderada pelos respondentes
orcamento_base <- function(p, n = MODELO$n_contratar) n * weighted.mean(p$salario_contratacao, p$respondentes)

# Confere TODAS as restricoes de uma solucao x (independente do metodo que a gerou)
validar_solucao <- function(x, p, orcamento, n = MODELO$n_contratar, min_ufs = MODELO$min_ufs,
                            piso = MODELO$piso) {
  if (any(is.na(x))) return(c(solucao = FALSE))
  c(inteiro_nao_negativo = all(x >= 0 & abs(x - round(x)) < 1e-9),
    total_igual_n = sum(x) == n,
    orcamento = sum(x * p$salario_contratacao) <= orcamento + 1e-6,
    limite_por_uf = all(x <= p$limite_contratacao),
    minimo_ufs = sum(x > 0) >= min_ufs,
    piso = all(p$salario_contratacao[x > 0] >= piso))
}

# Metodo exato: MILP com lpSolve (branch-and-bound)
resolver_exato <- function(p, orcamento, n = MODELO$n_contratar, min_ufs = MODELO$min_ufs) {
  k <- nrow(p); I <- diag(k)
  A <- rbind(c(rep(1, k), rep(0, k)),                          # sum x_i = N
             c(p$salario_contratacao, rep(0, k)),              # sum c_i x_i <= B
             cbind(I, -diag(p$limite_contratacao, k)),         # x_i <= u_i y_i
             cbind(-I, I),                                     # y_i <= x_i
             c(rep(0, k), rep(1, k)))                          # sum y_i >= m
  dirs <- c("=", "<=", rep("<=", 2 * k), ">=")
  rhs <- c(n, orcamento, rep(0, 2 * k), min_ufs)
  t0 <- proc.time()[["elapsed"]]
  s <- lp("max", c(p$cestas_por_profissional, rep(0, k)), A, dirs, rhs,
          int.vec = 1:k, binary.vec = (k + 1):(2 * k))
  tempo <- proc.time()[["elapsed"]] - t0
  x <- if (s$status == 0) round(s$solution[1:k]) else rep(NA_real_, k)
  list(metodo = "Exato (lpSolve MILP)", status = s$status, x = x, tempo = tempo,
       objetivo = if (s$status == 0) sum(x * p$cestas_por_profissional) else NA_real_)
}

# Metodo heuristico: construcao gulosa + busca local (transferencias de 1 vaga)
resolver_heuristico <- function(p, orcamento, n = MODELO$n_contratar, min_ufs = MODELO$min_ufs) {
  t0 <- proc.time()[["elapsed"]]
  b <- p$cestas_por_profissional; cst <- p$salario_contratacao; u <- p$limite_contratacao
  k <- nrow(p); x <- rep(0, k)
  # menor custo possivel para completar 'falta' vagas com a capacidade livre
  custo_minimo <- function(x, falta) {
    if (falta <= 0) return(0)
    livre <- u - x; o <- order(cst); total <- 0
    for (i in o) { q <- min(livre[i], falta); total <- total + q * cst[i]; falta <- falta - q
                   if (falta == 0) break }
    if (falta > 0) Inf else total
  }
  pode <- function(x, i) {             # adicionar 1 em i ainda deixa o problema completavel?
    if (x[i] >= u[i]) return(FALSE)
    x[i] <- x[i] + 1
    gasto <- sum(x * cst)
    gasto + custo_minimo(x, n - sum(x)) <= orcamento + 1e-6
  }
  ordem <- order(-b, cst)              # regra gulosa: mais cestas por profissional primeiro
  # Fase 1: abrir as 'min_ufs' melhores UFs que mantenham a viabilidade
  for (i in ordem) { if (sum(x > 0) >= min_ufs) break; if (pode(x, i)) x[i] <- 1 }
  # Fase 2: preencher vaga a vaga pela melhor UF ainda viavel
  while (sum(x) < n) {
    cand <- Filter(function(i) pode(x, i), ordem)
    if (!length(cand)) break
    x[cand[1]] <- x[cand[1]] + 1
  }
  # Busca local: melhor transferencia de 1 profissional da UF a para a UF b
  if (sum(x) == n) repeat {
    melhor <- 0; mv <- NULL; gasto <- sum(x * cst)
    for (a in which(x > 0)) for (bb in which(x < u)) {
      if (a == bb) next
      ganho <- b[bb] - b[a]
      if (ganho <= melhor + 1e-12) next
      if (gasto - cst[a] + cst[bb] > orcamento + 1e-6) next
      if (x[a] == 1 && x[bb] > 0 && sum(x > 0) - 1 < min_ufs) next
      melhor <- ganho; mv <- c(a, bb)
    }
    if (is.null(mv)) break
    x[mv[1]] <- x[mv[1]] - 1; x[mv[2]] <- x[mv[2]] + 1
  }
  tempo <- proc.time()[["elapsed"]] - t0
  ok <- all(validar_solucao(x, p, orcamento, n, min_ufs))
  list(metodo = "Heuristico (guloso + busca local)", status = if (ok) 0 else 2,
       x = if (ok) x else rep(NA_real_, k), tempo = tempo,
       objetivo = if (ok) sum(x * b) else NA_real_)
}

# Tempo medio de varias repeticoes (os metodos rodam em milissegundos)
cronometrar <- function(f, reps = 30) {
  t0 <- proc.time()[["elapsed"]]; for (i in seq_len(reps)) f()
  (proc.time()[["elapsed"]] - t0) / reps * 1000
}
alocacao_txt <- function(x, p) if (any(is.na(x))) "sem solucao viavel" else
  paste0(p$uf[x > 0], "=", x[x > 0], collapse = "; ")
status_txt <- function(s) switch(as.character(s), "0" = "otimo/viavel", "2" = "inviavel",
                                 "3" = "ilimitado", paste("codigo", s))

.setup_ok <- TRUE
}
