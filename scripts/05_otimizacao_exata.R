# ============================================================
# 05_otimizacao_exata.R - METODO EXATO (programacao linear inteira mista)
# Pergunta: como distribuir 20 contratacoes de profissionais de dados entre
# as UFs para maximizar o total de cestas basicas que os salarios compram,
# respeitando orcamento, piso, limite de 10% dos respondentes e >= 3 UFs?
#   max  sum_i b_i x_i                     b_i = c_i / p_i
#   s.a. sum_i x_i = 20
#        sum_i c_i x_i <= B                c_i = max(salario_tipico_i, piso)
#        x_i <= u_i y_i                    u_i = floor(0,10 * respondentes_i)
#        y_i <= x_i
#        sum_i y_i >= 3
#        x_i inteiro >= 0, y_i binario
# Solver: lpSolve (branch-and-bound). Dados de 2024 (ultimo ano integrado).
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

etapa("05. Otimizacao exata (lpSolve)", {
  exigir(file.path(pasta_saida, "base_integrada_sod_dieese.csv"))
  base_integrada <- ler_csv("base_integrada_sod_dieese.csv")
  inst <- montar_instancia(base_integrada)
  B0 <- orcamento_base(inst)

  # Parametros do modelo com a origem de cada um
  salvar_csv(transform(inst, origem_salario = "State of Data 2024: 2.h_faixa_salarial -> media aparada 10% por 1.i.1_uf_onde_mora",
                       origem_cesta = "DIEESE: Total da Cesta, gasto mensal, media de 2024 da capital"),
             "parametros_modelo_2024.csv")

  sol <- resolver_exato(inst, B0)
  if (sol$status != 0) stop("cenario-base sem solucao otima: ", status_txt(sol$status))
  chk <- validar_solucao(sol$x, inst, B0)
  if (!all(chk)) stop("solucao viola: ", paste(names(chk)[!chk], collapse = ", "))

  res <- transform(inst, contratados = sol$x, custo_mensal = sol$x * salario_contratacao,
                   cestas_totais = sol$x * cestas_por_profissional)
  res <- res[order(-res$contratados, -res$cestas_por_profissional), ]
  salvar_csv(res, "resultado_otimizacao_contratacoes.csv")

  custo <- sum(sol$x * inst$salario_contratacao)
  salvar_csv(data.frame(indicador = c(
      "Ano de referencia", "Profissionais contratados", "Minimo de UFs", "Limite por UF (% respondentes)",
      "Piso salarial (R$)", "UFs elegiveis (limite >= 1)", "UFs elegiveis ajustadas ao piso",
      "Orcamento-base (R$/mes) - hipotese: 20 x media ponderada dos salarios ajustados",
      "Status do solver", "Total de cestas", "Custo mensal (R$)", "Folga do orcamento (R$)",
      "UFs na equipe", "Alocacao", "Restricoes conferidas"),
    valor = c(MODELO$ano_ref, MODELO$n_contratar, MODELO$min_ufs, MODELO$limite_pct * 100, MODELO$piso,
              nrow(inst), sum(inst$ajustado_piso), round(B0, 2), status_txt(sol$status),
              round(sol$objetivo, 4), round(custo, 2), round(B0 - custo, 2), sum(sol$x > 0),
              alocacao_txt(sol$x, inst), paste(names(chk), collapse = ", "))),
    "resumo_otimizacao.csv")
  cat(sprintf("Otimo: %.4f cestas | custo R$ %s de R$ %s | %s\n", sol$objetivo, fmt_br(custo),
              fmt_br(B0), alocacao_txt(sol$x, inst)))
})
