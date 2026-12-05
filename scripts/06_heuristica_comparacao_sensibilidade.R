# ============================================================
# 06_heuristica_comparacao_sensibilidade.R
# - Metodo heuristico: construcao gulosa (mais cestas por profissional
#   primeiro, com teste de completabilidade) + busca local (transferir 1
#   profissional entre UFs enquanto o objetivo melhorar).
# - Comparacao com o metodo exato: objetivo, gap, viabilidade, tempo, garantia.
# - Sensibilidade: orcamento (-10%/base/+10% e varredura 70%-120%),
#   minimo de UFs (3 a 8) e limite por UF (5% a 20% dos respondentes).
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

# Resolve um cenario pelos dois metodos e devolve uma linha por metodo
rodar_cenario <- function(grupo, cenario, p, B, min_ufs = MODELO$min_ufs, reps = 20) {
  ex <- resolver_exato(p, B, min_ufs = min_ufs)
  he <- resolver_heuristico(p, B, min_ufs = min_ufs)
  t_ex <- cronometrar(function() resolver_exato(p, B, min_ufs = min_ufs), reps)
  t_he <- cronometrar(function() resolver_heuristico(p, B, min_ufs = min_ufs), reps)
  linha <- function(s, tempo, garantia) {
    ok <- s$status == 0 && all(validar_solucao(s$x, p, B, min_ufs = min_ufs))
    data.frame(grupo = grupo, cenario = cenario, metodo = s$metodo, orcamento = B, min_ufs = min_ufs,
               ufs_elegiveis = nrow(p), viavel = ok, total_cestas = if (ok) s$objetivo else NA,
               custo_total = if (ok) sum(s$x * p$salario_contratacao) else NA,
               ufs_na_equipe = if (ok) sum(s$x > 0) else NA, alocacao = alocacao_txt(s$x, p),
               tempo_ms = tempo, garantia = garantia)
  }
  out <- rbind(linha(ex, t_ex, "otimo provado (branch-and-bound)"),
               linha(he, t_he, "nenhuma (pode parar em otimo local)"))
  out$gap_pct <- if (out$viavel[1] && out$viavel[2])
    (out$total_cestas[1] - out$total_cestas) / out$total_cestas[1] * 100 else NA
  out$folga_orcamento <- out$orcamento - out$custo_total
  out
}

etapa("06a. Comparacao exato x heuristico e sensibilidade", {
  exigir(file.path(pasta_saida, "base_integrada_sod_dieese.csv"))
  base_integrada <- ler_csv("base_integrada_sod_dieese.csv")
  inst <- montar_instancia(base_integrada)
  B0 <- orcamento_base(inst)

  # (1) Orcamento: cenarios pedidos
  orc <- c("Orcamento -10%" = 0.9, "Orcamento-base" = 1.0, "Orcamento +10%" = 1.1)
  r_orc <- do.call(rbind, Map(function(nm, f) rodar_cenario("Orcamento", nm, inst, f * B0), names(orc), orc))
  # (2) Minimo de UFs na equipe (orcamento-base)
  r_min <- do.call(rbind, lapply(c(3, 4, 5, 6, 8), function(m)
    rodar_cenario("Minimo de UFs", paste("Min.", m, "UFs"), inst, B0, min_ufs = m)))
  # (3) Limite de contratacao por UF (orcamento-base recalculado nao muda: mantem B0)
  r_lim <- do.call(rbind, lapply(c(0.05, 0.10, 0.15, 0.20), function(l)
    rodar_cenario("Limite por UF", sprintf("Limite %d%%", round(l * 100)),
                  montar_instancia(base_integrada, limite_pct = l), B0)))
  comparacao <- rbind(r_orc, r_min, r_lim)
  salvar_csv(comparacao, "comparacao_metodos_cenarios.csv")

  # Arquivo pedido: sensibilidade do orcamento (metodo exato)
  sens <- r_orc[r_orc$metodo == "Exato (lpSolve MILP)",
                c("cenario", "orcamento", "viavel", "total_cestas", "custo_total", "folga_orcamento",
                  "ufs_na_equipe", "alocacao")]
  sens$cestas_medias_por_profissional <- sens$total_cestas / MODELO$n_contratar
  salvar_csv(sens, "sensibilidade_orcamento_otimizacao.csv")

  # (4) Varredura fina do orcamento: onde a restricao deixa de apertar
  fatores <- seq(0.70, 1.20, by = 0.025)
  varredura <- do.call(rbind, lapply(fatores, function(f) {
    r <- rodar_cenario("Varredura", sprintf("%.3f", f), inst, f * B0, reps = 3); r$fator <- f; r }))
  salvar_csv(varredura, "sensibilidade_orcamento_varredura.csv")

  print(comparacao[, c("cenario", "metodo", "viavel", "total_cestas", "gap_pct", "tempo_ms", "alocacao")],
        row.names = FALSE)
})

etapa("06b. Graficos da otimizacao", {
  # Alocacao otima por cenario de orcamento
  g <- do.call(rbind, lapply(names(orc), function(nm) {
    s <- resolver_exato(inst, orc[[nm]] * B0)
    if (s$status == 0) data.frame(cenario = nm, uf = inst$uf, contratados = s$x)[s$x > 0, ]
  }))
  g$cenario <- factor(g$cenario, levels = names(orc))
  salvar_png(ggplot(g, aes(uf, contratados, fill = cenario)) +
    geom_col(position = position_dodge(preserve = "single"), width = 0.8) +
    geom_text(aes(label = contratados), position = position_dodge(width = 0.8), vjust = -0.4, size = 3.4) +
    scale_fill_manual(values = unname(CORES[c("heuristico", "exato", "terceiro")])) +
    labs(title = "Alocacao otima de 20 profissionais de dados por UF (2024)",
         subtitle = sprintf("Metodo exato | piso R$ %s | <= 10%% dos respondentes | >= 3 UFs | orcamento-base R$ %s",
                            fmt_br(MODELO$piso), fmt_br(B0)),
         x = "UF", y = "Profissionais contratados", fill = "Cenario") +
    theme_minimal() + theme(legend.position = "bottom"), "grafico_otimizacao_contratacoes.png")

  # Varredura do orcamento: exato x heuristico
  v <- varredura[!is.na(varredura$total_cestas), ]
  v$metodo <- ifelse(grepl("Exato", v$metodo), "Exato (lpSolve)", "Heuristico (guloso + busca local)")
  inv <- max(varredura$fator[!varredura$viavel & grepl("Exato", varredura$metodo)], -Inf)
  salvar_png(ggplot(v, aes(fator * 100, total_cestas, colour = metodo, shape = metodo)) +
    { if (is.finite(inv)) annotate("rect", xmin = 69, xmax = inv * 100 + 1.25, ymin = -Inf, ymax = Inf,
                                   alpha = 0.12, fill = "grey40") } +
    { if (is.finite(inv)) annotate("text", x = 70, y = min(v$total_cestas), hjust = 0, vjust = 0,
                                   label = "inviavel", size = 3.5, colour = "grey30") } +
    geom_vline(xintercept = 100, linetype = "dashed", colour = "grey50") +
    geom_line(linewidth = 0.8) + geom_point(size = 2.6) +
    scale_colour_manual(values = unname(CORES[c("exato", "heuristico")])) +
    labs(title = "Sensibilidade ao orcamento: total de cestas da equipe",
         subtitle = sprintf("Linha tracejada = orcamento-base; a partir de %s%% do base o orcamento deixa de limitar o otimo",
                            fmt_br(100 * min(v$fator[grepl("Exato", v$metodo) &
                              abs(v$total_cestas - max(v$total_cestas)) < 1e-9]), 1)),
         x = "Orcamento (% do orcamento-base)", y = "Total de cestas (20 profissionais)",
         colour = NULL, shape = NULL) +
    theme_minimal() + theme(legend.position = "bottom"), "grafico_sensibilidade_orcamento.png")

  # Comparacao dos metodos em todos os cenarios: gap do heuristico
  cmp <- comparacao[grepl("Heuristico", comparacao$metodo) & !is.na(comparacao$gap_pct), ]
  cmp$cenario <- factor(cmp$cenario, levels = rev(cmp$cenario))
  salvar_png(ggplot(cmp, aes(cenario, gap_pct)) +
    geom_col(fill = CORES[["heuristico"]], width = 0.6) +
    geom_text(aes(label = sprintf("%.2f%%", gap_pct)), hjust = -0.15, size = 3.3) +
    coord_flip() + facet_grid(grupo ~ ., scales = "free_y", space = "free_y") +
    expand_limits(y = max(0.5, max(cmp$gap_pct) * 1.3)) +
    labs(title = "Distancia do heuristico ao otimo em cada cenario",
         subtitle = "Gap = (otimo - heuristico) / otimo; 0% = heuristico encontrou o otimo",
         x = NULL, y = "Gap em relacao ao otimo (%)") + theme_minimal(),
    "grafico_comparacao_metodos.png", 10, 6.5)
  cat("3 graficos da otimizacao salvos.\n")
})
