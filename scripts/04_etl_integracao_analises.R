# ============================================================
# 04_etl_integracao_analises.R
# Salario tipico por UF (media aparada 10%) a partir do parquet,
# medias anuais da cesta DIEESE, integracao UF + ano, painel balanceado,
# analises de poder de compra, tabelas CSV e graficos do relatorio.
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

salario_tipico_uf <- function(base) {
  g <- split(base$salario_estimado, base$uf)
  r <- data.frame(uf = names(g), participantes = as.integer(lengths(g)),
                  salario_tipico = vapply(g, mean, numeric(1), trim = 0.10),
                  stringsAsFactors = FALSE, row.names = NULL)
  r[order(r$uf), ]
}
lado_a_lado <- function(base, vars, a0 = 2021, a1 = 2024) {
  pega <- function(a) { d <- base[base$ano == a, c("uf", "cidade", vars)]
                        names(d)[-(1:2)] <- paste0(vars, "_", a); d }
  merge(pega(a0), pega(a1), by = c("uf", "cidade"))
}
comparar_cestas <- function(base) {
  d <- lado_a_lado(base, "cestas")
  d$variacao_cestas <- d$cestas_2024 - d$cestas_2021
  d$variacao_percentual <- d$variacao_cestas / d$cestas_2021 * 100
  d[order(-d$variacao_percentual), ]
}

# ---------------- State of Data: salario tipico ----------------
etapa("04a. Salario tipico por UF (2021-2025)", {
  arq <- file.path(pasta_saida, "state_of_data_2021_2025.parquet"); exigir(arq)
  sod <- as.data.frame(arrow::read_parquet(arq))
  sod <- sod[sod$valido, ]
  resultado_final <- do.call(rbind, lapply(ANOS_SOD, function(a) {
    r <- salario_tipico_uf(sod[sod$ano == a, ])
    salvar_csv(r, sprintf("salario_tipico_%d.csv", a))
    cbind(ano = a, r)
  }))
  salvar_csv(resultado_final, "salario_tipico_2021_2025.csv")

  salario_anual <- do.call(rbind, lapply(split(resultado_final, resultado_final$ano), function(d)
    data.frame(ano = d$ano[1], ufs = nrow(d), participantes = sum(d$participantes),
               media_simples = mean(d$salario_tipico),
               soma_ponderada = sum(d$salario_tipico * d$participantes),
               salario_estimado = weighted.mean(d$salario_tipico, d$participantes))))
  salario_anual$variacao_simples <- var_seq(salario_anual$media_simples)
  salario_anual$variacao_percentual <- var_seq(salario_anual$salario_estimado)
  salvar_csv(salario_anual, "resumo_salarial_anual_2021_2025.csv")
  print(salario_anual[, c("ano", "ufs", "participantes", "media_simples", "salario_estimado")], row.names = FALSE)
})

# ---------------- DIEESE: formato longo e media anual ----------------
etapa("04b. DIEESE: formato longo e media anual por capital", {
  arq <- file.path(pasta_raw, "dieese_cesta_total_2021_2024.csv"); exigir(arq)
  larga <- read.csv(arq, check.names = FALSE, encoding = "UTF-8")
  cidades <- setdiff(names(larga), "mes_ano")
  dieese <- data.frame(mes_ano = rep(larga$mes_ano, each = length(cidades)),
                       cidade = rep(cidades, times = nrow(larga)),
                       valor_cesta = as.vector(t(as.matrix(larga[cidades]))), stringsAsFactors = FALSE)
  dieese$ano <- as.integer(substr(dieese$mes_ano, 4, 7))
  dieese$mes <- as.integer(substr(dieese$mes_ano, 1, 2))
  dieese$cidade_chave <- chave_cidade(dieese$cidade)
  salvar_csv(dieese, "dieese_cesta_basica_tidy_corrigido.csv")

  d <- dieese[dieese$cidade_chave %in% names(CAPITAIS_UF) & !is.na(dieese$valor_cesta), ]  # sem Macae
  d$uf <- CAPITAIS_UF[d$cidade_chave]
  ag <- aggregate(valor_cesta ~ uf + cidade + ano, data = d,
                  FUN = function(v) c(media = mean(v), meses = length(v)))
  dieese_uf <- data.frame(ag[c("uf", "cidade", "ano")], cesta_media = ag$valor_cesta[, "media"],
                          meses = as.integer(ag$valor_cesta[, "meses"]))
  dieese_uf <- dieese_uf[order(dieese_uf$uf, dieese_uf$cidade, dieese_uf$ano), ]
  salvar_csv(dieese_uf, "dieese_media_anual_por_uf.csv")
  cat("Capital-ano com cesta:", nrow(dieese_uf), "\n")
})

# ---------------- Integracao e painel ----------------
etapa("04c. Integracao UF + ano e painel balanceado", {
  sod_uf <- setNames(resultado_final, c("ano", "uf", "respondentes", "salario_tipico"))
  bi <- merge(sod_uf, dieese_uf, by = c("uf", "ano"))
  bi$cestas <- bi$salario_tipico / bi$cesta_media
  base_integrada <- bi[order(bi$ano, bi$uf),
    c("uf", "ano", "respondentes", "salario_tipico", "cidade", "cesta_media", "meses", "cestas")]
  rownames(base_integrada) <- NULL

  # Validacao do JOIN
  ufano_sod <- unique(paste(sod_uf$uf, sod_uf$ano)[sod_uf$ano %in% ANOS_PAINEL])
  ufano_die <- unique(paste(dieese_uf$uf, dieese_uf$ano))
  validacao_join <- data.frame(
    verificacao = c("Pares UF-ano no State of Data (2021-2024)", "Pares UF-ano no DIEESE",
                    "Pares UF-ano integrados", "So no State of Data (UF sem capital pesquisada)",
                    "So no DIEESE (capital sem respondentes)", "Chaves UF-ano duplicadas",
                    "Valores ausentes na base integrada", "Linhas de 2025 (nao deveria haver)",
                    "Diferenca max. cestas recalculadas", "Capital-ano com menos de 12 meses"),
    valor = c(length(ufano_sod), length(ufano_die), nrow(base_integrada),
              length(setdiff(ufano_sod, ufano_die)), length(setdiff(ufano_die, ufano_sod)),
              anyDuplicated(base_integrada[c("uf", "ano")]), sum(is.na(base_integrada)),
              sum(base_integrada$ano == 2025),
              max(abs(base_integrada$cestas - base_integrada$salario_tipico / base_integrada$cesta_media)),
              sum(base_integrada$meses < 12)))
  if (validacao_join$valor[6] > 0 || validacao_join$valor[7] > 0 || validacao_join$valor[8] > 0)
    stop("JOIN invalido: duplicados, ausentes ou 2025 na base integrada")
  salvar_csv(validacao_join, "validacao_join.csv")
  print(validacao_join, row.names = FALSE)
  salvar_csv(base_integrada, "base_integrada_sod_dieese.csv")

  n_anos <- tapply(base_integrada$ano, base_integrada$uf, function(x) length(unique(x[x %in% ANOS_PAINEL])))
  ufs_completas <- names(n_anos)[n_anos == length(ANOS_PAINEL)]
  base_painel <- base_integrada[base_integrada$uf %in% ufs_completas & base_integrada$ano %in% ANOS_PAINEL, ]
  if (nrow(base_painel) != length(ufs_completas) * length(ANOS_PAINEL)) stop("painel nao balanceado")
  cat("Painel:", length(ufs_completas), "UFs x", length(ANOS_PAINEL), "anos =", nrow(base_painel), "obs.\n")
})

# ---------------- Analises de poder de compra ----------------
etapa("04d. Analises de poder de compra 2021-2024", {
  comparacao_2021_2024 <- comparar_cestas(base_integrada)
  comparacao_uf <- comparar_cestas(base_painel)
  salvar_csv(comparacao_2021_2024, "comparacao_poder_compra_2021_2024.csv")
  salvar_csv(comparacao_uf, "variacao_poder_compra_por_uf_2021_2024.csv")

  resumo_poder_compra <- aggregate(cestas ~ ano, data = base_painel, FUN = mean)
  resumo_poder_compra$variacao_percentual <- var_seq(resumo_poder_compra$cestas)
  salvar_csv(resumo_poder_compra, "evolucao_media_poder_compra_2021_2024.csv")
  c21 <- resumo_poder_compra$cestas[1]; c24 <- resumo_poder_compra$cestas[4]
  salvar_csv(data.frame(indicador = c("Média de cestas em 2021", "Média de cestas em 2024",
                                      "Variação acumulada (%)"), valor = c(c21, c24, var_pct(c24, c21))),
             "resumo_poder_compra_acumulado_2021_2024.csv")

  resumo_anual <- aggregate(cbind(salario_medio_uf = salario_tipico, cesta_media_uf = cesta_media,
                                  media_cestas = cestas) ~ ano, data = base_painel, FUN = mean)
  resumo_anual <- cbind(resumo_anual[1], ufs = as.vector(table(base_painel$ano)), resumo_anual[-1])
  resumo_anual$variacao_salario <- var_seq(resumo_anual$salario_medio_uf)
  resumo_anual$variacao_cesta <- var_seq(resumo_anual$cesta_media_uf)
  resumo_anual$variacao_cestas <- var_seq(resumo_anual$media_cestas)
  salvar_csv(resumo_anual, "resumo_anual_painel_2021_2024.csv")

  v_sal <- var_pct(resumo_anual$salario_medio_uf[4], resumo_anual$salario_medio_uf[1])
  v_ces <- var_pct(resumo_anual$cesta_media_uf[4], resumo_anual$cesta_media_uf[1])
  v_pond <- var_pct(salario_anual$salario_estimado[salario_anual$ano == 2024],
                    salario_anual$salario_estimado[salario_anual$ano == 2021])
  comparacao_salario_cesta <- data.frame(
    indicador = c("Variação do salário típico médio - painel (%)", "Variação da cesta básica média - painel (%)",
                  "Diferença entre as variações (p.p.)",
                  "Referência: variação do salário ponderado - todas as UFs (%)"),
    valor = c(v_sal, v_ces, v_sal - v_ces, v_pond))
  salvar_csv(comparacao_salario_cesta, "comparacao_salario_cesta_2021_2024.csv")

  aum <- head(comparacao_uf[order(-comparacao_uf$variacao_percentual), ], 3)
  red <- head(comparacao_uf[order(comparacao_uf$variacao_percentual), ], 3)
  salvar_csv(rbind(cbind(aum, grupo = "Maior aumento"), cbind(red, grupo = "Maior redução"))[,
               c("uf", "cidade", "cestas_2021", "cestas_2024", "variacao_percentual", "grupo")],
             "destaques_poder_compra_2021_2024.csv")

  comp <- lado_a_lado(base_painel, c("salario_tipico", "cesta_media", "cestas"))
  names(comp) <- c("uf", "cidade", "salario_2021", "cesta_2021", "cestas_2021",
                   "salario_2024", "cesta_2024", "cestas_2024")
  comp$variacao_salario <- var_pct(comp$salario_2024, comp$salario_2021)
  comp$variacao_cesta <- var_pct(comp$cesta_2024, comp$cesta_2021)
  comp$variacao_poder_compra <- var_pct(comp$cestas_2024, comp$cestas_2021)
  salvar_csv(comp[order(-comp$variacao_poder_compra), ], "analise_componentes_poder_compra_2021_2024.csv")

  ms <- salario_anual$media_simples
  mx <- comparacao_uf[which.max(comparacao_uf$variacao_percentual), ]
  mn <- comparacao_uf[which.min(comparacao_uf$variacao_percentual), ]
  salvar_csv(data.frame(
    indicador = c("Salario tipico medio estimado por UF", "Variacao nominal do salario tipico medio",
                  "Variacao media do preco da cesta", "Variacao media do poder de compra",
                  "Maior aumento do poder de compra por UF", "Maior reducao do poder de compra por UF"),
    periodo = c("2021-2025", "2021-2025", rep("2021-2024", 4)),
    resultado = c(paste0("R$ ", fmt_br(ms[1]), " em 2021; R$ ", fmt_br(ms[5]), " em 2025"),
                  fmt_pct(var_pct(ms[5], ms[1])), fmt_pct(v_ces), fmt_pct(var_pct(c24, c21)),
                  paste0(mx$cidade, " (", mx$uf, "): ", fmt_pct(mx$variacao_percentual)),
                  paste0(mn$cidade, " (", mn$uf, "): ", fmt_pct(mn$variacao_percentual))),
    observacao = c("Media simples dos salarios tipicos estaduais; valores nominais",
                   "Calculada a partir dos resultados estaduais de 2021 e 2025",
                   "Media da cesta nas UFs do painel balanceado",
                   "Comparacao do indicador salario tipico dividido pela cesta media",
                   "Maior variacao percentual calculada na comparacao por UF",
                   "Menor variacao percentual calculada na comparacao por UF")),
    "sintese_resultados_relatorio.csv")
  print(resumo_anual, row.names = FALSE)
})

# ---------------- Graficos ----------------
etapa("04e. Graficos do relatorio", {
  salvar_png(ggplot(salario_anual, aes(ano, salario_estimado)) +
    geom_line(linewidth = 1, colour = CORES[["exato"]]) + geom_point(size = 3, colour = CORES[["exato"]]) +
    geom_text(aes(label = paste0("R$ ", fmt_br(salario_estimado, 0))), vjust = -0.9, size = 3.4) +
    scale_x_continuous(breaks = ANOS_SOD) + scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
    labs(title = "Evolucao do salario tipico estimado",
         subtitle = "Media ponderada pelo numero de participantes", x = "Ano", y = "Salario estimado (R$)") +
    theme_minimal(), "grafico_salario_estimado_2021_2025.png")

  salvar_png(ggplot(salario_anual[-1, ], aes(factor(ano), variacao_percentual)) +
    geom_col(fill = CORES[["exato"]], width = 0.6) +
    geom_text(aes(label = sprintf("%.2f%%", variacao_percentual)), vjust = -0.5) +
    labs(title = "Variacao anual do salario tipico estimado",
         subtitle = "Media ponderada; comparacao entre anos consecutivos", x = "Ano", y = "Variacao percentual (%)") +
    theme_minimal(), "grafico_variacao_salario_anual.png")

  salvar_png(ggplot(resumo_poder_compra, aes(ano, cestas)) +
    geom_line(linewidth = 1, colour = CORES[["exato"]]) + geom_point(size = 3, colour = CORES[["exato"]]) +
    geom_text(aes(label = sprintf("%.2f", cestas)), vjust = -0.9) +
    scale_x_continuous(breaks = ANOS_PAINEL) + scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
    labs(title = "Evolucao media do poder de compra",
         subtitle = sprintf("Media de cestas basicas por salario tipico - painel de %d UFs",
                            length(unique(base_painel$uf))), x = "Ano", y = "Quantidade media de cestas") +
    theme_minimal(), "grafico_evolucao_media_poder_compra_2021_2024.png")

  g <- transform(comparacao_uf, tipo = ifelse(variacao_percentual >= 0, "Aumento", "Reducao"),
                 ajuste = ifelse(variacao_percentual >= 0, -0.1, 1.1))
  salvar_png(ggplot(g, aes(reorder(cidade, variacao_percentual), variacao_percentual, fill = tipo)) +
    geom_col() + geom_hline(yintercept = 0, linetype = "dashed") +
    geom_text(aes(label = sprintf("%.1f%%", variacao_percentual), hjust = ajuste), size = 3) +
    coord_flip() + scale_fill_manual(values = c(Aumento = CORES[["aumento"]], Reducao = CORES[["reducao"]])) +
    expand_limits(y = c(-1, 1) * max(abs(g$variacao_percentual)) * 1.15) +
    labs(title = "Variacao do poder de compra por UF", subtitle = "Comparacao entre 2021 e 2024",
         x = "Capital", y = "Variacao percentual (%)", fill = "Resultado") +
    theme_minimal() + theme(legend.position = "bottom"),
    "grafico_variacao_poder_compra_por_uf_2021_2024.png", 10, 8)

  salvar_png(ggplot(comparacao_2021_2024, aes(reorder(cidade, variacao_percentual), variacao_percentual)) +
    geom_col(fill = CORES[["exato"]]) + geom_hline(yintercept = 0, linetype = "dashed") + coord_flip() +
    labs(title = "Variacao do poder de compra entre 2021 e 2024", x = "Capital",
         y = "Variacao percentual (%)") + theme_minimal(),
    "grafico_variacao_poder_compra_2021_2024.png", 11, 8)

  salvar_png(ggplot(base_painel, aes(ano, cestas, color = cidade, group = cidade)) +
    geom_line(linewidth = 0.9) + geom_point(size = 1.8) + scale_x_continuous(breaks = ANOS_PAINEL) +
    labs(title = "Evolucao do poder de compra por capital",
         subtitle = "Quantidade de cestas basicas por salario tipico", x = "Ano",
         y = "Quantidade de cestas", color = "Capital") + theme_minimal(),
    "grafico_evolucao_cestas.png", 12, 7)

  cmp <- data.frame(indicador = c("Salario tipico medio", "Cesta basica media"),
                    variacao_percentual = comparacao_salario_cesta$valor[1:2])
  salvar_png(ggplot(cmp, aes(indicador, variacao_percentual)) +
    geom_col(fill = CORES[["exato"]], width = 0.5) +
    geom_text(aes(label = sprintf("%.2f%%", variacao_percentual)), vjust = -0.5) +
    labs(title = "Crescimento do salario e da cesta basica",
         subtitle = sprintf("2021 a 2024 - mesmas %d UFs do painel balanceado", length(unique(base_painel$uf))),
         x = "Indicador", y = "Variacao percentual (%)") + theme_minimal(),
    "grafico_comparacao_salario_cesta_2021_2024.png")
  cat("7 graficos salvos.\n")
})
