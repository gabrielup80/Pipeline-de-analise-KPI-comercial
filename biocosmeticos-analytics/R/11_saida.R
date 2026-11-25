# 11_SAIDA.R — Dashboard de KPIs, CSVs, histórico, relatório HTML e resumo final
# Requer: 01 a 10

# 11.1 DASHBOARD EXECUTIVO (KPIs)

linhas <- list(
  c("Receita total (todas as vendas)", fmt_brl(receita_total)),
  c("Receita — último mês fechado", fmt_brl(receita_ultimo_mes)),
  c(paste0("Receita por produto (", ifelse(grepl("^real", fonte_receita), "real", "estimada"), ")"), fmt_brl(receita_total_produtos)),
  c("Ticket médio (receita ÷ nº vendas)", fmt_brl(ticket_medio_geral)),
  c("Cresc. M/M — mediana", fmt_pct(crescimento_mediano)),
  c("Cresc. composto mensal (CAGR)", fmt_pct(cagr)),
  c("Melhor mês", melhor_mes$Mes_Nome),
  c("Pior mês", pior_mes$Mes_Nome),
  c("Top produto", top_produto$Produto),
  c("Concentração (HHI)", paste0(fmt_num(herfindahl, 0), "/10000")),
  c("Lucro bruto / margem", paste0(fmt_brl(lucro_total_estimado), " / ", fmt_pct(margem_bruta_total_pct))),
  c(paste0("Previsão ", df_previsao$Mes_Nome[1]), paste0(fmt_brl(df_previsao$Previsao[1]), " (", metodo_escolhido, ")")),
  c("Produtos em ruptura / a repor", paste0(n_ruptura, " / ", n_repor)),
  c("Reposição sugerida (a custo)", fmt_brl(valor_reposicao_total)),
  c("Margem de contribuição", fmt_pct(mc_pct * 100)),
  c("Capital de giro (NCG) / ciclo", paste0(fmt_brl(ncg), " / ", fmt_num(ciclo_financeiro, 0), " dias"))
)
if (!is.na(run_rate_parcial)) linhas <- append(linhas, list(c("Mês em andamento (ritmo)", fmt_brl(run_rate_parcial))), after = 2)
if (financeiro_ok) {
  linhas <- append(linhas, list(
    c("Ponto de equilíbrio / margem segurança", paste0(fmt_brl(pe_receita), " / ", fmt_pct(margem_seguranca_pct))),
    c("Saldo de caixa atual", fmt_brl(saldo_atual)),
    c("Runway", ifelse(is.infinite(runway_meses), "sem queima", paste(fmt_num(runway_meses, 1), "meses")))
  ))
}
kpis <- data.frame(KPI = vapply(linhas, `[`, character(1), 1),
                   Valor = vapply(linhas, `[`, character(1), 2), stringsAsFactors = FALSE)

g_tabela <- gridExtra::tableGrob(kpis, rows = NULL, theme = ttheme_default(base_size = 12, padding = unit(c(8, 5), "mm")))
png(file.path(pasta_graficos, "00_kpis_executivo.png"), width = 1000, height = max(600, 75 * nrow(kpis)), res = 100)
grid.arrange(g_tabela, top = "KPIs Principais - Dashboard Executivo")
invisible(dev.off())
cat("✓ Gráfico KPIs salvo: 00_kpis_executivo.png\n")

# 11.2 KPIs NUMÉRICOS (histórico por execução)

na_inf <- function(x) ifelse(is.infinite(x), NA_real_, x)
kpis_num <- list(
  Receita_Total = receita_total, Receita_Ultimo_Mes = receita_ultimo_mes,
  Ticket_Medio = ticket_medio_geral, Crescimento_Mediano_Pct = crescimento_mediano, CAGR_Pct = cagr,
  HHI = herfindahl, Lucro_Bruto = lucro_total_estimado, Margem_Bruta_Pct = margem_bruta_total_pct,
  Previsao_Proximo_Mes = df_previsao$Previsao[1],
  Produtos_Ruptura = n_ruptura, Produtos_Repor = n_repor,
  Valor_Reposicao = valor_reposicao_total, Capital_Estoque = capital_estoque,
  Margem_Contribuicao_Pct = mc_pct * 100, Ponto_Equilibrio_Receita = pe_receita,
  Margem_Seguranca_Pct = margem_seguranca_pct, Ciclo_Financeiro_Dias = ciclo_financeiro,
  Necessidade_Capital_Giro = ncg, Saldo_Caixa_Atual = saldo_atual, Runway_Meses = na_inf(runway_meses)
)
historico_row <- as_tibble(c(list(Data_Execucao = format(Sys.time(), "%Y-%m-%d %H:%M")),
                             lapply(kpis_num, function(v) as.numeric(v)[1])))

# 11.3 EXPORTAR DADOS

exportar <- function(df, nome) {
  if (!is.null(df)) write.csv(df, file.path(pasta_graficos, paste0(nome, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
}
exportar(df_mensal, "resumo_mensal")
exportar(df_produtos_analise, "analise_produtos")
exportar(df_estoque, "estoque_reposicao")
exportar(df_previsao, "previsao")
exportar(df_backtest, "backtest_previsao")
exportar(df_sazonalidade, "sazonalidade")
exportar(df_canais, "canais")
exportar(df_margem_contrib, "margem_contribuicao")
exportar(df_financeiro_resumo, "financeiro_resumo")
exportar(df_fluxo, "fluxo_caixa_historico")
exportar(df_fluxo_proj, "fluxo_caixa_projecao")
exportar(alertas, "alertas_validacao")
exportar(kpis, "kpis")
exportar(historico_row, "historico_execucao")
cat("\n✓ CSVs exportados em:", pasta_graficos, "\n")

# 11.4 RELATÓRIO HTML ÚNICO (gráficos embutidos, abre em qualquer navegador)

gerar_relatorio_html <- function(caminho) {
  tb <- function(df) paste(knitr::kable(df, format = "html", digits = 2, table.attr = 'class="tb"'), collapse = "\n")
  sec <- function(titulo, corpo) sprintf("<h2>%s</h2>\n%s\n", titulo, corpo)

  imgs <- sort(list.files(pasta_graficos, pattern = "\\.png$"))
  figuras <- vapply(imgs, function(a) {
    sprintf('<figure><img src="%s" alt="%s"><figcaption>%s</figcaption></figure>',
            knitr::image_uri(file.path(pasta_graficos, a)), a, a)
  }, character(1))

  partes <- c(
    sec("KPIs", tb(kpis)),
    sec("Alertas de validação", if (nrow(alertas) == 0) "<p>Nenhum alerta.</p>" else tb(alertas)),
    sec("Estoque e reposição", tb(df_estoque)),
    sec("Previsão", paste0(tb(df_previsao), if (!is.null(df_backtest)) tb(df_backtest) else "")),
    sec("Financeiro", tb(df_financeiro_resumo)),
    if (!is.null(df_fluxo)) sec("Fluxo de caixa — histórico", tb(df_fluxo)),
    if (!is.null(df_fluxo_proj)) sec("Fluxo de caixa — projeção", tb(df_fluxo_proj)),
    if (!is.null(df_canais)) sec("Canais", tb(df_canais)),
    sec("Produtos", tb(select(df_produtos_analise, Produto, Receita_Base, Pct_Receita, Unidades_Base, Preco_Custo, Preco_Venda, Margem_Bruta_Pct, Lucro_Base))),
    sec("Gráficos", paste(figuras, collapse = "\n"))
  )

  html <- paste0(
    '<!DOCTYPE html><html lang="pt-BR"><head><meta charset="utf-8"><title>Relatório de análise</title><style>',
    'body{font-family:Arial,sans-serif;max-width:1100px;margin:24px auto;padding:0 16px;color:#222}',
    'h1{color:#2E86AB}h2{border-bottom:2px solid #2E86AB;padding-bottom:4px;margin-top:32px}',
    '.tb{border-collapse:collapse;font-size:13px;margin:8px 0;display:block;overflow-x:auto}',
    '.tb th,.tb td{border:1px solid #ccc;padding:4px 8px;text-align:right}.tb th{background:#eef5f8}',
    'figure{margin:16px 0}img{max-width:100%}figcaption{color:#777;font-size:12px}</style></head><body>',
    sprintf("<h1>Relatório de análise</h1><p>Gerado em %s | Período: %s a %s | Fonte da receita por produto: %s</p>",
            format(Sys.time(), "%d/%m/%Y %H:%M"), format(min(df_Vendas$Data), "%d/%m/%Y"), format(max(df_Vendas$Data), "%d/%m/%Y"), fonte_receita),
    paste(partes, collapse = "\n"), "</body></html>"
  )
  writeLines(html, caminho, useBytes = TRUE)
}
gerar_relatorio_html(file.path(pasta_graficos, "relatorio.html"))
cat("✓ Relatório HTML salvo: relatorio.html\n")

# 11.5 RELATÓRIO FINAL NO CONSOLE

cat("\n", strrep("=", 80), "\n", sep = "")
cat("✅ ANÁLISE CONCLUÍDA COM SUCESSO!\n")
cat(strrep("=", 80), "\n\n", sep = "")

cat("📁 Arquivos salvos em:", pasta_graficos, "\n\n")
cat("📊 RESUMO EXECUTIVO:\n")
cat(sprintf("  • Período: %s a %s (%d meses fechados)\n", format(min(df_mensal$Mes), "%m/%Y"),
            format(max(df_mensal$Mes), "%m/%Y"), nrow(df_mensal)))
cat(sprintf("  • Receita total: %s | último mês fechado: %s\n", fmt_brl(receita_total), fmt_brl(receita_ultimo_mes)))
cat(sprintf("  • Lucro bruto: %s (margem %s)\n", fmt_brl(lucro_total_estimado), fmt_pct(margem_bruta_total_pct)))
cat(sprintf("  • Ticket médio: %s\n", fmt_brl(ticket_medio_geral)))
cat(sprintf("  • Crescimento M/M: mediana %s | CAGR %s\n", fmt_pct(crescimento_mediano), fmt_pct(cagr)))
cat(sprintf("  • Previsão %s: %s\n", df_previsao$Mes_Nome[1], fmt_brl(df_previsao$Previsao[1])))

n_erros  <- sum(alertas$Nivel == "erro")
n_avisos <- sum(alertas$Nivel == "aviso")
if (nrow(alertas) > 0) cat(sprintf("\n⚠️  Validação: %d erro(s) e %d aviso(s) — ver alertas_validacao.csv.\n", n_erros, n_avisos))
if (n_ruptura > 0) cat("🔴 Produtos em ruptura:", paste(df_estoque$Produto[df_estoque$Status == "RUPTURA"], collapse = ", "), "\n")
if (n_repor > 0)   cat("🟠 Produtos para repor agora:", paste(df_estoque$Produto[df_estoque$Status == "Repor agora"], collapse = ", "), "\n")
if (herfindahl > PAR$hhi_alerta) cat("⚠️  Vendas muito concentradas — considere diversificar.\n")
if (!is.na(crescimento_mediano) && crescimento_mediano < 0) cat("⚠️  Crescimento mediano negativo — revisar estratégia.\n")
if (financeiro_ok && !is.na(margem_seguranca_pct) && margem_seguranca_pct < 0) cat("🔴 Receita média abaixo do ponto de equilíbrio.\n")

cat("\n✨ Análise finalizada! Verifique a pasta '", pasta_graficos, "'.\n", sep = "")
