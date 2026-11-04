# 06_SAIDA.R — Dashboard de KPIs, exportação de CSVs e relatório final
# Requer: 04_metricas.R e 05_graficos.R já carregados

# 6.1 DASHBOARD EXECUTIVO (KPIs)

kpis <- data.frame(
  KPI = c("Receita Total (transações)", "Receita Estimada (produtos)", "Ticket Médio",
          "Cresc. M/M (%)", "Melhor Mês", "Pior Mês", "Top Produto", "Concentração (HHI)"),
  Valor = c(
    paste0("R$ ", format(round(receita_total, 2), big.mark = ".", decimal.mark = ",")),
    paste0("R$ ", format(round(receita_total_produtos, 2), big.mark = ".", decimal.mark = ",")),
    paste0("R$ ", format(round(ticket_medio_geral, 2), big.mark = ".", decimal.mark = ",")),
    paste0(round(crescimento_medio, 1), "%"),
    melhor_mes$Mes_Nome, pior_mes$Mes_Nome,
    df_produtos_analise$Produto[1],
    paste0(round(herfindahl, 0), "/10000")
  )
)

g_tabela <- gridExtra::tableGrob(kpis, rows = NULL, theme = ttheme_default(base_size = 12, padding = unit(c(10, 8), "mm")))
png(file.path(pasta_graficos, "00_kpis_executivo.png"), width = 900, height = 600, res = 100)
grid.arrange(g_tabela, top = "KPIs Principais - Dashboard Executivo")
dev.off()
cat("✓ Gráfico KPIs salvo: 00_kpis_executivo.png\n")

# 6.2 EXPORTAR DADOS

write.csv(df_mensal, file.path(pasta_graficos, "resumo_mensal.csv"), row.names = FALSE)
write.csv(df_produtos_analise, file.path(pasta_graficos, "analise_produtos.csv"), row.names = FALSE)
cat("\n✓ CSVs exportados: resumo_mensal.csv e analise_produtos.csv\n")

# 6.3 RELATÓRIO FINAL NO CONSOLE

cat("\n", strrep("=", 80), "\n", sep = "")
cat("✅ ANÁLISE CONCLUÍDA COM SUCESSO!\n")
cat(strrep("=", 80), "\n\n", sep = "")

cat("📁 Arquivos salvos em:", pasta_graficos, "\n\n")
cat("📊 RESUMO EXECUTIVO:\n")
cat(sprintf("  • Período: %s a %s (%d meses)\n", format(min(df_mensal$Mes), "%m/%Y"),
            format(max(df_mensal$Mes), "%m/%Y"), nrow(df_mensal)))
cat(sprintf("  • Receita total (transações): R$ %s\n", format(round(receita_total, 2), big.mark = ".", decimal.mark = ",")))
cat(sprintf("  • Lucro bruto estimado: R$ %s\n", format(round(lucro_total_estimado, 2), big.mark = ".", decimal.mark = ",")))
cat(sprintf("  • Ticket médio: R$ %s\n", format(round(ticket_medio_geral, 2), big.mark = ".", decimal.mark = ",")))
cat(sprintf("  • Crescimento médio M/M: %.1f%%\n", crescimento_medio))

if (nrow(divergentes) > 0) cat("\n⚠️  Há divergência de estoque em", nrow(divergentes), "produto(s) — ver 03_dados.R.\n")
if (herfindahl > 3000) cat("⚠️  Vendas muito concentradas — considere diversificar.\n")
if (crescimento_medio < 0) cat("⚠️  Tendência de queda nas vendas — revisar estratégia.\n")

cat("\n✨ Análise finalizada! Verifique a pasta '", pasta_graficos, "'.\n", sep = "")
