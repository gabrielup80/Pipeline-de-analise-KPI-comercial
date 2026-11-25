# 12_PLANILHA.R — (opcional) Grava resultados e histórico de execuções no Google Sheets
# Ative com saida.gravar_na_planilha: true. A conta de serviço precisa ser Editora.

if (isTRUE(cfg$saida$gravar_na_planilha)) {
  cat("\n📤 Gravando resultados na planilha...\n")
  carimbo <- format(Sys.time(), "%Y-%m-%d %H:%M")

  sheet_write(mutate(kpis, Atualizado_em = carimbo), ss = ID, sheet = cfg$saida$aba_kpis %||% "Resultados_KPIs")

  mensal_out <- df_mensal %>%
    mutate(Mes = as.character(Mes), Mes_Abr = as.character(Mes_Abr), Atualizado_em = carimbo)
  sheet_write(mensal_out, ss = ID, sheet = cfg$saida$aba_mensal %||% "Resultados_Mensal")

  sheet_write(mutate(df_estoque, Atualizado_em = carimbo), ss = ID, sheet = cfg$saida$aba_estoque %||% "Resultados_Estoque")

  aba_hist <- cfg$saida$aba_historico %||% "Historico_KPIs"
  if (aba_hist %in% sheet_names(ID)) {
    sheet_append(ID, historico_row, sheet = aba_hist)
  } else {
    sheet_write(historico_row, ss = ID, sheet = aba_hist)
  }
  cat("✓ Abas de resultados e histórico atualizadas.\n")
}
