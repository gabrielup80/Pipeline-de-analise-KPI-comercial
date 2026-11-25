# ============================================================================
# 06_ESTOQUE.R — Cobertura, ponto de reposição, sugestão de compra e alertas
# Requer: 01 a 05
# ============================================================================

cat("\n📦 Analisando estoque...\n")

dias_periodo <- as.numeric(max(df_Vendas$Data) - min(df_Vendas$Data)) + 1
lead_seg     <- PAR$lead + PAR$seguranca

df_estoque <- df_produtos_analise %>%
  transmute(
    Produto, Estoque_Atual, Preco_Custo,
    Unidades_Periodo = Unidades_Base,
    Giro_Estoque_Pct,
    Venda_Diaria    = Unidades_Base / dias_periodo,
    Cobertura_Dias  = ifelse(Venda_Diaria > 0, Estoque_Atual / Venda_Diaria, NA_real_),
    Ponto_Reposicao = ceiling(Venda_Diaria * lead_seg),
    Estoque_Alvo    = ceiling(Venda_Diaria * PAR$cob_alvo),
    Qtd_Sugerida    = pmax(0, Estoque_Alvo - Estoque_Atual),
    Valor_Reposicao = Qtd_Sugerida * Preco_Custo
  ) %>%
  mutate(
    Status = case_when(
      is.na(Estoque_Atual) | is.na(Venda_Diaria) ~ "Sem dado",
      Venda_Diaria == 0                          ~ "Sem giro",
      Estoque_Atual <= 0                         ~ "RUPTURA",
      Estoque_Atual <= Ponto_Reposicao           ~ "Repor agora",
      Cobertura_Dias <= 2 * lead_seg             ~ "Atenção",
      Cobertura_Dias > 2 * PAR$cob_alvo          ~ "Excesso",
      TRUE                                       ~ "OK"
    )
  ) %>%
  arrange(Cobertura_Dias)

n_ruptura <- sum(df_estoque$Status == "RUPTURA")
n_repor   <- sum(df_estoque$Status == "Repor agora")
valor_reposicao_total <- sum(df_estoque$Valor_Reposicao, na.rm = TRUE)
capital_estoque       <- sum(df_estoque$Estoque_Atual * df_estoque$Preco_Custo, na.rm = TRUE)

cat(sprintf("Período de referência: %g dias | Lead time + segurança: %g dias | Cobertura-alvo: %g dias\n",
            dias_periodo, lead_seg, PAR$cob_alvo))
for (i in seq_len(nrow(df_estoque))) {
  e <- df_estoque[i, ]
  icone <- switch(e$Status, "RUPTURA" = "🔴", "Repor agora" = "🟠", "Atenção" = "🟡",
                  "Excesso" = "🔵", "Sem giro" = "⚪", "Sem dado" = "⚪", "🟢")
  cat(sprintf("  %s %s — %s | cobertura %s dias | estoque %s | sugerido comprar %s un (%s)\n",
              icone, e$Produto, e$Status, fmt_num(e$Cobertura_Dias, 0), fmt_num(e$Estoque_Atual, 0),
              fmt_num(e$Qtd_Sugerida, 0), fmt_brl(e$Valor_Reposicao)))
}
cat(sprintf("Capital imobilizado em estoque (a custo): %s | Reposição sugerida total: %s\n",
            fmt_brl(capital_estoque), fmt_brl(valor_reposicao_total)))
