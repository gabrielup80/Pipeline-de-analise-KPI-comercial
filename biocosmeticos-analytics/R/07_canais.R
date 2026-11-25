# 07_CANAIS.R — Mix de vendas por canal (feira, site, redes sociais etc.)
# Usa a aba de itens (receita, unidades e margem) ou a coluna de canal das vendas.

cat("\n🛒 Analisando canais de venda...\n")

df_canais <- NULL
fonte_canais <- NA_character_

if (!is.null(df_Itens) && any(!is.na(df_Itens$Canal))) {
  fonte_canais <- "aba de itens vendidos"
  df_canais <- df_Itens %>%
    left_join(select(df_produtos_analise, Produto, Preco_Custo), by = "Produto") %>%
    mutate(Custo_Item = Quantidade * Preco_Custo) %>%
    group_by(Canal) %>%
    summarise(Receita = sum(Total_Item, na.rm = TRUE),
              Unidades = sum(Quantidade, na.rm = TRUE),
              Itens = n(),
              Lucro_Bruto = sum(Total_Item - Custo_Item, na.rm = TRUE), .groups = "drop") %>%
    mutate(Pct_Receita = Receita / sum(Receita) * 100,
           Margem_Bruta_Pct = ifelse(Receita > 0, Lucro_Bruto / Receita * 100, NA_real_),
           Preco_Medio_Unidade = ifelse(Unidades > 0, Receita / Unidades, NA_real_)) %>%
    arrange(desc(Receita))
} else if (tem_canal_vendas) {
  fonte_canais <- "controle de vendas"
  df_canais <- df_Vendas %>%
    group_by(Canal) %>%
    summarise(Receita = sum(`Total Venda`, na.rm = TRUE),
              Unidades = sum(`Qtd Vendida`, na.rm = TRUE),
              Vendas = n(), .groups = "drop") %>%
    mutate(Pct_Receita = Receita / sum(Receita) * 100,
           Ticket_Medio = Receita / Vendas) %>%
    arrange(desc(Receita))
}

if (is.null(df_canais)) {
  cat("  (sem coluna de canal nas vendas nem na aba de itens: análise de canais ignorada)\n")
} else {
  cat(sprintf("Fonte: %s\n", fonte_canais))
  for (i in seq_len(nrow(df_canais))) {
    cn <- df_canais[i, ]
    extra <- if ("Margem_Bruta_Pct" %in% names(cn)) sprintf(" | margem %s", fmt_pct(cn$Margem_Bruta_Pct)) else sprintf(" | ticket %s", fmt_brl(cn$Ticket_Medio))
    cat(sprintf("  %s — %s (%s)%s\n", cn$Canal, fmt_brl(cn$Receita), fmt_pct(cn$Pct_Receita), extra))
  }
}
