
# Requer: 03_dados.R já carregado (df_Vendas, df_produtos_analise)
# 4.1 AGREGAÇÃO TEMPORAL (baseada em Controle_Vendas: datas e totais)

df_diario <- df_Vendas %>%
  group_by(Data) %>%
  summarise(
    Receita = sum(`Total Venda`, na.rm = TRUE),
    Quantidade = sum(`Qtd Vendida`, na.rm = TRUE),
    Numero_Vendas = n(),
    Ticket_Medio = Receita / Numero_Vendas,
    .groups = "drop"
  ) %>%
  arrange(Data)

df_mensal <- df_Vendas %>%
  mutate(Mes = floor_date(Data, "month")) %>%
  group_by(Mes) %>%
  summarise(
    Receita = sum(`Total Venda`, na.rm = TRUE),
    Quantidade = sum(`Qtd Vendida`, na.rm = TRUE),
    Numero_Vendas = n(),
    Ticket_Medio = Receita / Numero_Vendas,
    .groups = "drop"
  ) %>%
  arrange(Mes) %>%
  mutate(
    Mes_Nome = paste0(mes_nome_ptbr(Mes), "/", year(Mes)),
    Mes_Abr  = factor(mes_abr_ptbr(Mes), levels = mes_abr_ptbr(Mes))
  )


# 4.2 KPIs PRINCIPAIS

cat("\n🎯 KPIs Principais:\n")

receita_total <- sum(df_mensal$Receita)
cat(sprintf("  Receita Total (transações): R$ %s\n",
            format(round(receita_total, 2), big.mark = ".", decimal.mark = ",")))

receita_total_produtos <- sum(df_produtos_analise$Receita_Estimada, na.rm = TRUE)
cat(sprintf("  Receita Estimada (estoque x preço de venda): R$ %s\n",
            format(round(receita_total_produtos, 2), big.mark = ".", decimal.mark = ",")))

if (any(!is.na(df_produtos_analise$Preco_Feira))) {
  receita_total_feira <- sum(df_produtos_analise$Receita_Estimada_Feira, na.rm = TRUE)
  cat(sprintf("  Receita Estimada (estoque x preço de feira): R$ %s\n",
              format(round(receita_total_feira, 2), big.mark = ".", decimal.mark = ",")))
}

diferenca_pct <- abs(receita_total - receita_total_produtos) / receita_total * 100
cat(sprintf("  Diferença entre os métodos: %.1f%% (esperado — combos, preço de feira, timing)\n", diferenca_pct))

mrr <- df_mensal %>% slice_tail(n = 1) %>% pull(Receita)
cat(sprintf("  MRR (última receita mensal): R$ %s\n",
            format(round(mrr, 2), big.mark = ".", decimal.mark = ",")))

ticket_medio_geral <- mean(df_mensal$Ticket_Medio)
cat(sprintf("  Ticket Médio Geral: R$ %s\n",
            format(round(ticket_medio_geral, 2), big.mark = ".", decimal.mark = ",")))

df_mensal <- df_mensal %>%
  mutate(Crescimento_Pct = c(NA, diff(Receita) / head(Receita, -1) * 100))
crescimento_medio <- mean(df_mensal$Crescimento_Pct[-1], na.rm = TRUE)
cat(sprintf("  Crescimento Médio M/M: %.2f%%\n", crescimento_medio))

melhor_mes <- df_mensal %>% slice_max(Receita, n = 1)
pior_mes   <- df_mensal %>% slice_min(Receita, n = 1)
cat(sprintf("  Melhor Mês: %s (R$ %s)\n", melhor_mes$Mes_Nome,
            format(round(melhor_mes$Receita, 2), big.mark = ".", decimal.mark = ",")))
cat(sprintf("  Pior Mês: %s (R$ %s)\n", pior_mes$Mes_Nome,
            format(round(pior_mes$Receita, 2), big.mark = ".", decimal.mark = ",")))

coef_variacao <- sd(df_mensal$Receita) / mean(df_mensal$Receita) * 100
cat(sprintf("  Coeficiente de Variação: %.2f%%\n", coef_variacao))

cat("\n  Produtos (por receita estimada):\n")
for (i in seq_len(nrow(df_produtos_analise))) {
  p <- df_produtos_analise[i, ]
  cat(sprintf("     %d. %s — R$ %s (%.1f%% da receita estimada)\n",
              i, p$Produto, format(round(p$Receita_Estimada, 2), big.mark = ".", decimal.mark = ","),
              p$Pct_Receita))
}

herfindahl <- sum((df_produtos_analise$Pct_Receita / 100)^2, na.rm = TRUE) * 10000
cat(sprintf("  Índice de Concentração (HHI): %.0f/10000\n", herfindahl))
if (herfindahl > 2500) cat("     ⚠️  Vendas concentradas em poucos produtos.\n")

cat("\n💰 Rentabilidade Estimada por Produto:\n")
print(df_produtos_analise %>%
  select(Produto, Preco_Custo, Preco_Venda, Margem_Bruta_Pct, Lucro_Estimado) %>%
  mutate(
    Preco_Custo = paste0("R$ ", format(round(Preco_Custo, 2), big.mark = ".", decimal.mark = ",")),
    Preco_Venda = paste0("R$ ", format(round(Preco_Venda, 2), big.mark = ".", decimal.mark = ",")),
    Margem_Bruta_Pct = paste0(round(Margem_Bruta_Pct, 1), "%"),
    Lucro_Estimado = paste0("R$ ", format(round(Lucro_Estimado, 2), big.mark = ".", decimal.mark = ","))
  ))

lucro_total_estimado <- sum(df_produtos_analise$Lucro_Estimado, na.rm = TRUE)
cat(sprintf("\n  Lucro Bruto Estimado (total): R$ %s\n",
            format(round(lucro_total_estimado, 2), big.mark = ".", decimal.mark = ",")))

# 4.3 ANÁLISE ESTATÍSTICA DESCRITIVA

cat("\n📊 ANÁLISE ESTATÍSTICA DESCRITIVA:\n")

calcular_stats <- function(x, nome = "") {
  x <- x[!is.na(x)]
  data.frame(
    Métrica = nome, N = length(x), Média = round(mean(x), 2), Mediana = round(median(x), 2),
    Mínimo = round(min(x), 2), Máximo = round(max(x), 2),
    `Desvio Padrão` = round(sd(x), 2), `Coef. Variação (%)` = round(sd(x) / mean(x) * 100, 1),
    Soma = round(sum(x), 2), check.names = FALSE
  )
}

stats_receita    <- calcular_stats(df_mensal$Receita, "Receita Mensal (R$)")
stats_quantidade <- calcular_stats(df_mensal$Quantidade, "Quantidade (un)")
stats_ticket     <- calcular_stats(df_mensal$Ticket_Medio, "Ticket Médio (R$)")
stats_vendas     <- calcular_stats(df_mensal$Numero_Vendas, "Nº de Vendas")

cat("\n--- RECEITA MENSAL ---\n"); print(stats_receita)
cat("\n--- QUANTIDADE VENDIDA ---\n"); print(stats_quantidade)
cat("\n--- TICKET MÉDIO ---\n"); print(stats_ticket)
cat("\n--- NÚMERO DE VENDAS ---\n"); print(stats_vendas)

# 4.4 ANÁLISE DE SAZONALIDADE

cat("\n🌊 ANÁLISE DE SAZONALIDADE:\n")

if (nrow(df_mensal) >= 3) {
  df_mensal <- df_mensal %>%
    mutate(
      MA2 = rollmean(Receita, k = 2, fill = NA, align = "center"),
      Indice_Sazonalidade = ifelse(is.na(MA2), Receita / mean(Receita), Receita / MA2)
    )

  cat(sprintf("  Índice de Sazonalidade Médio: %.3f\n", mean(df_mensal$Indice_Sazonalidade, na.rm = TRUE)))
  cat("  Interpretação: < 1 = Queda | = 1 = Normal | > 1 = Pico\n\n")
  print(df_mensal %>% select(Mes_Nome, Receita, Indice_Sazonalidade) %>%
        mutate(Indice_Sazonalidade = round(Indice_Sazonalidade, 3)))

  if (nrow(df_mensal) >= 4) {
    proximo_mes <- mean(df_mensal$Receita) * mean(df_mensal$Indice_Sazonalidade, na.rm = TRUE)
    cat(sprintf("\n📊 Prognóstico simples p/ próximo mês: R$ %s\n",
                format(round(proximo_mes, 2), big.mark = ".", decimal.mark = ",")))
  }
}

# 4.5 ANÁLISE DE TENDÊNCIA

cat("\n📈 ANÁLISE DE TENDÊNCIA:\n")
lm_receita <- lm(Receita ~ as.numeric(Mes), data = df_mensal)
cat(sprintf("  Coeficiente de Crescimento: R$ %.2f por mês\n", coef(lm_receita)[2]))
cat(sprintf("  R-squared: %.4f\n", summary(lm_receita)$r.squared))
cat(if (coef(lm_receita)[2] > 0) "  ✓ Tendência: CRESCIMENTO\n" else "  ✗ Tendência: QUEDA\n")
