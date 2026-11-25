# 05_METRICAS.R — Agregações, KPIs, crescimento, produtos e estatística
# Requer: 01 a 04

cat("\n📈 Calculando métricas...\n")

# 5.1 AGREGAÇÃO DIÁRIA E MENSAL

df_diario <- df_Vendas %>%
  group_by(Data) %>%
  summarise(Receita = sum(`Total Venda`, na.rm = TRUE),
            Quantidade = sum(`Qtd Vendida`, na.rm = TRUE),
            Numero_Vendas = n(), .groups = "drop")

meses_seq <- seq(floor_date(min(df_Vendas$Data), "month"), floor_date(max(df_Vendas$Data), "month"), by = "month")

df_mensal <- df_Vendas %>%
  mutate(Mes = floor_date(Data, "month")) %>%
  group_by(Mes) %>%
  summarise(Receita = sum(`Total Venda`, na.rm = TRUE),
            Quantidade = sum(`Qtd Vendida`, na.rm = TRUE),
            Numero_Vendas = n(), .groups = "drop") %>%
  complete(Mes = meses_seq, fill = list(Receita = 0, Quantidade = 0, Numero_Vendas = 0)) %>%
  arrange(Mes) %>%
  mutate(Ticket_Medio = ifelse(Numero_Vendas > 0, Receita / Numero_Vendas, NA_real_),
         Mes_Nome = paste0(mes_nome_ptbr(Mes), "/", year(Mes)))

rot_mes <- rotulo_mes_abr(df_mensal$Mes)
df_mensal$Mes_Abr <- factor(rot_mes, levels = unique(rot_mes))

# 5.2 MÊS EM ANDAMENTO: sai das métricas e vira "ritmo" separado

mes_corrente <- floor_date(Sys.Date(), "month")
df_mes_parcial <- NULL
run_rate_parcial <- NA_real_

if (PAR$excluir_mes_corrente && max(df_mensal$Mes) >= mes_corrente) {
  df_mes_parcial <- df_mensal %>% filter(Mes == max(Mes))
  df_mensal <- df_mensal %>% filter(Mes < mes_corrente) %>% droplevels()
  dias_decorridos <- as.numeric(Sys.Date() - mes_corrente) + 1
  run_rate_parcial <- df_mes_parcial$Receita / dias_decorridos * days_in_month(mes_corrente)
  cat(sprintf("ℹ️  %s está em andamento (%g dias): fora das métricas; ritmo projetado %s.\n",
              df_mes_parcial$Mes_Nome, dias_decorridos, fmt_brl(run_rate_parcial)))
}

if (nrow(df_mensal) < 2) stop("São necessários ao menos 2 meses fechados de vendas para a análise.")
n_m <- nrow(df_mensal)

# 5.3 KPIs GERAIS

receita_total         <- sum(df_Vendas$`Total Venda`)
receita_total_fechada <- sum(df_mensal$Receita)
n_vendas_total        <- nrow(df_Vendas)
ticket_medio_geral    <- receita_total / n_vendas_total
receita_ultimo_mes    <- tail(df_mensal$Receita, 1)
mrr                   <- receita_ultimo_mes   # nome legado do script original

df_mensal <- df_mensal %>%
  mutate(Crescimento_Pct = c(NA, diff(Receita) / head(Receita, -1) * 100))
df_mensal$Crescimento_Pct[!is.finite(df_mensal$Crescimento_Pct)] <- NA

crescimento_medio   <- mean(df_mensal$Crescimento_Pct, na.rm = TRUE)
crescimento_mediano <- median(df_mensal$Crescimento_Pct, na.rm = TRUE)
cagr <- if (df_mensal$Receita[1] > 0 && df_mensal$Receita[n_m] > 0) {
  ((df_mensal$Receita[n_m] / df_mensal$Receita[1])^(1 / (n_m - 1)) - 1) * 100
} else NA_real_

media_mensal <- mean(df_mensal$Receita)
cv_receita   <- ifelse(media_mensal > 0, sd(df_mensal$Receita) / media_mensal * 100, NA_real_)

melhor_mes <- df_mensal %>% slice_max(Receita, n = 1, with_ties = FALSE)
pior_mes   <- df_mensal %>% slice_min(Receita, n = 1, with_ties = FALSE)

cat("\n=== RECEITA E TICKET ===\n")
cat(sprintf("Receita total (todas as vendas): %s\n", fmt_brl(receita_total)))
cat(sprintf("Receita meses fechados: %s | Último mês fechado: %s\n", fmt_brl(receita_total_fechada), fmt_brl(receita_ultimo_mes)))
cat(sprintf("Ticket médio (receita ÷ nº de vendas): %s\n", fmt_brl(ticket_medio_geral)))
cat(sprintf("Crescimento M/M — mediana: %s | média: %s | CAGR mensal: %s\n",
            fmt_pct(crescimento_mediano), fmt_pct(crescimento_medio), fmt_pct(cagr)))
cat(sprintf("Melhor mês: %s (%s) | Pior mês: %s (%s)\n",
            melhor_mes$Mes_Nome, fmt_brl(melhor_mes$Receita), pior_mes$Mes_Nome, fmt_brl(pior_mes$Receita)))
cat(sprintf("Variabilidade da receita (CV): %s\n", fmt_pct(cv_receita)))

# 5.4 PRODUTOS: receita, margem, concentração

lucro_total_estimado    <- sum(df_produtos_analise$Lucro_Base, na.rm = TRUE)
receita_produtos_total  <- sum(df_produtos_analise$Receita_Base, na.rm = TRUE)
receita_total_produtos  <- receita_produtos_total   # nome legado do script original
margem_bruta_total_pct  <- ifelse(receita_produtos_total > 0, lucro_total_estimado / receita_produtos_total * 100, NA_real_)
herfindahl              <- sum((df_produtos_analise$Pct_Receita / 100)^2, na.rm = TRUE) * 10000
top_produto             <- df_produtos_analise %>% slice_max(Receita_Base, n = 1, with_ties = FALSE)

cat(sprintf("\n=== PRODUTOS (receita %s) ===\n", fonte_receita))
for (i in seq_len(nrow(df_produtos_analise))) {
  pr <- df_produtos_analise[i, ]
  cat(sprintf("%d. %s — Receita %s (%s) | Margem %s | Lucro %s\n", i, pr$Produto,
              fmt_brl(pr$Receita_Base), fmt_pct(pr$Pct_Receita), fmt_pct(pr$Margem_Bruta_Pct), fmt_brl(pr$Lucro_Base)))
}
cat(sprintf("Lucro bruto total: %s (margem %s)\n", fmt_brl(lucro_total_estimado), fmt_pct(margem_bruta_total_pct)))
cat(sprintf("Concentração (HHI): %s", fmt_num(herfindahl, 0)))
if (herfindahl > PAR$hhi_alerta) cat(" ⚠️ alta concentração de receita\n") else cat(" ✓\n")

# 5.5 ESTATÍSTICA DESCRITIVA (meses fechados)

calcular_stats <- function(x) {
  tibble(Media = mean(x), Mediana = median(x), Desvio = sd(x), Minimo = min(x), Maximo = max(x))
}
stats_receita <- calcular_stats(df_mensal$Receita)
stats_ticket  <- calcular_stats(df_mensal$Ticket_Medio[!is.na(df_mensal$Ticket_Medio)])
