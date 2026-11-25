# 10_GRAFICOS.R — Todos os gráficos do relatório
# Requer: 01 a 09

cat("\n📊 Gerando gráficos...\n")

brl <- scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ",")
subt_fonte <- paste("Receita", fonte_receita)

# --- 01: Evolução da Receita Mensal + previsão ---
g1 <- ggplot(df_mensal, aes(x = Mes, y = Receita)) +
  geom_ribbon(data = df_previsao, aes(x = Mes, ymin = Inferior_80, ymax = Superior_80),
              inherit.aes = FALSE, fill = "#F18F01", alpha = 0.2) +
  geom_line(data = df_previsao, aes(x = Mes, y = Previsao), inherit.aes = FALSE,
            color = "#F18F01", linetype = "dashed", linewidth = 1) +
  geom_line(linewidth = 1.2, color = "#2E86AB") +
  geom_point(size = 3, color = "#2E86AB") +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fill = "#A23B72", alpha = 0.15, color = "#A23B72") +
  scale_y_continuous(labels = brl) +
  labs(title = "Evolução da Receita Mensal",
       subtitle = sprintf("Meses fechados, tendência (rosa) e previsão (%s, intervalo 80%%)", metodo_escolhido),
       x = "Período", y = "Receita (R$)") +
  tema_custom()
if (!is.null(df_mes_parcial)) {
  g1 <- g1 + geom_point(data = df_mes_parcial, aes(x = Mes, y = Receita), inherit.aes = FALSE,
                        shape = 1, size = 4, color = "gray40")
}
salvar_grafico(g1, "01_receita_mensal")

# --- 02: Receita e Ticket Médio (painéis separados, sem eixo duplo) ---
g2a <- ggplot(df_mensal, aes(x = Mes_Abr, y = Receita)) +
  geom_col(fill = "#2E86AB", alpha = 0.8) +
  scale_y_continuous(labels = brl) +
  labs(title = "Receita Mensal vs Ticket Médio", x = NULL, y = "Receita (R$)") +
  tema_custom()
g2b <- ggplot(df_mensal, aes(x = Mes_Abr, y = Ticket_Medio, group = 1)) +
  geom_line(linewidth = 1.2, color = "#A23B72") +
  geom_point(size = 2.5, color = "#A23B72") +
  scale_y_continuous(labels = brl) +
  labs(x = "Mês", y = "Ticket Médio (R$)") +
  tema_custom()
salvar_painel(gridExtra::arrangeGrob(g2a, g2b, ncol = 1, heights = c(1.2, 1)), "02_receita_vs_ticket", altura = 9)

# --- 03: Quantidade Vendida ---
g3 <- ggplot(df_mensal, aes(x = Mes_Abr, y = Quantidade, fill = Quantidade)) +
  geom_col() +
  scale_fill_gradient(low = "#A23B72", high = "#F18F01") +
  labs(title = "Quantidade Vendida por Mês", x = "Mês", y = "Quantidade (unidades)") +
  tema_custom()
salvar_grafico(g3, "03_quantidade_mensal")

# --- 04: Receita por Produto ---
g4 <- df_produtos_analise %>%
  ggplot(aes(x = reorder(Produto, Receita_Base), y = Receita_Base, fill = Pct_Receita)) +
  geom_col() +
  scale_fill_gradient(low = "#2E86AB", high = "#F18F01", name = "% Receita") +
  scale_y_continuous(labels = brl) +
  coord_flip() +
  labs(title = "Receita por Produto", subtitle = subt_fonte, x = "Produto", y = "Receita (R$)") +
  tema_custom()
salvar_grafico(g4, "04_produtos_receita", altura = 6)

# --- 05: Unidades Vendidas por Produto ---
g5 <- df_produtos_analise %>%
  ggplot(aes(x = reorder(Produto, Unidades_Base), y = Unidades_Base)) +
  geom_col(fill = "#A23B72") +
  coord_flip() +
  labs(title = "Unidades Vendidas por Produto",
       subtitle = ifelse(is.na(df_produtos_analise$Receita_Real[1]) , "Baseado em saídas de estoque", "Baseado na aba de itens vendidos"),
       x = "Produto", y = "Quantidade (unidades)") +
  tema_custom()
salvar_grafico(g5, "05_produtos_quantidade", altura = 6)

# --- 06: Pareto de receita (substitui a pizza) ---
df_pareto <- df_produtos_analise %>%
  arrange(desc(Receita_Base)) %>%
  mutate(Acumulado = cumsum(Pct_Receita), Produto = factor(Produto, levels = Produto))
g6 <- ggplot(df_pareto, aes(x = Produto)) +
  geom_col(aes(y = Pct_Receita), fill = "#2E86AB") +
  geom_line(aes(y = Acumulado, group = 1), color = "#A23B72", linewidth = 1.2) +
  geom_point(aes(y = Acumulado), color = "#A23B72", size = 2.5) +
  geom_text(aes(y = Pct_Receita, label = paste0(round(Pct_Receita, 1), "%")), vjust = -0.5, fontface = "bold") +
  scale_y_continuous(limits = c(0, 105), labels = function(x) paste0(x, "%")) +
  labs(title = "Pareto de Receita por Produto", subtitle = "Barras: % da receita | Linha: % acumulado",
       x = NULL, y = "% da receita") +
  tema_custom() + theme(axis.text.x = element_text(angle = 30, hjust = 1))
salvar_grafico(g6, "06_pareto_produtos")

# --- 07: Giro de Estoque ---
df_g7 <- df_produtos_analise %>% filter(!is.na(Giro_Estoque_Pct))
if (nrow(df_g7) > 0) {
  g7 <- ggplot(df_g7, aes(x = reorder(Produto, Giro_Estoque_Pct), y = Giro_Estoque_Pct)) +
    geom_col(fill = "#F18F01") +
    geom_text(aes(label = paste0(round(Giro_Estoque_Pct, 0), "%")), hjust = -0.1, fontface = "bold") +
    coord_flip() +
    scale_y_continuous(limits = c(0, max(df_g7$Giro_Estoque_Pct) * 1.15)) +
    labs(title = "Giro de Estoque por Produto", subtitle = "% do estoque disponível (inicial + entradas) já vendido",
         x = "Produto", y = "Giro de Estoque (%)") +
    tema_custom()
  salvar_grafico(g7, "07_giro_estoque", altura = 6)
}

# --- 08: Preço Venda vs Preço Feira (cenário, só se houver dados) ---
if (any(!is.na(df_produtos_analise$Preco_produtos_FEIRA ))) {
  df_g8 <- df_produtos_analise %>%
    select(Produto, Preco_Venda, Preco_Feira) %>%
    pivot_longer(cols = c(Preco_Venda, Preco_Feira), names_to = "Tipo", values_to = "Preco") %>%
    mutate(Tipo = ifelse(Tipo == "Preco_Venda", "Preço Padrão", "Preco_produtos_Feira"))

  g8 <- ggplot(df_g8, aes(x = Produto, y = Preco, fill = Tipo)) +
    geom_col(position = "dodge") +
    scale_y_continuous(labels = brl) +
    scale_fill_manual(values = c("Preço Padrão" = "#2E86AB", "Preco_produtos_Feira" = "#F18F01")) +
    coord_flip() +
    labs(title = "Preço de Venda: Padrão vs. Feira", x = "Produto", y = "Preço (R$)", fill = "") +
    tema_custom()
  salvar_grafico(g8, "08_preco_venda_vs_feira", altura = 6)
} else {
  cat("\n⚠️  Gráfico Preço Feira não gerado — nenhum preço de feira encontrado/cruzado.\n")
}

# --- 09: Número de Transações por Mês ---
g9 <- ggplot(df_mensal, aes(x = Mes_Abr, y = Numero_Vendas, fill = Numero_Vendas)) +
  geom_col() +
  scale_fill_gradient(low = "#2E86AB", high = "#F18F01") +
  geom_text(aes(label = Numero_Vendas), vjust = -0.5, fontface = "bold") +
  labs(title = "Número de Transações por Mês", x = "Mês", y = "Número de Vendas") +
  tema_custom()
salvar_grafico(g9, "09_numero_vendas")

# --- 10: Ticket Médio Mensal ---
g10 <- ggplot(df_mensal, aes(x = Mes, y = Ticket_Medio)) +
  geom_line(linewidth = 1.2, color = "#A23B72") +
  geom_point(size = 3, color = "#A23B72") +
  geom_hline(yintercept = ticket_medio_geral, linetype = "dashed", color = "#F18F01", linewidth = 1) +
  scale_y_continuous(labels = brl) +
  labs(title = "Evolução do Ticket Médio", subtitle = "Linha tracejada: ticket médio geral (receita ÷ nº de vendas)",
       x = "Período", y = "Ticket Médio (R$)") +
  tema_custom()
salvar_grafico(g10, "10_ticket_medio")

# --- 11: Heatmap Diário (pt-BR) ---
df_heatmap <- df_diario %>%
  mutate(
    Semana = week(Data),
    Dia_Semana = factor(dia_semana_ptbr(Data),
                        levels = c("Segunda", "Terça", "Quarta", "Quinta", "Sexta", "Sábado", "Domingo")),
    Rot = paste0(mes_nome_ptbr(Data), "/", year(Data)),
    Mes_Fac = factor(Rot, levels = unique(Rot[order(Data)]))
  )

g11 <- ggplot(df_heatmap, aes(x = Dia_Semana, y = factor(Semana), fill = Receita)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_gradient(low = "#E8F4F8", high = "#2E86AB", labels = brl, name = "Receita") +
  facet_wrap(~Mes_Fac, scales = "free") +
  labs(title = "Mapa de Calor de Vendas — Receita Diária por Dia da Semana", x = "Dia da Semana", y = "Semana do Ano") +
  tema_custom() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
salvar_grafico(g11, "11_heatmap_diario", altura = 8)

# --- 12: Boxplot mensal (pt-BR) ---
g12 <- df_Vendas %>%
  mutate(Rot = paste0(mes_abr_ptbr(Data), "/", format(Data, "%y")),
         Mes_Fac = factor(Rot, levels = unique(Rot[order(Data)]))) %>%
  ggplot(aes(x = Mes_Fac, y = `Total Venda`, fill = Mes_Fac)) +
  geom_boxplot(alpha = 0.7) +
  scale_y_continuous(labels = brl) +
  labs(title = "Distribuição de Valores por Venda — Por Mês",
       subtitle = "Caixa mostra Q1, mediana, Q3. Pontos são possíveis outliers", x = "Mês", y = "Valor da Venda (R$)") +
  tema_custom() + theme(legend.position = "none")
salvar_grafico(g12, "12_boxplot_vendas", altura = 6)

# --- 13: Cobertura de estoque (dias) ---
cores_status <- c("RUPTURA" = "#C0392B", "Repor agora" = "#E67E22", "Atenção" = "#F1C40F",
                  "OK" = "#27AE60", "Excesso" = "#2E86AB", "Sem giro" = "gray60", "Sem dado" = "gray80")
df_g13 <- df_estoque %>% filter(!is.na(Cobertura_Dias))
if (nrow(df_g13) > 0) {
  g13 <- ggplot(df_g13, aes(x = reorder(Produto, Cobertura_Dias), y = Cobertura_Dias, fill = Status)) +
    geom_col() +
    geom_hline(yintercept = lead_seg, linetype = "dashed", color = "gray30") +
    geom_text(aes(label = round(Cobertura_Dias, 0)), hjust = -0.2, fontface = "bold") +
    coord_flip() +
    scale_fill_manual(values = cores_status) +
    labs(title = "Cobertura de Estoque (dias de venda)",
         subtitle = sprintf("Linha tracejada: lead time + segurança (%g dias)", lead_seg), x = "Produto", y = "Dias") +
    tema_custom()
  salvar_grafico(g13, "13_cobertura_estoque", altura = 6)
}

# --- 14: Fluxo de caixa (histórico + cenários) ---
if (!is.null(df_fluxo)) {
  proj_plot <- bind_rows(
    df_fluxo_proj,
    tibble(Cenario = names(cenarios_caixa), Mes = ultimo_mes, Saldo_Acumulado = saldo_atual)
  )
  g14 <- ggplot() +
    geom_col(data = df_fluxo, aes(x = Mes, y = Resultado_Caixa), fill = "#2E86AB", alpha = 0.45, width = 20) +
    geom_line(data = df_fluxo, aes(x = Mes, y = Saldo_Acumulado), linewidth = 1.2, color = "#2E86AB") +
    geom_line(data = proj_plot, aes(x = Mes, y = Saldo_Acumulado, color = Cenario, group = Cenario),
              linetype = "dashed", linewidth = 1) +
    geom_hline(yintercept = 0, color = "gray40") +
    scale_color_manual(values = c(Base = "#F18F01", Pessimista = "#C0392B", Otimista = "#27AE60")) +
    scale_y_continuous(labels = brl) +
    labs(title = "Fluxo de Caixa: resultado mensal e saldo acumulado",
         subtitle = "Barras: resultado de caixa do mês | Linha: saldo | Tracejado: cenários projetados",
         x = "Período", y = "R$", color = "Cenário") +
    tema_custom()
  salvar_grafico(g14, "14_fluxo_caixa")
}

# --- 15: Ponto de equilíbrio ---
if (!is.na(pe_receita)) {
  df_g15 <- tibble(Item = factor(c("Custos fixos", "Ponto de equilíbrio", "Receita média mensal"),
                                 levels = c("Custos fixos", "Ponto de equilíbrio", "Receita média mensal")),
                   Valor = c(PAR$custos_fixos, pe_receita, receita_media_mensal))
  g15 <- ggplot(df_g15, aes(x = Item, y = Valor, fill = Item)) +
    geom_col(width = 0.6) +
    geom_text(aes(label = fmt_brl(Valor)), vjust = -0.5, fontface = "bold") +
    scale_fill_manual(values = c("gray60", "#F18F01", "#2E86AB")) +
    scale_y_continuous(labels = brl, expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Ponto de Equilíbrio vs Receita Média Mensal",
         subtitle = sprintf("Margem de segurança: %s", fmt_pct(margem_seguranca_pct)), x = NULL, y = "R$") +
    tema_custom() + theme(legend.position = "none")
  salvar_grafico(g15, "15_ponto_equilibrio", altura = 6)
}

# --- 16: Mix por canal ---
if (!is.null(df_canais)) {
  g16 <- ggplot(df_canais, aes(x = reorder(Canal, Receita), y = Receita)) +
    geom_col(fill = "#2E86AB") +
    geom_text(aes(label = paste0(fmt_brl(Receita), " (", round(Pct_Receita, 1), "%)")), hjust = -0.05, fontface = "bold") +
    coord_flip() +
    scale_y_continuous(labels = brl, expand = expansion(mult = c(0, 0.35))) +
    labs(title = "Receita por Canal de Venda", subtitle = paste("Fonte:", fonte_canais), x = NULL, y = "Receita (R$)") +
    tema_custom()
  salvar_grafico(g16, "16_mix_canais", altura = 6)
}
