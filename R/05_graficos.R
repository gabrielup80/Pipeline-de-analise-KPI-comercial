# 05_GRAFICOS.R — Todos os gráficos do relatório
# Requer: 04_metricas.R já carregado (df_mensal, df_diario, df_produtos_analise)

cat("\n📊 Gerando gráficos...\n")

# --- 01: Evolução da Receita Mensal ---
g1 <- ggplot(df_mensal, aes(x = Mes, y = Receita)) +
  geom_line(size = 1.2, color = "#2E86AB") +
  geom_point(size = 3, color = "#2E86AB") +
  geom_smooth(method = "lm", se = TRUE, fill = "#A23B72", alpha = 0.15, color = "#A23B72") +
  scale_y_continuous(labels = scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ",")) +
  labs(title = "Evolução da Receita Mensal", subtitle = "Com linha de tendência", x = "Período", y = "Receita (R$)") +
  tema_custom()
salvar_grafico(g1, "01_receita_mensal")

# --- 02: Receita vs Ticket Médio ---
g2 <- ggplot(df_mensal, aes(x = Mes_Abr)) +
  geom_col(aes(y = Receita), fill = "#2E86AB", alpha = 0.8) +
  geom_line(aes(y = Ticket_Medio * (max(Receita) / max(Ticket_Medio)), group = 1), color = "#A23B72", size = 1.2) +
  geom_point(aes(y = Ticket_Medio * (max(Receita) / max(Ticket_Medio))), color = "#A23B72", size = 2.5) +
  scale_y_continuous(
    name = "Receita (R$)",
    labels = scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ","),
    sec.axis = sec_axis(~. / (max(df_mensal$Receita) / max(df_mensal$Ticket_Medio)), name = "Ticket Médio (R$)",
                        labels = scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ","))
  ) +
  labs(title = "Receita Mensal vs Ticket Médio", x = "Mês") +
  tema_custom() +
  theme(axis.title.y.right = element_text(color = "#A23B72"), axis.text.y.right = element_text(color = "#A23B72"))
salvar_grafico(g2, "02_receita_vs_ticket")

# --- 03: Quantidade Vendida ---
g3 <- ggplot(df_mensal, aes(x = Mes_Abr, y = Quantidade, fill = Quantidade)) +
  geom_col() +
  scale_fill_gradient(low = "#A23B72", high = "#F18F01") +
  labs(title = "Quantidade Vendida por Mês", x = "Mês", y = "Quantidade (unidades)") +
  tema_custom()
salvar_grafico(g3, "03_quantidade_mensal")

# --- 04: Receita Estimada por Produto ---
g4 <- df_produtos_analise %>%
  ggplot(aes(x = reorder(Produto, Receita_Estimada), y = Receita_Estimada, fill = Pct_Receita)) +
  geom_col() +
  scale_fill_gradient(low = "#2E86AB", high = "#F18F01", name = "% Receita") +
  scale_y_continuous(labels = scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ",")) +
  coord_flip() +
  labs(title = "Receita Estimada por Produto", subtitle = "Saídas de estoque x preço de venda",
       x = "Produto", y = "Receita Estimada (R$)") +
  tema_custom()
salvar_grafico(g4, "04_produtos_receita", altura = 6)

# --- 05: Unidades Vendidas por Produto ---
g5 <- df_produtos_analise %>%
  ggplot(aes(x = reorder(Produto, Saidas), y = Saidas)) +
  geom_col(fill = "#A23B72") +
  coord_flip() +
  labs(title = "Unidades Vendidas por Produto", subtitle = "Baseado em saídas de estoque",
       x = "Produto", y = "Quantidade (unidades)") +
  tema_custom()
salvar_grafico(g5, "05_produtos_quantidade", altura = 6)

# --- 06: Distribuição de Receita (Pizza) ---
g6 <- df_produtos_analise %>%
  ggplot(aes(x = "", y = Pct_Receita, fill = Produto)) +
  geom_col(width = 1, color = "white", size = 1.5) +
  coord_polar(theta = "y") +
  theme_void() +
  theme(legend.position = "right", legend.text = element_text(size = 9)) +
  geom_text(aes(label = paste0(round(Pct_Receita, 1), "%")), position = position_stack(vjust = 0.5),
            size = 4, fontface = "bold") +
  labs(title = "Distribuição de Receita por Produto")
salvar_grafico(g6, "06_distribuicao_produtos")

# --- 07: Giro de Estoque ---
g7 <- df_produtos_analise %>%
  ggplot(aes(x = reorder(Produto, Giro_Estoque_Pct), y = Giro_Estoque_Pct)) +
  geom_col(fill = "#F18F01") +
  geom_text(aes(label = paste0(round(Giro_Estoque_Pct, 0), "%")), hjust = -0.1, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(limits = c(0, max(df_produtos_analise$Giro_Estoque_Pct, na.rm = TRUE) * 1.15)) +
  labs(title = "Giro de Estoque por Produto", subtitle = "% do estoque inicial já vendido",
       x = "Produto", y = "Giro de Estoque (%)") +
  tema_custom()
salvar_grafico(g7, "07_giro_estoque", altura = 6)

# --- 08: Preço Venda vs Preço Feira (só se houver dados de feira) ---
if (any(!is.na(df_produtos_analise$Preco_Feira))) {
  df_g8 <- df_produtos_analise %>%
    select(Produto, Preco_Venda, Preco_Feira) %>%
    pivot_longer(cols = c(Preco_Venda, Preco_Feira), names_to = "Tipo", values_to = "Preco") %>%
    mutate(Tipo = ifelse(Tipo == "Preco_Venda", "Preço Padrão", "Preço Feira"))

  g8 <- ggplot(df_g8, aes(x = Produto, y = Preco, fill = Tipo)) +
    geom_col(position = "dodge") +
    scale_y_continuous(labels = scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ",")) +
    scale_fill_manual(values = c("Preço Padrão" = "#2E86AB", "Preço Feira" = "#F18F01")) +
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
  geom_line(size = 1.2, color = "#A23B72") +
  geom_point(size = 3, color = "#A23B72") +
  geom_hline(aes(yintercept = mean(Ticket_Medio)), linetype = "dashed", color = "#F18F01", size = 1) +
  scale_y_continuous(labels = scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ",")) +
  labs(title = "Evolução do Ticket Médio", subtitle = "Com linha de média geral", x = "Período", y = "Ticket Médio (R$)") +
  tema_custom()
salvar_grafico(g10, "10_ticket_medio")

# --- 11: Heatmap Diário (pt-BR) ---
df_heatmap <- df_diario %>%
  mutate(
    Semana = week(Data),
    Dia_Semana = factor(dia_semana_ptbr(Data),
                        levels = c("Segunda","Terça","Quarta","Quinta","Sexta","Sábado","Domingo")),
    Mes_Fac = factor(mes_nome_ptbr(Data), levels = unique(mes_nome_ptbr(Data[order(Data)])))
  )

g11 <- ggplot(df_heatmap, aes(x = Dia_Semana, y = factor(Semana), fill = Receita)) +
  geom_tile(color = "white", size = 0.5) +
  scale_fill_gradient(low = "#E8F4F8", high = "#2E86AB",
                      labels = scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ","),
                      name = "Receita") +
  facet_wrap(~Mes_Fac, scales = "free") +
  labs(title = "Mapa de Calor de Vendas — Receita Diária por Dia da Semana", x = "Dia da Semana", y = "Semana do Ano") +
  tema_custom() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
salvar_grafico(g11, "11_heatmap_diario", altura = 8)

# --- 12: Boxplot mensal (pt-BR) ---
g12 <- df_Vendas %>%
  mutate(Mes_Fac = factor(mes_abr_ptbr(Data), levels = unique(mes_abr_ptbr(Data[order(Data)])))) %>%
  ggplot(aes(x = Mes_Fac, y = `Total Venda`, fill = Mes_Fac)) +
  geom_boxplot(alpha = 0.7) +
  scale_y_continuous(labels = scales::label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ",")) +
  labs(title = "Distribuição de Valores por Venda — Por Mês",
       subtitle = "Caixa mostra Q1, mediana, Q3. Pontos são possíveis outliers", x = "Mês", y = "Valor da Venda (R$)") +
  tema_custom() + theme(legend.position = "none")
salvar_grafico(g12, "12_boxplot_vendas", altura = 6)
