# 04_VALIDACAO.R — Qualidade dos dados: erros param a análise (se configurado),
#                  avisos seguem para o relatório

cat("\n🧪 Validando dados...\n")

alertas <- tibble(Nivel = character(), Modulo = character(), Mensagem = character())
add_alerta <- function(nivel, modulo, mensagem) {
  alertas <<- bind_rows(alertas, tibble(Nivel = nivel, Modulo = modulo, Mensagem = mensagem))
}

# --- Vendas ---------------------------------------------------------------
if (n_descartadas > 0) {
  add_alerta("aviso", "vendas", sprintf("%d de %d vendas descartadas por data ou valor inválido.", n_descartadas, n_vendas_brutas))
}

n_dup <- sum(duplicated(select(df_Vendas, Data, `Total Venda`, `Qtd Vendida`, Produto)))
if (n_dup > 0) add_alerta("aviso", "vendas", sprintf("%d venda(s) com data, valor, quantidade e produto idênticos (possível duplicidade).", n_dup))

if (any(df_Vendas$`Total Venda` < 0))  add_alerta("aviso", "vendas", "Há vendas com valor negativo (estornos?). Entram nas somas.")
if (any(df_Vendas$`Total Venda` == 0)) add_alerta("aviso", "vendas", "Há vendas com valor zero.")
if (any(df_Vendas$Data > Sys.Date()))  add_alerta("erro", "vendas", "Há vendas com data futura.")

if (nrow(df_Vendas) >= 10) {
  q <- quantile(df_Vendas$`Total Venda`, c(0.25, 0.75), na.rm = TRUE)
  limite <- q[2] + 3 * (q[2] - q[1])
  n_out <- sum(df_Vendas$`Total Venda` > limite)
  if (n_out > 0) add_alerta("aviso", "vendas", sprintf("%d venda(s) muito acima do padrão (> %s): confira digitação.", n_out, fmt_brl(limite)))
}

seq_meses <- seq(floor_date(min(df_Vendas$Data), "month"), floor_date(max(df_Vendas$Data), "month"), by = "month")
meses_com_venda <- unique(floor_date(df_Vendas$Data, "month"))
meses_vazios <- seq_meses[!seq_meses %in% meses_com_venda]
if (length(meses_vazios) > 0) {
  add_alerta("aviso", "vendas", paste0("Meses sem nenhuma venda (tratados como receita zero): ",
                                       paste(paste0(mes_nome_ptbr(meses_vazios), "/", year(meses_vazios)), collapse = ", ")))
}

# --- Cadastro de produtos -------------------------------------------------
p <- df_produtos_analise
if (any(duplicated(p$Produto)))                add_alerta("erro", "produtos", "Há produtos duplicados no cadastro.")
if (any(is.na(p$Preco_Venda) | p$Preco_Venda <= 0)) add_alerta("erro", "produtos", "Há produto sem preço de venda válido.")
if (any(is.na(p$Preco_Custo) | p$Preco_Custo <= 0)) add_alerta("aviso", "produtos", "Há produto sem custo válido (margens ficam incorretas).")
if (any(p$Preco_Venda < p$Preco_Custo, na.rm = TRUE)) add_alerta("aviso", "produtos", "Há produto com preço de venda menor que o custo (margem negativa).")
if (any(p$Estoque_Atual < 0, na.rm = TRUE))    add_alerta("erro", "produtos", "Há estoque atual negativo.")
if (any(is.na(p$Estoque_Atual)))               add_alerta("aviso", "produtos", "Há produto sem estoque atual informado.")
if (nrow(divergentes) > 0) {
  add_alerta("aviso", "estoque", sprintf("%d produto(s) com divergência entre estoque calculado e informado: %s.",
                                         nrow(divergentes), paste(divergentes$Produto, collapse = ", ")))
}

# --- Itens vendidos -------------------------------------------------------
if (!is.null(df_Itens) && nrow(df_Itens) > 0) {
  fora <- setdiff(unique(df_Itens$Produto), produtos_canonicos)
  if (length(fora) > 0) add_alerta("aviso", "itens", paste0("Produtos dos itens que não existem no cadastro: ", paste(fora, collapse = ", ")))

  soma_itens  <- sum(df_Itens$Total_Item, na.rm = TRUE)
  soma_vendas <- sum(df_Vendas$`Total Venda`, na.rm = TRUE)
  dif_pct <- abs(soma_itens - soma_vendas) / soma_vendas * 100
  if (is.finite(dif_pct) && dif_pct > 5) {
    add_alerta("aviso", "itens", sprintf("Soma dos itens (%s) difere do total de vendas (%s) em %.1f%%.",
                                         fmt_brl(soma_itens), fmt_brl(soma_vendas), dif_pct))
  }
}

if (nrow(alertas) == 0) {
  cat("  ✓ Nenhum problema encontrado.\n")
} else {
  for (i in seq_len(nrow(alertas))) {
    cat(sprintf("  %s [%s] %s\n", ifelse(alertas$Nivel[i] == "erro", "❌", "⚠️ "), alertas$Modulo[i], alertas$Mensagem[i]))
  }
}

if (PAR$parar_erro && any(alertas$Nivel == "erro")) {
  stop("Validação encontrou erros (validacao.parar_em_erro = true). Corrija os dados e rode novamente.")
}
