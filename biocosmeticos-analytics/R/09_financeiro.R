# 09_FINANCEIRO.R — Margem de contribuição, ponto de equilíbrio, capital de giro,
#                   fluxo de caixa (histórico e projetado) e runway
# Requer: 01 a 08. Custos fixos vêm do config.yml (financeiro.custos_fixos_mensais).

cat("\n💼 Análise financeira...\n")

financeiro_ok <- !is.na(PAR$custos_fixos)
pe_receita <- pe_unidades <- margem_seguranca_pct <- resultado_op_mensal <- NA_real_
saldo_atual <- runway_meses <- cobertura_custos_meses <- NA_real_
df_fluxo <- NULL
df_fluxo_proj <- NULL
cenarios_caixa <- NULL

# 9.1 MARGEM DE CONTRIBUIÇÃO (mix real de vendas)

base_fin <- df_produtos_analise %>% filter(Unidades_Base > 0, !is.na(Preco_Custo))
receita_base_fin <- sum(base_fin$Receita_Base)
cmv_base         <- sum(base_fin$Unidades_Base * base_fin$Preco_Custo)
unidades_base    <- sum(base_fin$Unidades_Base)

cmv_pct <- cmv_base / receita_base_fin
var_pct <- PAR$imposto + PAR$taxa
mc_pct  <- 1 - cmv_pct - var_pct
mc_unit_medio <- receita_base_fin * mc_pct / unidades_base

df_margem_contrib <- df_produtos_analise %>%
  transmute(
    Produto, Preco_Venda, Preco_Custo,
    Impostos_Taxas_Unit = Preco_Venda * var_pct,
    MC_Unit = Preco_Venda - Preco_Custo - Impostos_Taxas_Unit,
    MC_Pct  = ifelse(Preco_Venda > 0, MC_Unit / Preco_Venda * 100, NA_real_)
  )

receita_media_mensal <- mean(tail(df_mensal$Receita, k_mm))

cat(sprintf("CMV sobre a receita: %s | Impostos+taxas: %s | Margem de contribuição: %s\n",
            fmt_pct(cmv_pct * 100), fmt_pct(var_pct * 100), fmt_pct(mc_pct * 100)))
if (mc_pct <= 0) cat("  ❌ Margem de contribuição não positiva: não há ponto de equilíbrio possível com esse mix.\n")

# 9.2 PONTO DE EQUILÍBRIO

if (!financeiro_ok) {
  cat("ℹ️  financeiro.custos_fixos_mensais não informado: ponto de equilíbrio e fluxo de caixa ignorados.\n")
} else {
  if (PAR$custos_fixos == 0) cat("⚠️  Custos fixos = 0: ponto de equilíbrio não é informativo.\n")

  if (mc_pct > 0) {
    pe_receita  <- PAR$custos_fixos / mc_pct
    pe_unidades <- PAR$custos_fixos / mc_unit_medio
    margem_seguranca_pct <- ifelse(receita_media_mensal > 0, (receita_media_mensal - pe_receita) / receita_media_mensal * 100, NA_real_)
    resultado_op_mensal  <- receita_media_mensal * mc_pct - PAR$custos_fixos

    cat(sprintf("Ponto de equilíbrio: %s/mês (%s unidades)\n", fmt_brl(pe_receita), fmt_num(pe_unidades, 0)))
    cat(sprintf("Receita média (últimos %d meses): %s | Margem de segurança: %s\n", k_mm, fmt_brl(receita_media_mensal), fmt_pct(margem_seguranca_pct)))
    cat(sprintf("Resultado operacional mensal estimado: %s\n", fmt_brl(resultado_op_mensal)))
  }
}

# 9.3 CAPITAL DE GIRO (NCG) E CICLO FINANCEIRO

receita_dia <- receita_total / dias_periodo
cmv_dia     <- cmv_base / dias_periodo
valor_estoque_custo <- capital_estoque

pme <- ifelse(cmv_dia > 0, valor_estoque_custo / cmv_dia, NA_real_)
contas_receber <- receita_dia * PAR$pmr
fornecedores   <- cmv_dia * PAR$pmp
ncg <- contas_receber + valor_estoque_custo - fornecedores
ciclo_operacional <- pme + PAR$pmr
ciclo_financeiro  <- ciclo_operacional - PAR$pmp

cat(sprintf("\nPME (estoque): %s dias | PMR: %g | PMP: %g | Ciclo financeiro: %s dias\n",
            fmt_num(pme, 0), PAR$pmr, PAR$pmp, fmt_num(ciclo_financeiro, 0)))
cat(sprintf("Necessidade de capital de giro: %s (estoque %s + a receber %s − fornecedores %s)\n",
            fmt_brl(ncg), fmt_brl(valor_estoque_custo), fmt_brl(contas_receber), fmt_brl(fornecedores)))

# 9.4 FLUXO DE CAIXA: histórico (aproximado) e projeção por cenário

if (financeiro_ok) {
  f_pmr <- min(PAR$pmr / 30, 1)
  if (PAR$pmr > 30) cat("⚠️  Prazo de recebimento > 30 dias: o modelo limita o atraso a 1 mês.\n")

  df_fluxo <- df_mensal %>%
    transmute(
      Mes, Mes_Nome,
      Receita_Competencia = Receita,
      Entradas_Caixa = Receita * (1 - f_pmr) + dplyr::lag(Receita, default = 0) * f_pmr,
      CMV = Receita * cmv_pct,
      Impostos_Taxas = Receita * var_pct,
      Custos_Fixos = PAR$custos_fixos,
      Saidas = CMV + Impostos_Taxas + Custos_Fixos,
      Resultado_Competencia = Receita - Saidas,
      Resultado_Caixa = Entradas_Caixa - Saidas,
      Saldo_Acumulado = PAR$caixa_inicial + cumsum(Resultado_Caixa)
    )

  saldo_atual <- tail(df_fluxo$Saldo_Acumulado, 1)
  rec_ant     <- tail(df_mensal$Receita, 1)
  ultimo_mes  <- tail(df_mensal$Mes, 1)

  cenarios_caixa <- list(Base = df_previsao$Previsao,
                         Pessimista = df_previsao$Inferior_80,
                         Otimista = df_previsao$Superior_80)

  df_fluxo_proj <- bind_rows(lapply(names(cenarios_caixa), function(nm) {
    rec <- cenarios_caixa[[nm]]
    rec_prev <- c(rec_ant, head(rec, -1))
    entradas <- rec * (1 - f_pmr) + rec_prev * f_pmr
    saidas   <- rec * (cmv_pct + var_pct) + PAR$custos_fixos
    tibble(Cenario = nm, Mes = df_previsao$Mes, Receita = rec,
           Entradas_Caixa = entradas, Saidas = saidas,
           Resultado_Caixa = entradas - saidas,
           Saldo_Acumulado = saldo_atual + cumsum(entradas - saidas))
  }))

  queima_media <- mean(tail(df_fluxo$Resultado_Caixa, k_mm))
  runway_meses <- if (saldo_atual <= 0) 0 else if (queima_media < 0) saldo_atual / abs(queima_media) else Inf
  cobertura_custos_meses <- ifelse(PAR$custos_fixos > 0, saldo_atual / PAR$custos_fixos, NA_real_)

  cat(sprintf("\nSaldo de caixa acumulado (último mês fechado): %s\n", fmt_brl(saldo_atual)))
  cat(sprintf("Resultado de caixa médio (últimos %d meses): %s/mês\n", k_mm, fmt_brl(queima_media)))
  cat(sprintf("Cobertura de custos fixos: %s meses | Runway: %s\n", fmt_num(cobertura_custos_meses, 1),
              ifelse(is.infinite(runway_meses), "sem queima de caixa", paste(fmt_num(runway_meses, 1), "meses"))))

  fim_base <- df_fluxo_proj %>% filter(Cenario == "Base") %>% slice_tail(n = 1)
  fim_pess <- df_fluxo_proj %>% filter(Cenario == "Pessimista") %>% slice_tail(n = 1)
  cat(sprintf("Saldo projetado em %d meses — base: %s | pessimista: %s\n", h, fmt_brl(fim_base$Saldo_Acumulado), fmt_brl(fim_pess$Saldo_Acumulado)))
  cat(sprintf("Reposição sugerida de estoque: %s — %s\n", fmt_brl(valor_reposicao_total),
              ifelse(saldo_atual >= valor_reposicao_total, "o saldo atual cobre", "o saldo atual NÃO cobre")))
}

df_financeiro_resumo <- tibble(
  Indicador = c("CMV sobre receita (%)", "Impostos + taxas (%)", "Margem de contribuição (%)",
                "Margem de contribuição média por unidade (R$)", "Receita média mensal (R$)",
                "Ponto de equilíbrio (R$/mês)", "Ponto de equilíbrio (unidades/mês)",
                "Margem de segurança (%)", "Resultado operacional mensal (R$)",
                "PME (dias)", "PMR (dias)", "PMP (dias)", "Ciclo financeiro (dias)",
                "Necessidade de capital de giro (R$)", "Saldo de caixa atual (R$)",
                "Cobertura de custos fixos (meses)", "Runway (meses)"),
  Valor = c(cmv_pct * 100, var_pct * 100, mc_pct * 100, mc_unit_medio, receita_media_mensal,
            pe_receita, pe_unidades, margem_seguranca_pct, resultado_op_mensal,
            pme, PAR$pmr, PAR$pmp, ciclo_financeiro, ncg, saldo_atual,
            cobertura_custos_meses, ifelse(is.infinite(runway_meses), NA_real_, runway_meses))
)
