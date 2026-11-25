# ============================================================================
# 08_PREVISAO.R — Tendência, sazonalidade (só com histórico suficiente) e
#                 previsão com validação retroativa (backtest)
# ============================================================================

cat("\n🔮 Tendência e previsão...\n")

y     <- df_mensal$Receita
mes_y <- month(df_mensal$Mes)
h     <- PAR$horizonte
k_mm  <- max(1, min(PAR$janela, n_m))
meses_fut    <- seq(max(df_mensal$Mes), by = "month", length.out = h + 1)[-1]
mes_fut_num  <- month(meses_fut)

df_mensal$MA3 <- zoo::rollmean(df_mensal$Receita, k = min(3, n_m), fill = NA, align = "right")

# ----------------------------------------------------------------------
# 8.1 TENDÊNCIA LINEAR (R$ por MÊS)
# ----------------------------------------------------------------------

df_tend <- tibble(t = seq_len(n_m), Receita = y)
lm_receita <- lm(Receita ~ t, data = df_tend)
tendencia_coef <- unname(coef(lm_receita)["t"])
tendencia_r2   <- summary(lm_receita)$r.squared
tendencia_p    <- if (n_m >= 3) summary(lm_receita)$coefficients["t", "Pr(>|t|)"] else NA_real_

cat(sprintf("Tendência: %s por mês (R² = %.2f", fmt_brl(tendencia_coef), tendencia_r2))
if (!is.na(tendencia_p)) cat(sprintf("; p = %.3f", tendencia_p))
cat(")\n")
if (!is.na(tendencia_p) && tendencia_p > 0.10) cat("  ⚠️ tendência NÃO é estatisticamente significativa com este histórico.\n")

# ----------------------------------------------------------------------
# 8.2 SAZONALIDADE — só calculada com histórico suficiente
# ----------------------------------------------------------------------

df_sazonalidade <- NULL
if (n_m >= PAR$min_saz) {
  df_sazonalidade <- tibble(Mes_Num = mes_y, Receita = y) %>%
    group_by(Mes_Num) %>%
    summarise(Receita_Media = mean(Receita), N_Obs = n(), .groups = "drop") %>%
    mutate(Indice = Receita_Media / mean(y),
           Confianca = ifelse(n_m >= 24, "ok (2+ anos)", "indicativa (< 2 anos)"))
  cat(sprintf("Sazonalidade calculada (%d meses de histórico):\n", n_m))
  for (i in seq_len(nrow(df_sazonalidade))) {
    cat(sprintf("  %s: índice %.2f\n", mes_abr_ptbr(as.Date(paste0("2000-", df_sazonalidade$Mes_Num[i], "-01"))), df_sazonalidade$Indice[i]))
  }
} else {
  cat(sprintf("Sazonalidade NÃO calculada: histórico de %d meses (< %d). Com poucos meses, qualquer 'índice' mistura sazonalidade com ruído.\n", n_m, PAR$min_saz))
}

# ----------------------------------------------------------------------
# 8.3 MÉTODOS DE PREVISÃO
# ----------------------------------------------------------------------

ses_nivel <- function(y) {
  if (length(y) < 3) return(tail(y, 1))
  melhor <- Inf
  nivel_final <- tail(y, 1)
  for (a in seq(0.1, 0.9, by = 0.1)) {
    nivel <- y[1]; sse <- 0
    for (i in 2:length(y)) {
      sse <- sse + (y[i] - nivel)^2
      nivel <- a * y[i] + (1 - a) * nivel
    }
    if (sse < melhor) { melhor <- sse; nivel_final <- nivel }
  }
  nivel_final
}

prev_tendencia <- function(y, m, mf) {
  t <- seq_along(y)
  fit <- lm(y ~ t)
  pmax(as.numeric(predict(fit, data.frame(t = length(y) + seq_along(mf)))), 0)
}

prev_sazonal <- function(y, m, mf) {
  idx <- tapply(y, m, mean) / mean(y)
  idx_y <- as.numeric(idx[as.character(m)])
  idx_y[is.na(idx_y) | idx_y <= 0] <- 1
  ds <- y / idx_y
  t <- seq_along(ds)
  fit <- lm(ds ~ t)
  pred <- as.numeric(predict(fit, data.frame(t = length(y) + seq_along(mf))))
  idx_f <- as.numeric(idx[as.character(mf)])
  idx_f[is.na(idx_f)] <- 1
  pmax(pred * idx_f, 0)
}

metodos <- list(
  "Ingênuo (último mês)"   = function(y, m, mf) rep(tail(y, 1), length(mf)),
  "Média móvel"            = function(y, m, mf) rep(mean(tail(y, k_mm)), length(mf)),
  "Suavização exponencial" = function(y, m, mf) rep(ses_nivel(y), length(mf))
)
if (n_m >= 4)  metodos[["Tendência linear"]] <- prev_tendencia
if (n_m >= 24) metodos[["Tendência + sazonalidade"]] <- prev_sazonal

# ----------------------------------------------------------------------
# 8.4 BACKTEST (rolling origin, 1 passo à frente) e escolha do método
# ----------------------------------------------------------------------

df_backtest <- NULL
metodo_escolhido <- "Média móvel"
sigma <- if (n_m >= 2) sd(y) else NA_real_

if (n_m >= 4) {
  origem_min <- max(3, n_m - 5)
  origens <- origem_min:(n_m - 1)

  erros <- lapply(names(metodos), function(nm) {
    f <- metodos[[nm]]
    o <- if (nm == "Tendência + sazonalidade") origens[origens >= 12] else origens
    vapply(o, function(t) y[t + 1] - f(y[1:t], mes_y[1:t], mes_y[t + 1])[1], numeric(1))
  })
  names(erros) <- names(metodos)

  df_backtest <- tibble(
    Metodo  = names(erros),
    N_Teste = vapply(erros, length, integer(1)),
    MAE     = vapply(erros, function(e) mean(abs(e)), numeric(1)),
    RMSE    = vapply(erros, function(e) sqrt(mean(e^2)), numeric(1))
  ) %>%
    mutate(MAE_Pct_Media = MAE / mean(y) * 100) %>%
    arrange(MAE)

  metodo_escolhido <- df_backtest$Metodo[which.min(df_backtest$MAE)]
  sigma <- df_backtest$RMSE[df_backtest$Metodo == metodo_escolhido]

  cat(sprintf("\nBacktest (%d origens, previsão 1 mês à frente):\n", length(origens)))
  for (i in seq_len(nrow(df_backtest))) {
    cat(sprintf("  %s — MAE %s (%s da média)\n", df_backtest$Metodo[i], fmt_brl(df_backtest$MAE[i]), fmt_pct(df_backtest$MAE_Pct_Media[i])))
  }
} else {
  cat("\nHistórico curto (< 4 meses fechados): sem backtest; usando média móvel e desvio padrão histórico.\n")
}

# ----------------------------------------------------------------------
# 8.5 PREVISÃO FINAL com intervalo de ~80% (cresce com sqrt(horizonte))
# ----------------------------------------------------------------------

pred <- metodos[[metodo_escolhido]](y, mes_y, mes_fut_num)
z80  <- qnorm(0.90)
largura <- z80 * sigma * sqrt(seq_len(h))

df_previsao <- tibble(
  Mes = meses_fut,
  Mes_Nome = paste0(mes_nome_ptbr(meses_fut), "/", year(meses_fut)),
  Previsao = pred,
  Inferior_80 = pmax(0, pred - largura),
  Superior_80 = pred + largura,
  Metodo = metodo_escolhido
)

cat(sprintf("\nPrevisão (%s):\n", metodo_escolhido))
for (i in seq_len(nrow(df_previsao))) {
  cat(sprintf("  %s: %s (intervalo 80%%: %s a %s)\n", df_previsao$Mes_Nome[i], fmt_brl(df_previsao$Previsao[i]),
              fmt_brl(df_previsao$Inferior_80[i]), fmt_brl(df_previsao$Superior_80[i])))
}
if (n_m < 12) cat("  ⚠️ Menos de 12 meses de histórico: trate a previsão como referência, não como meta.\n")
