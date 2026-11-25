# ============================================================================
# 02_LIMPEZA.R — Funções de limpeza de dados e formatação pt-BR
# ============================================================================

# Converte list-columns do googlesheets4 em vetor simples, preservando o
# alinhamento das linhas (um NULL vira NA em vez de ser descartado, que é
# o que unlist() faria e bagunçaria as linhas)
des_listar <- function(x) {
  if (is.list(x)) {
    sapply(x, function(v) if (is.null(v) || length(v) == 0) NA else as.character(v[[1]]))
  } else {
    x
  }
}

# Limpa valores monetários. Detecta automaticamente se o valor já veio
# numérico do Google Sheets (não mexe) ou é texto formatado "R$ 1.234,56"
# (aí sim trata ponto como milhar e vírgula como decimal).
limpar_moedas <- function(x) {
  x <- des_listar(x)
  x <- as.character(x)
  x <- gsub("R\\$", "", x)
  x <- gsub("[[:space:]]", "", x)

  tem_virgula <- str_detect(x, ",")
  tem_virgula[is.na(tem_virgula)] <- FALSE

  out <- rep(NA_real_, length(x))
  out[tem_virgula]  <- suppressWarnings(as.numeric(gsub(",", ".", gsub("\\.", "", x[tem_virgula]))))
  out[!tem_virgula] <- suppressWarnings(as.numeric(x[!tem_virgula]))
  out
}

# Encontra o nome real de uma coluna a partir de padrões (regex), já que
# não temos certeza dos nomes exatos das colunas nas planilhas
detectar_coluna <- function(df, padroes) {
  nomes <- names(df)
  nomes_lower <- str_to_lower(nomes)
  for (padrao in padroes) {
    idx <- which(str_detect(nomes_lower, padrao))
    if (length(idx) > 0) return(nomes[idx[1]])
  }
  NA_character_
}

# Nomes de mês/dia em pt-BR, sem depender do locale do sistema operacional
mes_nome_ptbr <- function(datas) {
  nomes <- c("Janeiro","Fevereiro","Março","Abril","Maio","Junho",
             "Julho","Agosto","Setembro","Outubro","Novembro","Dezembro")
  nomes[month(datas)]
}
mes_abr_ptbr <- function(datas) {
  abr <- c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez")
  abr[month(datas)]
}
dia_semana_ptbr <- function(datas) {
  dias <- c("Segunda","Terça","Quarta","Quinta","Sexta","Sábado","Domingo")
  dias[wday(datas, week_start = 1)]
}

# ============================================================================
# EXTENSÕES DA V2
# ============================================================================

# Usa o nome de coluna do config.yml se preenchido; senão detecta por regex
col_cfg <- function(valor, df, padroes) {
  if (!is.null(valor) && nzchar(valor)) return(valor)
  detectar_coluna(df, padroes)
}

fmt_brl <- function(x, digitos = 2) {
  ifelse(is.na(x), "—",
         paste0("R$ ", format(round(x, digitos), big.mark = ".", decimal.mark = ",",
                              nsmall = digitos, trim = TRUE)))
}

fmt_pct <- function(x, digitos = 1) {
  ifelse(is.na(x), "—",
         paste0(format(round(x, digitos), decimal.mark = ",", nsmall = digitos, trim = TRUE), "%"))
}

fmt_num <- function(x, digitos = 1) {
  ifelse(is.na(x), "—", format(round(x, digitos), big.mark = ".", decimal.mark = ",",
                               nsmall = digitos, trim = TRUE))
}

# Rótulo "Jan" ou "Jan/27" (inclui o ano se o período cruza mais de um ano)
rotulo_mes_abr <- function(meses) {
  r <- mes_abr_ptbr(meses)
  if (length(unique(year(meses))) > 1) r <- paste0(r, "/", format(meses, "%y"))
  r
}
