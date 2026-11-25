source("R/01_setup.R", encoding = "UTF-8")
source("R/02_limpeza.R", encoding = "UTF-8")
library(plumber)

#* @filter cors
function(req, res) {
  res$setHeader("Access-Control-Allow-Origin", Sys.getenv("SITE_ORIGEM", "*"))
  res$setHeader("Access-Control-Allow-Headers", "Content-Type, X-API-Token")
  res$setHeader("Access-Control-Allow-Methods", "POST, OPTIONS")
  if (req$REQUEST_METHOD == "OPTIONS") {
    res$status <- 200
    return(list())
  }
  plumber::forward()
}

#* @post /venda
function(req, res) {
  token <- Sys.getenv("API_TOKEN")
  if (!nzchar(token) || !identical(req$HTTP_X_API_TOKEN, token)) {
    res$status <- 401
    return(list(erro = "nao autorizado"))
  }
  b <- req$body
  if (is.null(b$produto) || is.null(b$valor)) {
    res$status <- 400
    return(list(erro = "produto e valor sao obrigatorios"))
  }

  cab <- names(read_sheet(cfg$planilha$id, sheet = cfg$abas$vendas, n_max = 0))
  df0 <- as.data.frame(matrix(NA, 0, length(cab), dimnames = list(NULL, cab)))
  cv <- cfg$colunas$vendas
  c_data  <- col_cfg(cv$data,       df0, c("^data"))
  c_total <- col_cfg(cv$total,      df0, c("total", "valor"))
  c_qtd   <- col_cfg(cv$quantidade, df0, c("qtd", "quant"))
  c_prod  <- col_cfg(cv$produto,    df0, c("^produto", "produto"))
  c_canal <- col_cfg(cv$canal,      df0, c("canal", "origem"))

  valores <- list()
  if (!is.na(c_data))  valores[[c_data]]  <- format(Sys.Date(), "%Y-%m-%d")
  if (!is.na(c_prod))  valores[[c_prod]]  <- as.character(b$produto)
  if (!is.na(c_qtd))   valores[[c_qtd]]   <- as.numeric(b$quantidade %||% 1)
  if (!is.na(c_total)) valores[[c_total]] <- as.numeric(b$valor)
  if (!is.na(c_canal)) valores[[c_canal]] <- as.character(b$canal %||% "Site")

  linha <- as_tibble(setNames(lapply(cab, function(n) valores[[n]] %||% NA), cab))
  sheet_append(cfg$planilha$id, linha, sheet = cfg$abas$vendas)
  list(ok = TRUE)
}
