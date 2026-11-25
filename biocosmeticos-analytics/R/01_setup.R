# 01_SETUP.R — Pacotes, config, autenticação, parâmetros e funções visuais

pacotes <- c("dplyr", "stringr", "lubridate", "ggplot2", "googlesheets4",
             "scales", "zoo", "tidyr", "gridExtra", "yaml", "knitr")

for (pkg in pacotes) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
    library(pkg, character.only = TRUE)
  }
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

cfg_num <- function(x, padrao = NA_real_) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0 || is.na(x[1])) padrao else x[1]
}

carregar_config <- function(caminho = Sys.getenv("CONFIG_PATH", "config/config.yml")) {
  if (!file.exists(caminho)) stop("Copie config/config.example.yml para config/config.yml e preencha.")
  yaml::read_yaml(caminho)
}

# GSHEETS_JSON pode ser o caminho do .json ou o conteúdo do .json (GitHub Actions)
autenticar_google <- function(cfg) {
  env <- Sys.getenv("GSHEETS_JSON")
  if (nzchar(env) && !file.exists(env)) {
    caminho <- tempfile(fileext = ".json")
    writeLines(env, caminho)
  } else if (nzchar(env)) {
    caminho <- env
  } else {
    caminho <- cfg$auth$json_path
  }
  gs4_auth(path = caminho)
  invisible(TRUE)
}

cfg <- carregar_config()
autenticar_google(cfg)

# Parâmetros de análise (todos vêm do config.yml, com padrão seguro)
PAR <- list(
  excluir_mes_corrente = isTRUE(cfg$analise$excluir_mes_corrente %||% TRUE),
  janela      = cfg_num(cfg$analise$janela_media_meses, 3),
  horizonte   = cfg_num(cfg$analise$horizonte_meses, 3),
  min_saz     = cfg_num(cfg$analise$min_meses_sazonalidade, 12),
  hhi_alerta  = cfg_num(cfg$analise$hhi_alerta, 2500),
  lead        = cfg_num(cfg$estoque$lead_time_dias, 15),
  seguranca   = cfg_num(cfg$estoque$seguranca_dias, 7),
  cob_alvo    = cfg_num(cfg$estoque$cobertura_alvo_dias, 60),
  custos_fixos  = cfg_num(cfg$financeiro$custos_fixos_mensais, NA_real_),
  caixa_inicial = cfg_num(cfg$financeiro$caixa_inicial, 0),
  pmr         = cfg_num(cfg$financeiro$prazo_recebimento_dias, 0),
  pmp         = cfg_num(cfg$financeiro$prazo_pagamento_dias, 0),
  imposto     = cfg_num(cfg$financeiro$imposto_sobre_receita_pct, 0) / 100,
  taxa        = cfg_num(cfg$financeiro$taxa_meios_pagamento_pct, 0) / 100,
  parar_erro  = isTRUE(cfg$validacao$parar_em_erro),
  dpi         = cfg_num(cfg$saida$dpi, 200)
)

pasta_graficos <- cfg$saida$pasta %||% "output"
if (!dir.exists(pasta_graficos)) dir.create(pasta_graficos, recursive = TRUE)

tema_custom <- function() {
  theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
      axis.title = element_text(face = "bold", size = 11),
      axis.text = element_text(size = 10),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank()
    )
}

salvar_grafico <- function(plot, nome_arquivo, largura = 12, altura = 6.5, dpi = PAR$dpi) {
  caminho <- file.path(pasta_graficos, paste0(nome_arquivo, ".png"))
  ggsave(caminho, plot = plot, width = largura, height = altura, dpi = dpi)
  cat("✓ Gráfico salvo:", caminho, "\n")
}

# Para painéis com vários gráficos (grobs do gridExtra)
salvar_painel <- function(grob, nome_arquivo, largura = 12, altura = 9, dpi = PAR$dpi) {
  caminho <- file.path(pasta_graficos, paste0(nome_arquivo, ".png"))
  png(caminho, width = largura * dpi, height = altura * dpi, res = dpi)
  grid::grid.newpage()
  grid::grid.draw(grob)
  invisible(dev.off())
  cat("✓ Painel salvo:", caminho, "\n")
}
