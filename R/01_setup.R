# 01_SETUP.R — Bibliotecas, pasta de saída e funções visuais reutilizáveis

pacotes <- c("dplyr", "stringr", "lubridate", "ggplot2", "googlesheets4",
             "scales", "zoo", "tidyr", "gridExtra")

for (pkg in pacotes) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

pasta_graficos <- ""
if (!dir.exists(pasta_graficos)) dir.create(pasta_graficos)

# Tema visual padrão de todos os gráficos do relatório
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

# Salva um gráfico ggplot em alta resolução na pasta do relatório
salvar_grafico <- function(plot, nome_arquivo, largura = 12, altura = 6.5, dpi = 300) {
  caminho <- file.path(pasta_graficos, paste0(nome_arquivo, ".png"))
  ggsave(caminho, plot = plot, width = largura, height = altura, dpi = dpi)
  cat("✓ Gráfico salvo:", caminho, "\n")
}
