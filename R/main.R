
# Roda todos os módulos, na ordem, a partir da raiz do projeto.
# Uso: source("main.R")  (ou botão "Source" no RStudio)

source("R/01_setup.R")     # bibliotecas, pasta de saída, tema, salvar_grafico
source("R/02_limpeza.R")   # des_listar, limpar_moedas, detectar_coluna, datas pt-BR
source("R/03_dados.R")     # carrega Google Sheets, limpa, cruza feira, checa estoque
source("R/04_metricas.R")  # agregação temporal, KPIs, estatística, sazonalidade, tendência
source("R/05_graficos.R")  # os 12 gráficos do relatório
source("R/06_saida.R")     # dashboard de KPIs, CSVs, resumo final