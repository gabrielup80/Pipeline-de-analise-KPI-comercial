# 03_DADOS.R — Carregar e limpar dados do Google Sheets
# Requer: 01_setup.R e 02_limpeza.R já carregados

gs4_deauth()
LINK <- 
cat("📊 Carregando dados do Google Sheets...\n")

df_Produtos     <- read_sheet(LINK, sheet = "Cadastro_Produtos")
df_Produtos_F   <- read_sheet(LINK, sheet = "Preço produtos FEIRA")
df_Concorrentes <- read_sheet(LINK, sheet = "Concorrentes")
df_Vendas       <- read_sheet(LINK, sheet = "Controle_Vendas")

# 3.1 CONTROLE_VENDAS — usado só para TOTAIS e DATAS (não para produto)

df_Vendas <- df_Vendas %>%
  mutate(
    `Total Venda` = limpar_moedas(`Total Venda`),
    `Qtd Vendida` = suppressWarnings(as.numeric(des_listar(`Qtd Vendida`))),
    Data = as.Date(des_listar(Data), tryFormats = c("%Y-%m-%d", "%d/%m/%Y"))
  ) %>%
  filter(!is.na(Data), !is.na(`Total Venda`)) %>%
  arrange(Data)

cat("✓ Vendas carregadas:", nrow(df_Vendas), "registros\n")
cat(sprintf("  Período: %s a %s\n", min(df_Vendas$Data), max(df_Vendas$Data)))
cat("\nNota: a coluna 'Produto' de Controle_Vendas NÃO é usada para análise\n")
cat("por produto, pois mistura itens numa mesma venda. Exemplos brutos:\n")
exemplos_produto_bruto <- unique(des_listar(df_Vendas$Produto))
cat(paste(" -", head(exemplos_produto_bruto, 5)), sep = "\n")
cat("\n")

# 3.2 CADASTRO_PRODUTOS — fonte oficial dos 5 produtos + estoque + preços

cat("\n📋 Colunas encontradas em 'Cadastro_Produtos':\n")
print(names(df_Produtos))

col_produto       <- detectar_coluna(df_Produtos, c("^produto$", "produto"))
col_custo         <- detectar_coluna(df_Produtos, c("custo"))
col_venda         <- detectar_coluna(df_Produtos, c("venda"))
col_estoque_ini   <- detectar_coluna(df_Produtos, c("inicial"))
col_entradas      <- detectar_coluna(df_Produtos, c("entrada"))
col_saidas        <- detectar_coluna(df_Produtos, c("sa[ií]da"))
col_estoque_atual <- detectar_coluna(df_Produtos, c("atual"))

colunas_necessarias <- c(produto = col_produto, custo = col_custo, venda = col_venda,
                         estoque_inicial = col_estoque_ini, entradas = col_entradas,
                         saidas = col_saidas, estoque_atual = col_estoque_atual)

if (any(is.na(colunas_necessarias))) {
  cat("\n⚠️  Não encontrei automaticamente estas colunas em Cadastro_Produtos:\n")
  print(colunas_necessarias[is.na(colunas_necessarias)])
  stop("Ajuste manualmente as variáveis col_* na seção 3.2 com os nomes corretos e rode novamente.")
}

df_produtos_analise <- df_Produtos %>%
  transmute(
    Produto         = str_trim(des_listar(.data[[col_produto]])),
    Preco_Custo     = limpar_moedas(.data[[col_custo]]),
    Preco_Venda     = limpar_moedas(.data[[col_venda]]),
    Estoque_Inicial = suppressWarnings(as.numeric(des_listar(.data[[col_estoque_ini]]))),
    Entradas        = suppressWarnings(as.numeric(des_listar(.data[[col_entradas]]))),
    Saidas          = suppressWarnings(as.numeric(des_listar(.data[[col_saidas]]))),
    Estoque_Atual   = suppressWarnings(as.numeric(des_listar(.data[[col_estoque_atual]])))
  ) %>%
  filter(!is.na(Produto), Produto != "")

produtos_canonicos <- df_produtos_analise$Produto

cat("\n📦 Produtos cadastrados (fonte oficial):\n")
for (i in seq_along(produtos_canonicos)) cat(sprintf("  %d. %s\n", i, produtos_canonicos[i]))

# 3.3 PREÇO PRODUTOS FEIRA — cruzar com os produtos oficiais

cat("\n📋 Colunas encontradas em 'Preço produtos FEIRA':\n")
print(names(df_Produtos_F))

col_produto_f <- detectar_coluna(df_Produtos_F, c("^produto$", "produto"))
col_preco_f   <- detectar_coluna(df_Produtos_F, c("preç", "valor", "feira"))

if (!is.na(col_produto_f) && !is.na(col_preco_f)) {
  df_Produtos_F_limpo <- df_Produtos_F %>%
    transmute(
      Produto     = str_trim(des_listar(.data[[col_produto_f]])),
      Preco_Feira = limpar_moedas(.data[[col_preco_f]])
    ) %>%
    filter(!is.na(Produto), Produto != "")

  nao_encontrados <- setdiff(df_Produtos_F_limpo$Produto, produtos_canonicos)
  if (length(nao_encontrados) > 0) {
    cat("\n⚠️  Produtos da aba FEIRA que não bateram com os 5 cadastrados:\n")
    print(nao_encontrados)
    cat("   (confira grafia/acentuação nas duas planilhas)\n")
  }

  df_produtos_analise <- df_produtos_analise %>%
    left_join(df_Produtos_F_limpo, by = "Produto")
} else {
  cat("\n⚠️  Não identifiquei automaticamente produto/preço na aba FEIRA.\n")
  cat("   Ajuste col_produto_f / col_preco_f manualmente na seção 3.3.\n")
  df_produtos_analise$Preco_Feira <- NA_real_
}

# 3.4 MÉTRICAS DERIVADAS POR PRODUTO + CHECAGEM DE ESTOQUE

df_produtos_analise <- df_produtos_analise %>%
  mutate(
    Receita_Estimada       = Saidas * Preco_Venda,
    Receita_Estimada_Feira = ifelse(is.na(Preco_Feira), NA_real_, Saidas * Preco_Feira),
    Margem_Bruta_Pct       = (Preco_Venda - Preco_Custo) / Preco_Venda * 100,
    Markup_Pct             = (Preco_Venda - Preco_Custo) / Preco_Custo * 100,
    Lucro_Estimado         = Saidas * (Preco_Venda - Preco_Custo),
    Giro_Estoque_Pct       = ifelse(Estoque_Inicial > 0, Saidas / Estoque_Inicial * 100, NA_real_),
    Estoque_Calculado      = Estoque_Inicial + Entradas - Saidas,
    Diferenca_Estoque      = Estoque_Atual - Estoque_Calculado
  ) %>%
  mutate(Pct_Receita = Receita_Estimada / sum(Receita_Estimada, na.rm = TRUE) * 100) %>%
  arrange(desc(Receita_Estimada))

cat("\n🔍 Checagem de estoque (Inicial + Entradas - Saídas vs. Atual informado):\n")
divergentes <- df_produtos_analise %>% filter(Diferenca_Estoque != 0)
if (nrow(divergentes) > 0) {
  for (i in seq_len(nrow(divergentes))) {
    cat(sprintf("  ⚠️  %s: diferença de %d unidade(s) — possível perda/avaria\n",
                divergentes$Produto[i], divergentes$Diferenca_Estoque[i]))
  }
} else {
  cat("  ✓ Sem divergências.\n")
}
