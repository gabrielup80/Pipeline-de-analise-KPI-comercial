# 03_DADOS.R — Carregar e limpar dados do Google Sheets
# Requer: 01_setup.R e 02_limpeza.R

cat("📊 Carregando dados do Google Sheets...\n")

ID   <- cfg$planilha$id
abas <- cfg$abas
tem_aba <- function(x) !is.null(x) && nzchar(x)

df_Produtos     <- read_sheet(ID, sheet = abas$produtos)
df_Vendas       <- read_sheet(ID, sheet = abas$vendas)
df_Produtos_F   <- if (tem_aba(abas$produtos_Feira)) read_sheet(ID, sheet = abas$produtos_Feira) else NULL
df_Concorrentes <- if (tem_aba(abas$concorrentes))   read_sheet(ID, sheet = abas$concorrentes)   else NULL
df_Itens_raw    <- if (tem_aba(abas$itens))          read_sheet(ID, sheet = abas$itens)          else NULL

# 3.1 VENDAS — totais, datas e (opcional) canal

cv <- cfg$colunas$vendas
col_data      <- col_cfg(cv$data,       df_Vendas, c("^data"))
col_total     <- col_cfg(cv$total,      df_Vendas, c("total", "valor"))
col_qtd       <- col_cfg(cv$quantidade, df_Vendas, c("qtd", "quant"))
col_produto_v <- col_cfg(cv$produto,    df_Vendas, c("^produto", "produto"))
col_canal_v   <- col_cfg(cv$canal,      df_Vendas, c("canal", "origem"))

if (is.na(col_data) || is.na(col_total)) {
  cat("\n⚠️  Colunas encontradas na aba de vendas:\n")
  print(names(df_Vendas))
  stop("Não encontrei data/total na aba de vendas. Preencha colunas.vendas no config.yml.")
}

n_vendas_brutas <- nrow(df_Vendas)
n_v <- n_vendas_brutas
tem_canal_vendas <- !is.na(col_canal_v)

df_Vendas <- tibble(
  Data          = as.Date(des_listar(df_Vendas[[col_data]]), tryFormats = c("%Y-%m-%d", "%d/%m/%Y")),
  `Total Venda` = limpar_moedas(df_Vendas[[col_total]]),
  `Qtd Vendida` = if (!is.na(col_qtd)) suppressWarnings(as.numeric(des_listar(df_Vendas[[col_qtd]]))) else rep(NA_real_, n_v),
  Produto       = if (!is.na(col_produto_v)) des_listar(df_Vendas[[col_produto_v]]) else rep(NA_character_, n_v),
  Canal         = if (tem_canal_vendas) str_trim(des_listar(df_Vendas[[col_canal_v]])) else rep(NA_character_, n_v)
)

n_descartadas <- sum(is.na(df_Vendas$Data) | is.na(df_Vendas$`Total Venda`))

df_Vendas <- df_Vendas %>%
  filter(!is.na(Data), !is.na(`Total Venda`)) %>%
  mutate(Canal = if (tem_canal_vendas) ifelse(is.na(Canal) | Canal == "", "Não informado", str_to_title(Canal)) else Canal) %>%
  arrange(Data)

cat("✓ Vendas carregadas:", nrow(df_Vendas), "registros\n")
cat(sprintf("  Período: %s a %s\n", min(df_Vendas$Data), max(df_Vendas$Data)))
cat("\nNota: a coluna de produto da aba de vendas NÃO é usada para análise por produto\n")
cat("(pode misturar itens numa mesma venda). Para receita real por produto, use a aba de itens.\n\n")

# 3.2 CADASTRO DE PRODUTOS — fonte oficial dos produtos, estoque e preços

cat("📋 Colunas encontradas na aba de produtos:\n")
print(names(df_Produtos))

cp <- cfg$colunas$produtos
col_produto       <- col_cfg(cp$produto,         df_Produtos, c("^produto$", "produto"))
col_custo         <- col_cfg(cp$custo,           df_Produtos, c("custo"))
col_venda         <- col_cfg(cp$venda,           df_Produtos, c("venda"))
col_estoque_ini   <- col_cfg(cp$estoque_inicial, df_Produtos, c("inicial"))
col_entradas      <- col_cfg(cp$entradas,        df_Produtos, c("entrada"))
col_saidas        <- col_cfg(cp$saidas,          df_Produtos, c("sa[ií]da"))
col_estoque_atual <- col_cfg(cp$estoque_atual,   df_Produtos, c("atual"))

colunas_necessarias <- c(produto = col_produto, custo = col_custo, venda = col_venda,
                         estoque_inicial = col_estoque_ini, entradas = col_entradas,
                         saidas = col_saidas, estoque_atual = col_estoque_atual)

if (any(is.na(colunas_necessarias))) {
  cat("\n⚠️  Não encontrei automaticamente estas colunas na aba de produtos:\n")
  print(colunas_necessarias[is.na(colunas_necessarias)])
  stop("Preencha colunas.produtos no config.yml com os nomes corretos e rode novamente.")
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

# 3.3 PREÇO DE FEIRA (opcional) — cenário

df_produtos_analise$Preco_produtos_Feira <- NA_real_

if (!is.null(df_Produtos_F)) {
  cf <- cfg$colunas$feira
  col_produto_f <- col_cfg(cf$produto, df_Produtos_F, c("^produto$", "produto"))
  col_preco_f   <- col_cfg(cf$preco,   df_Produtos_F, c("preç", "valor", "feira"))

  if (!is.na(col_produto_f) && !is.na(col_preco_f)) {
    df_Produtos_F_limpo <- df_Produtos_F %>%
      transmute(
        Produto     = str_trim(des_listar(.data[[col_produto_f]])),
        Preco_produtos_FEIRA = limpar_moedas(.data[[col_preco_f]])
      ) %>%
      filter(!is.na(Produto), Produto != "")

    nao_encontrados <- setdiff(df_Produtos_F_limpo$Produto, produtos_canonicos)
    if (length(nao_encontrados) > 0) {
      cat("\n⚠️  Produtos da aba de feira que não bateram com os cadastrados:\n")
      print(nao_encontrados)
    }

    df_produtos_analise <- df_produtos_analise %>%
      select(-Preco_produtos_Feira) %>%
      left_join(df_Produtos_F_limpo, by = "Produto")
  } else {
    cat("\n⚠️  Não identifiquei produto/preço na aba de feira. Preencha colunas.feira no config.yml.\n")
  }
}

# 3.4 MÉTRICAS DERIVADAS POR PRODUTO (base: estoque)

df_produtos_analise <- df_produtos_analise %>%
  mutate(
    Receita_Estimada       = Saidas * Preco_Venda,
    Receita_Estimada_Feira = ifelse(is.na(Preco_produtos_Feira), NA_real_, Saidas * Preco_produtos_Feira),
    Margem_Bruta_Pct       = ifelse(Preco_Venda > 0, (Preco_Venda - Preco_Custo) / Preco_Venda * 100, NA_real_),
    Markup_Pct             = ifelse(Preco_Custo > 0, (Preco_Venda - Preco_Custo) / Preco_Custo * 100, NA_real_),
    Lucro_Estimado         = Saidas * (Preco_Venda - Preco_Custo),
    Giro_Sobre_Inicial_Pct = ifelse(Estoque_Inicial > 0, Saidas / Estoque_Inicial * 100, NA_real_),
    Giro_Estoque_Pct       = ifelse((Estoque_Inicial + Entradas) > 0,
                                    Saidas / (Estoque_Inicial + Entradas) * 100, NA_real_),
    Estoque_Calculado      = Estoque_Inicial + Entradas - Saidas,
    Diferenca_Estoque      = Estoque_Atual - Estoque_Calculado
  )

# 3.5 ITENS VENDIDOS (opcional) — receita real por produto e canal

ler_itens <- function(raw, cfg) {
  ci <- cfg$colunas$itens
  c_data <- col_cfg(ci$data,           raw, c("^data"))
  c_prod <- col_cfg(ci$produto,        raw, c("^produto", "produto"))
  c_qtd  <- col_cfg(ci$quantidade,     raw, c("qtd", "quant"))
  c_pu   <- col_cfg(ci$preco_unitario, raw, c("unit", "preç", "preco"))
  c_tot  <- col_cfg(ci$total,          raw, c("^total", "total"))
  c_can  <- col_cfg(ci$canal,          raw, c("canal", "origem"))

  if (any(is.na(c(c_data, c_prod, c_qtd))) || (is.na(c_pu) && is.na(c_tot))) {
    cat("\n⚠️  Aba de itens ignorada: preciso de data, produto, quantidade e (preço unitário ou total).\n")
    print(names(raw))
    return(NULL)
  }

  n   <- nrow(raw)
  qtd <- suppressWarnings(as.numeric(des_listar(raw[[c_qtd]])))
  pu  <- if (!is.na(c_pu))  limpar_moedas(raw[[c_pu]])  else rep(NA_real_, n)
  tot <- if (!is.na(c_tot)) limpar_moedas(raw[[c_tot]]) else rep(NA_real_, n)
  can <- if (!is.na(c_can)) {
    x <- str_trim(des_listar(raw[[c_can]]))
    ifelse(is.na(x) | x == "", "Não informado", str_to_title(x))
  } else rep(NA_character_, n)

  tibble(
    Data       = as.Date(des_listar(raw[[c_data]]), tryFormats = c("%Y-%m-%d", "%d/%m/%Y")),
    Produto    = str_trim(des_listar(raw[[c_prod]])),
    Quantidade = qtd,
    Total_Item = ifelse(!is.na(tot), tot, pu * qtd),
    Canal      = can
  ) %>%
    filter(!is.na(Data), !is.na(Produto), !is.na(Quantidade), !is.na(Total_Item))
}

df_Itens <- if (!is.null(df_Itens_raw)) ler_itens(df_Itens_raw, cfg) else NULL
if (!is.null(df_Itens)) cat("\n✓ Itens vendidos carregados:", nrow(df_Itens), "linhas\n")

fonte_receita <- "estimada (saídas de estoque × preço de venda)"

if (!is.null(df_Itens) && nrow(df_Itens) > 0) {
  real <- df_Itens %>%
    group_by(Produto) %>%
    summarise(Receita_Real = sum(Total_Item, na.rm = TRUE),
              Unidades_Reais = sum(Quantidade, na.rm = TRUE), .groups = "drop")

  df_produtos_analise <- df_produtos_analise %>%
    left_join(real, by = "Produto") %>%
    mutate(Receita_Base  = replace_na(Receita_Real, 0),
           Unidades_Base = replace_na(Unidades_Reais, 0))
  fonte_receita <- "real (aba de itens vendidos)"
} else {
  df_produtos_analise <- df_produtos_analise %>%
    mutate(Receita_Real = NA_real_, Unidades_Reais = NA_real_,
           Receita_Base = Receita_Estimada, Unidades_Base = Saidas)
}

df_produtos_analise <- df_produtos_analise %>%
  mutate(
    Lucro_Base  = Receita_Base - Unidades_Base * Preco_Custo,
    Pct_Receita = Receita_Base / sum(Receita_Base, na.rm = TRUE) * 100
  ) %>%
  arrange(desc(Receita_Base))

cat("\n💰 Fonte da receita por produto:", fonte_receita, "\n")

cat("\n🔍 Checagem de estoque (Inicial + Entradas - Saídas vs. Atual informado):\n")
divergentes <- df_produtos_analise %>% filter(!is.na(Diferenca_Estoque), Diferenca_Estoque != 0)
if (nrow(divergentes) > 0) {
  for (i in seq_len(nrow(divergentes))) {
    cat(sprintf("  ⚠️  %s: diferença de %g unidade(s) — possível perda/avaria\n",
                divergentes$Produto[i], divergentes$Diferenca_Estoque[i]))
  }
} else {
  cat("  ✓ Sem divergências.\n")
}
