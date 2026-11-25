# Biocosméticos Analytics (v2)

Análise de vendas, estoque, margem, previsão, ponto de equilíbrio, capital de giro e fluxo de caixa a partir de planilhas do Google Sheets. Nenhum dado da empresa fica no código: tudo vem de `config/config.yml` e do `.json` de credenciais, ambos ignorados pelo Git. A explicação completa das alterações e dos cálculos está no documento técnico que acompanha este repositório.

## Estrutura

```
R/01_setup.R       pacotes, config, autenticação, parâmetros (PAR), tema dos gráficos
R/02_limpeza.R     limpeza de moeda/lista, detecção de colunas, formatadores pt-BR
R/03_dados.R       leitura das abas (vendas, produtos, itens, feira) e métricas por produto
R/04_validacao.R   qualidade dos dados (erros e avisos)
R/05_metricas.R    agregação mensal, mês parcial, KPIs, crescimento, HHI
R/06_estoque.R     cobertura, ponto de reposição, sugestão de compra, alertas
R/07_canais.R      mix e margem por canal
R/08_previsao.R    tendência, sazonalidade condicional, backtest e previsão
R/09_financeiro.R  margem de contribuição, ponto de equilíbrio, NCG, fluxo de caixa
R/10_graficos.R    16 gráficos
R/11_saida.R       KPIs, CSVs, relatório HTML, resumo no console
R/12_planilha.R    (opcional) grava resultados e histórico no Google Sheets
run_all.R          executa 01 a 12 em ordem, com registro de erro
api/               API para o site enviar vendas
.github/workflows/ agendamento automático
```

## Uso local

1. Copie `config/config.example.yml` para `config/config.yml` e preencha o ID da planilha, os nomes das abas e os parâmetros financeiros (`custos_fixos_mensais` é obrigatório para ponto de equilíbrio e fluxo de caixa). Colunas em branco são detectadas pelo nome.
2. Coloque o `.json` em `credentials/service-account.json`.
3. `Rscript run_all.R` na raiz do projeto. Resultados em `output/` (abra `relatorio.html`).

Se um módulo falhar, `output/erro.log` registra qual e por quê, e a execução para com status de erro (o GitHub Actions marca a execução como falha e avisa por e-mail).

## Subir no GitHub

```
git init
git add .
git status
git commit -m "versão 2"
git branch -M main
git remote add origin https://github.com/USUARIO/REPOSITORIO.git
git push -u origin main
```

Antes do commit, confira no `git status` que `config/config.yml` e qualquer `.json` NÃO aparecem. Se algum segredo já foi commitado, gere uma chave nova no Google Cloud e apague a antiga.

## Como obter o .json

1. console.cloud.google.com → criar projeto.
2. APIs e serviços → Biblioteca → ativar **Google Sheets API** e **Google Drive API**.
3. IAM e administrador → Contas de serviço → criar conta.
4. Na conta criada → Chaves → Adicionar chave → JSON → baixar.
5. Abrir o `.json` e copiar o valor de `client_email`.
6. Em cada planilha: Compartilhar → colar esse e-mail → **Editor** (necessário para gravar resultados e receber vendas).

## Agendamento (GitHub Actions)

1. Repositório → Settings → Secrets and variables → Actions → New repository secret:
   - `GSHEETS_JSON`: conteúdo completo do `.json`
   - `CONFIG_YML`: conteúdo completo do `config.yml`
2. Edite o `cron` em `.github/workflows/analise.yml`:
   - mensal: `0 11 1 * *`
   - trimestral: `0 11 1 1,4,7,10 *`
   - semestral: `0 11 1 1,7 *`
3. O horário é UTC (11h UTC = 8h em Brasília). Para testar na hora: aba Actions → analise-periodica → Run workflow.
4. Resultados ficam em Artifacts da execução. Para gravar KPIs e o histórico na planilha, use `saida.gravar_na_planilha: true` (as abas de resultados devem ter nomes diferentes das abas de dados).
5. O GitHub pausa agendamentos de repositórios sem atividade por 60 dias; um commit ou execução manual reativa.
6. Para travar versões de pacotes: `renv::init()` localmente, commite o `renv.lock` e troque `setup-r-dependencies` por `r-lib/actions/setup-renv@v2` no workflow.

Alternativa local: Linux/Mac com `crontab -e` (`0 8 1 */3 * cd /caminho && Rscript run_all.R`); Windows com Agendador de Tarefas.

## Integração com site (vendas → planilha)

O site nunca fala direto com o Google. Ele envia a venda para uma API, e a API (com o `.json` guardado no servidor) grava na planilha.

**Opção A — API em R (`api/plumber.R`)**

1. Hospede `api/run_api.R` em Render, Railway, Fly.io ou VPS (variáveis: `GSHEETS_JSON`, `CONFIG_PATH` ou o arquivo de config, `API_TOKEN`, `SITE_ORIGEM`).
2. No backend do site, ao concluir a venda:

```js
fetch("https://SUA-API/venda", {
  method: "POST",
  headers: { "Content-Type": "application/json", "X-API-Token": "TOKEN" },
  body: JSON.stringify({ produto: "Nome", quantidade: 1, valor: 89.9, canal: "Site" })
});
```

O token em JavaScript de navegador fica visível. Chame a API a partir do backend do site ou do webhook do pagamento.

**Opção B — sem servidor (Google Apps Script)**

Na planilha: Extensões → Apps Script, cole e implante como Aplicativo da Web:

```js
function doPost(e) {
  const d = JSON.parse(e.postData.contents);
  if (d.token !== "TOKEN") return ContentService.createTextOutput("negado");
  SpreadsheetApp.getActive().getSheetByName("Vendas")
    .appendRow([new Date(), d.produto, d.quantidade, d.valor, d.canal || "Site"]);
  return ContentService.createTextOutput("ok");
}
```

A ordem das colunas do `appendRow` deve seguir a da aba. Na próxima execução agendada, o script lê as vendas novas.
