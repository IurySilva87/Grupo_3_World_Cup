# Projeto World Cup — UFPR

Painel Shiny para análise das Copas de 1930 a 2018.

## Abrir no RStudio

Abra `project.Rproj`, depois `app.R` na raiz e clique em **Run App**. No console do projeto, a alternativa é `shiny::runApp(".")`. O atalho antigo em `code/arquivo_shiny.R` também encaminha para o mesmo painel.

Para preparar uma instalação nova, instale os pacotes do painel uma vez:

```r
install.packages(c("shiny", "bslib", "bsicons", "dplyr", "ggplot2",
                   "ggrepel", "maps", "magick"))
```

Na primeira execução, o painel baixa os CSVs originais ausentes do TidyTuesday para `data/raw/`. A revisão da fonte é fixada no código. Em ambiente sem acesso à origem, coloque `worldcups.csv` e `wcmatches.csv` originais nessa pasta. As três abas usam as bandeiras locais em `www/bandeiras/`. As imagens retangulares preservam a proporção. Os marcadores circulares são derivados das mesmas imagens, incluindo as bandeiras históricas. As fontes são as URLs do FlagCDN e do Wikimedia Commons listadas em `url_bandeira_selecao()`.

A função `preparar_dados_copas()` lê o registro de 100 correções em `data/conferencia/` e aplica as alterações em memória a partir da chave de cada edição ou partida. O painel e as estatísticas compartilham essa função. Os dois CSVs corrigidos em `data/conferencia/` servem para conferência. As correções preservam os CSVs brutos.

## Estrutura

| Caminho | Responsabilidade |
| --- | --- |
| `app.R` | Inicialização, tema, navegação e ligação dos três módulos |
| `code/01_read_data.R` | Funções de obtenção e leitura dos CSVs originais |
| `code/dados/auditoria_copas.R` | Validação e aplicação das correções |
| `code/02_basic_stats.R` | Estatísticas e exportações para `results/` |
| `code/funcoes/selecoes.R` | Traduções, bandeiras, sedes e descrições das partidas |
| `code/modulos/` | Um módulo com interface e servidor para cada aba |
| `code/legado/` | Protótipo e script de montagem inicial, mantidos para consulta |
| `data/conferencia/` | Registro de correções, bases corrigidas e relatório da auditoria |
| `reports/` | Materiais para o relatório acadêmico |
| `tests/smoke.R` | Verificações de dados, inicialização e módulos |

Para gerar as estatísticas a partir da raiz do projeto, use `source("code/02_basic_stats.R")` e `compute_basic_stats()`. O padrão usa os dados corrigidos. O argumento `wc_data` permite analisar outra base explicitamente.

## Como acrescentar uma aba

1. Crie um arquivo em `code/modulos/`, com as funções `nome_ui(id)` e `nome_server(id, wc_df, m_df)`. Acrescente à função de interface os dados necessários para preencher filtros iniciais.
2. Monte a aba com `nav_panel()`. Na interface, use `ns <- NS(id)` e passe cada identificador a `ns()`. No servidor, trate entradas e saídas dentro de `moduleServer()`.
3. Carregue o arquivo no `app.R`. Registre a interface em `page_navbar()` e o servidor em `server()` com o mesmo ID. Use as bases já preparadas pelo app.
4. Confira a tabela e a visualização em pelo menos duas seleções ou edições. Se usar JavaScript, passe a ele os identificadores gerados por `ns()` como no controle deslizante de **Gols em Copas**.

Em **Países, cidades-sede e jogos**, clicar em uma barra de **Jogos por cidade-sede** seleciona a cidade no filtro lateral e atualiza o mapa e a tabela de partidas.

Em **Gols em Copas**, o seletor lateral controla os indicadores e a tabela de classificação, e o controle abaixo do gráfico permite explorar o histórico de forma independente. A tabela usa as quatro primeiras posições registradas na base de edições. Para as demais seleções, calcula faixas pela fase alcançada conforme o formato daquela Copa, com ordem alfabética dentro da faixa. Os gols das disputas por pênaltis ficam fora da contagem.

No gráfico de **Desempenho por seleção**, o asterisco indica uma posição estimada fora das quatro primeiras.

## Verificação rápida

A partir da raiz do projeto, execute `Rscript tests/smoke.R`. O teste verifica as bases corrigidas, os controles dos módulos e a preparação do app.
