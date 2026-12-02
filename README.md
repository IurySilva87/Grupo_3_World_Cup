# Copas do Mundo de futebol masculino (1930–2018)

O Grupo 3 analisou **21 edições e 900 partidas** para mostrar como os gols, os placares, o desempenho das seleções e o público variaram ao longo das Copas. O projeto reúne um aplicativo interativo em R com Shiny e um relatório reproduzível em Quarto.

**CE302 A — Elementos de Programação para Estatística**

Curso de Estatística e Ciência de Dados · Universidade Federal do Paraná (UFPR)

## Entrega

| Material | Acesso |
| --- | --- |
| Aplicativo interativo | [Abrir o Shiny online](https://o8fmcv-iury-silva.shinyapps.io/grupo3-world-cup/) |
| Relatório final | [Ler o PDF](reports/relatorio_world_cup_quarto.pdf) |
| Vídeo de apresentação | [Assistir no YouTube](https://youtu.be/lyhngvpwRpM) |
| Código e dados do projeto | [Repositório no GitHub](https://github.com/IurySilva87/Grupo_3_World_Cup) |
| Base original | [TidyTuesday de 29/11/2022](https://github.com/rfordatascience/tidytuesday/tree/f422450f6519830f6ce0312e5294e3cf110c72ed/data/2022/2022-11-29) |

## Integrantes

- Iury Luiz da Silva
- Giuseppe de Andrade Brandalise
- João Victor Lopes
- Coutinho João Mataca
- Arthur Pacheco Raposo

## O que o painel permite explorar

| Aba | Análise e exemplo de uso |
| --- | --- |
| 1. Desempenho por seleção | Escolha uma seleção para acompanhar participações, partidas, gols, saldo e desempenho por edição. |
| 2. Sedes e jogos | Explore o mapa, a contagem por cidade e a tabela de partidas. Clique em uma barra do gráfico para selecionar a cidade. |
| 3. Gols em Copas | Explore a distribuição de gols por partida e os placares mais frequentes. Use o controle abaixo dos gráficos para escolher a edição e alternar entre a visão acumulada e a edição isolada. O seletor lateral controla os indicadores e a tabela. |
| 4. Carrasco e freguês | Escolha uma seleção para explorar seu retrospecto contra adversários e a rede de confrontos. |
| 5. Elo e Glicko-2 | Explore a evolução das pontuações, as comparações entre seleções e os resultados inesperados. |
| 6. Seleções e jogos | Compare o número de equipes e partidas por edição e acompanhe quantos jogos a seleção campeã disputou. |
| 7. Prorrogação e pênaltis | Selecione uma edição para conferir partidas decididas após os 90 minutos. |
| 8. Estreias em Copas | Consulte as seleções estreantes e suas campanhas na primeira participação. |
| 9. Campeões e finais | Filtre por período ou edição para consultar títulos, pódios, decisões e o desempenho das seleções anfitriãs. |
| 10. Público nas Copas | Compare o público total e a média por jogo. A barra de edições e o seletor lateral sincronizam a edição em destaque nos gráficos e na tabela. |

## Principais resultados

- **Gols.** As 900 partidas somaram 2.548 gols, média de 2,83 por jogo. A maior média ocorreu em 1954 (5,38) e a menor em 1990 (2,21). Os maiores totais foram registrados em 1998 e 2014, com 171 gols cada.
- **Público.** A Copa de 1994 registrou o maior público total e a maior média por partida. O relatório comparou o público total e médio com os números de partidas e de cidades-sede por edição.
- **Seleções.** O Brasil liderou em títulos (5), gols marcados (229) e participações (21). A Alemanha, incluindo a Alemanha Ocidental, disputou o maior número de finais (8) e também perdeu o maior número (4).

## Dados e conferência

O grupo usou `worldcups.csv` (edições) e `wcmatches.csv` (partidas), publicados pelo TidyTuesday. A conferência consultou a *Fédération Internationale de Football Association* (FIFA), a *Rec.Sport.Soccer Statistics Foundation* (RSSSF), a *International Federation of Football History and Statistics* (IFFHS) e as demais fontes indicadas no relatório.

O grupo registrou **100 correções e padronizações**. Na Copa de 2014, por exemplo, a base atribuía cinco jogos a Curitiba. A partida entre Austrália e Países Baixos foi disputada no Beira-Rio, em Porto Alegre. A correção deixou quatro jogos em Curitiba. O [registro de conferência](data/conferencia/registro_correcoes_copas.csv) documenta os valores originais, os valores adotados, as justificativas e as fontes. O aplicativo aplica os ajustes em memória, preservando os arquivos brutos. O relatório usa as tabelas corrigidas em [`data/conferencia/`](data/conferencia).

Os placares incluem os gols marcados durante a prorrogação. As cobranças da disputa por pênaltis ficam fora da contagem de gols.

## Como executar o projeto

### Aplicativo Shiny

Abra `project.Rproj` no RStudio. Se precisar instalar os pacotes, execute no Console do R.

```r
install.packages(c(
  "shiny", "bslib", "bsicons", "dplyr", "tidyr", "ggplot2", "ggrepel",
  "maps", "magick", "plotly", "DT", "visNetwork", "htmltools", "scales"
))
```

Abra `app.R` e clique em **Run App**, ou execute `shiny::runApp(".")` na raiz do projeto. Se os CSVs brutos estiverem ausentes, o aplicativo busca a revisão do TidyTuesday fixada no código. Para executar sem esse download, copie os dois CSVs originais para `data/raw/` antes de iniciar o app.

### Relatório Quarto

O [arquivo-fonte do relatório](reports/relatorio_world_cup_quarto.qmd) usa os CSVs de `data/conferencia/`, a bibliografia [`referencias.bib`](reports/referencias.bib) e o estilo de citação [`abnt.csl`](reports/abnt.csl). Com R e Quarto instalados, instale `knitr` e `rmarkdown` no Console do R, se necessário.

```r
install.packages(c("knitr", "rmarkdown"))
```

No terminal, a partir da raiz do projeto, execute o comando do formato desejado.

```bash
quarto render reports/relatorio_world_cup_quarto.qmd --to html
quarto render reports/relatorio_world_cup_quarto.qmd --to pdf
```

Para o PDF, use uma instalação LaTeX com XeLaTeX. Se precisar instalar o TinyTeX, execute `quarto install tinytex`. Se o Babel indicar que o idioma `brazilian` está ausente, execute `tinytex::tlmgr_install("babel-portuges")` no Console do R com o pacote R `tinytex` instalado.

## Estrutura do repositório

| Caminho | Conteúdo |
| --- | --- |
| `app.R` | Inicialização, navegação e integração das dez abas. |
| `code/` | Leitura e conferência dos dados, funções de apoio e código das abas. |
| `data/raw/` | Bases originais do TidyTuesday. |
| `data/conferencia/` | Registro de alterações, tabelas corrigidas e relatório da auditoria. |
| `reports/` | Relatório final, fonte Quarto e referências. |
| `tests/` | Verificações do aplicativo e das análises. |
| `www/bandeiras/` | Bandeiras usadas no painel. |

Para executar a verificação básica, use `Rscript tests/smoke.R` a partir da raiz do projeto.
