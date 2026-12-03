# analise_completa.R

Script único para o artigo "Para além da variável isolada: técnicas para a descrição da covariação linguística": extração das taxas e dos log odds, análise de correlação e análise de agrupamento.

## Como executar

1. Colocar na mesma pasta: `analise_completa.R`, `det.xlsx`, `pro.xlsx`, `cli.xlsx`, `pos.xlsx` e `Dados_Sociais.xlsx`.
2. Abrir o R/RStudio nessa pasta (Session > Set Working Directory > To Source File Location) e rodar o script de cima para baixo.
3. Instalar antes, se necessário: readxl, tidyverse, openxlsx, lme4, broom.mixed, car, Hmisc, cluster, factoextra.

O script cria a pasta `resultados/` (e `resultados/figuras/`).

## Seções do script

| Seção | Conteúdo | Saídas principais |
|---|---|---|
| 1 a 5 | Pacotes, leitura, dados sociais, taxas por falante, seleção dos falantes | |
| 6 | Tabela das variantes (Tabela 1 do artigo) e contagem de ocorrências | `ocorrencias_por_variavel.xlsx` |
| 7 a 9 | Modelos nulos (glmer) e desvios de log odds por falante | `dados.xlsx` |
| 10 | Sensibilidade: modelos com deslocamento, tempo, gênero e idade | `comparacao_modelos.xlsx` |
| 11 e 12 | Correlação de Spearman e de Pearson (Holm no geral; Benjamini-Hochberg nos recortes), diagnóstico de distribuição e sensibilidade | `correlacoes_*.xlsx`, `tabela_geral_*.csv`, `tabela_subgrupos_*.csv`, `diagnostico_distribuicao_*.csv`, `histogramas_*.png` |
| 13 a 17 | PAM com DB (euclidiana) e DS (Gower): cotovelo, silhueta, gráficos, contingências, qui-quadrado com p simulado, V de Cramér, índice de Rand ajustado e coesão | `quadros_clusters.xlsx`, `associacao_clusters.csv`, `coesao_deslocamento.csv`, `avaliacao_k.csv`, `dados_com_clusters.xlsx`, `figuras/` |
| 18 | Versões do R e dos pacotes | `sessionInfo.txt` |

## Observações

- `min_ocorrencias <- 1` (seção 5) é o mínimo de ocorrências de cada variável por falante. Valores maiores reduzem o número de falantes.
- Pares com variável constante no recorte (por exemplo, `pos2PS` em Linguagem Corporificada 2023) ficam sem coeficiente e fora do ajuste de p.
- O script foi executado do início ao fim em R 4.3.3 e reproduz `dados.xlsx` e os clusters do artigo.
