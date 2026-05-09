# Distribuição e Concentração de Renda no Brasil

Este repositório contém uma análise da evolução da desigualdade e concentração de renda no Brasil, além da proporção de domicílios que recebem algum programa social. Esse estudo levou em conta os dados da PNAD Contínua Anual a partir da importação das informações direto pelo SIDRA.

![preview](outputs/plot_distribuicao_renda_barras.png)

## 📁 Estrutura do Projeto

- `script_desigualdade_programas.R`: Importação, tratamento e criação da visualização das análises.
- `outputs/`: Gráficos finais em PNG.

## 🛠️ Tecnologias Utilizadas

- **Linguagem**: R (≥ 4.5)
- **Importação**: sidrar
- **Tratamento**: dplyr
- **Visualização**: ggplot2, sysfonts, showtext

## 📊 Fonte dos Dados

Os dados foram importados diretamente do Sistema IBGE de Recuperação Automática[SIDRA](https://sidra.ibge.gov.br/), selecionando as série de interesse da PNAD Contínua Anual.

## 👤 Autor

Artur Vidaurre de Almeida
