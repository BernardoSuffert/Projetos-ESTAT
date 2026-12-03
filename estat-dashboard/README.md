# Painel ESTAT

> Versão pública: todos os dados em `data/` são simulados (nomes, valores, clientes e respostas inventados). Tokens, chaves e IDs de planilhas ficam no `.Renviron`, que não vai para o repositório. Veja `.Renviron.example`.

Dashboard de gestão da ESTAT Consultoria Estatística, em R Shiny, com cinco páginas: Visão Geral, Diretoria Executiva, Gestão, Negócios e Projetos.

## Como rodar

1. Instale os pacotes (uma vez só):

```r
install.packages(c("shiny", "plotly", "readr", "dplyr", "lubridate", "jsonlite", "httr2"))
# opcional, só se for guardar demandas no Google Sheets:
install.packages("googlesheets4")
```

2. Abra a pasta do projeto no RStudio e rode:

```r
shiny::runApp()
```

## Estrutura

```
app.R                     layout geral, menu, filtro de período e navegação
R/config.R                cores, diretorias e situação de cada fonte de dados
R/dados.R                 leitura das fontes e gravação de demandas e sugestões
R/calculos.R              cálculo de todos os indicadores
R/componentes.R           cartões, etiquetas, seções e formulário de sugestão
R/graficos.R              gráficos plotly no padrão visual
R/mod_geral.R             página Visão Geral
R/mod_executiva.R         página Diretoria Executiva (objetivos, planos e demandas)
R/mod_gestao.R            página Gestão
R/mod_negocios.R          página Negócios
R/mod_projetos.R          página Projetos
www/                      CSS, JS e logo
data/                     dados (CSV)
scripts/gerar_dados_simulados.R   recria os dados simulados
```

## Situação das fontes

Hoje o app funciona com **dados simulados** nas fontes que ainda não foram ligadas, e mostra o selo "Dados simulados" no menu. A situação de cada fonte fica em `R/config.R`, na lista `FONTES`:

| Fonte | Arquivo | Situação atual |
|---|---|---|
| Portal BJ | `data/portal_bj.csv` | real (valores do print de 06/11), atualização manual; na Visão Geral, o realizado de Faturamento vem da planilha de vendas e o de CSAT do Farol de Alocação, sempre no ano atual |
| Meta de faturamento | `data/metas.csv` | real (R$ 250.000, Portal BJ) |
| Planilha de vendas | [Vendas] - ESTAT, aba "Vendas - Anual" (cópia local em `data/vendas_planilha.csv`) | real |
| Pipefy de Negócios | API do Pipefy, pipe de leads (`R/pipefy.R`) | real quando `PIPEFY_TOKEN` está no `.Renviron`; senão simulado |
| Pipefy de Projetos | API do Pipefy, pipe de projetos (`R/pipefy.R`) | real quando `PIPEFY_TOKEN` está no `.Renviron`; senão simulado |
| CSAT | planilha Farol de Alocação, aba Histórico de alocação (cópia local em `data/farol_historico.csv`) | real |
| Farol de disponibilidade e matérias | planilha Farol de Alocação, abas Farol, Respostas e Geral (cópias em `data/farol_*.csv`) | real |
| NPS | nenhum | etiqueta "Dados a enviar" (a planilha não coleta NPS) |
| Clima e diversidade | `data/gestao_clima.csv`, `data/gestao_diversidade.csv` | simulado, etiqueta "Dados a enviar" |
| Marketing do site | nenhum | espaço reservado, sem dados |
| Objetivos e planos | `data/objetivos.csv`, `data/planos.csv` | nomes dos planos ainda provisórios |
| Demandas | `data/demandas.csv` | exemplos; editável pelo próprio dashboard |
| Premissas e pendências | `data/premissas.csv` | exemplos |

Quando uma fonte real for ligada, troque a situação dela para `"real"` em `R/config.R`. Quando nenhuma fonte estiver como simulada ou "a enviar", o selo some sozinho.

## Colunas que cada fonte precisa ter

Para ligar uma fonte real basta entregar um data.frame com estas colunas na função `carregar_*()` correspondente em `R/dados.R` (lendo de um CSV exportado, do Google Sheets ou da API do Pipefy).

**Planilha de vendas** (`carregar_vendas`): lê a aba "Vendas - Anual" da planilha [Vendas] - ESTAT, colunas B a N, um bloco por ano. A coluna que conta como faturamento é definida em `VENDAS_VALOR` (`R/config.R`); hoje é Valor do Contrato. No modo Google Sheets a leitura é direta da planilha (compartilhe-a com a conta de serviço); no modo local, usa a cópia `data/vendas_planilha.csv`.

**Pipefy de Negócios** (`carregar_negocios`), um card por lead: `card_id`, `cliente`, `data_diagnostico`, `data_proposta`, `data_fechamento` (vazias quando a etapa não aconteceu), `fase_atual`.

**Pipefy de Projetos** (`carregar_projetos`), um card por projeto: `card_id`, `projeto`, `data_inicio`, `data_encerramento` (vazia se em execução), `tipo_encerramento` (`concluido`, `cancelado`, `rescisao` ou vazio), `gerente`, `executores` (nomes separados por `;`), `fase_atual`.

**CSAT e NPS** (`carregar_qualidade`), uma linha por resposta: `card_id` (do projeto), `data_resposta`, `csat` (1 a 5), `nps` (0 a 10).

**Clima** (`carregar_clima`): `mes` (primeiro dia do mês), `nota_clima` (0 a 10).

**Diversidade** (`carregar_diversidade`): `mes`, `membros_diversidade`, `meta`.

**Portal BJ** (`data/portal_bj.csv`): `indicador`, `tipo` (`essencial` ou `complementar`), `alcancado`, `meta`, `unidade` (`moeda` ou `numero`), `atualizado_em`. O Portal não tem API pública conhecida, então alguém precisa atualizar este arquivo periodicamente.

## Pipefy

`R/pipefy.R` lê os dois pipes pela API (token e IDs no `.Renviron`) e guarda o resultado em cache por 6 horas; "Atualizar dados" no menu força uma leitura nova. As fases e campos são reconhecidos pelas expressões em `PIPEFY_REGRAS`. Antes de confiar nos números, rode uma vez no RStudio:

```r
source("scripts/explorar_pipefy.R")
```

Ele lista as fases e os campos de cada pipe e quantos cards caíram em cada etapa. Se alguma etapa vier com zero, ajuste a expressão correspondente em `PIPEFY_REGRAS`.

Se o Pipefy não for lido, as páginas de Negócios e Projetos mostram um aviso vermelho com o motivo (token não encontrado, erro da API ou pipe vazio) e os números passam a ser simulados. O app lê o `.Renviron` da própria pasta ao iniciar; depois de mudar esse arquivo, reinicie o R.

## Regras de cálculo principais

- Faturamento: soma das vendas da planilha dentro do período.
- Meta do período: meta anual dividida por 12, proporcional aos dias do período.
- Contratos fechados: planilha de vendas, sem o cliente recorrente (um contrato só, com mensalidade) e sem termos aditivos; cada código de projeto conta uma vez.
- Funil: Lead, Diagnóstico e Proposta vêm do Pipefy (leads criados no período e até onde chegaram); Contrato vem da planilha de vendas.
- Conversão: contratos fechados divididos pelos leads criados no período.
- Em andamento e alocados no momento: posição no último dia do período (ou hoje, se o período ainda não acabou).
- NPS: % de notas 9 e 10 menos % de notas 0 a 6.
- Cobertura do CSAT: projetos concluídos no período que têm CSAT, sobre o total de concluídos.
- Demanda atrasada: prazo já passou e não está concluída (calculado, não precisa marcar à mão).
- Progresso de plano e objetivo: % das demandas ligadas a eles que estão concluídas.

Cada página tem o botão "Como os números são calculados" com essas regras.

## Farol de Alocação

`carregar_farol()` (`R/dados.R`) lê a planilha "Farol de Alocação - Modelo Novo" (ID em `FAROL_PLANILHA_ID`, `R/config.R`). No modo Google Sheets a leitura é direta, então a planilha também precisa ser compartilhada com a conta de serviço (como leitor basta); sem acesso, o app usa as cópias `data/farol_*.csv`. As colunas são lidas pela posição: renomear cabeçalho não quebra, mudar a ordem das colunas quebra.

- Histórico de alocação: um projeto por código; o CSAT é a nota da linha do gerente. O mês do CSAT é o encerramento do projeto no Pipefy de Projetos (ligado pelo código); sem isso, vale a data de criação.
- Farol: última resposta de cada membro (1 = me aloque já até 5 = indisponível).
- Respostas: histórico do formulário semanal, usado no gráfico "Farol da equipe por mês".
- Geral: nível de cada membro em cada matéria (1 = domina, 2 = básico, 3 = não sabe), usado na tabela "Quem pode ser alocado".

## Calendário da equipe e provas (página Gestão)

Duas abas novas na planilha de bases, criadas sozinhas pelo app na primeira vez (a partir de `data/calendario.csv` e `data/provas.csv`):

- `calendario`: titulo, dia, mes, ano, tipo. Ano vazio repete todo ano. Tipos: Aniversário, Data comemorativa, Feriado, Evento ESTAT. Já vem com os aniversários (só dia e mês), feriados nacionais e datas como Dia do Estatístico, Carnaval, Halloween, Semana Nacional da Empresa Júnior e Dia Internacional do Empresário Júnior.
- `provas`: pessoa, nome_no_slack, data, avaliacao, prioridade (1 a 5), observacao. Uma linha por prova ou entrega. Prioridade em branco conta como 3.

A página Gestão mostra o calendário do mês (com o fundo pela quantidade de pessoas com prova de prioridade 4 ou 5), as próximas datas, o mapa de calor das provas no período e as semanas mais carregadas. Clicar num dia do mapa de calor leva o calendário para aquele mês.

## Acompanhamento, infrações e fluxo de caixa (página Gestão)

A página Gestão lê mais três planilhas (IDs nas variáveis `ESTAT_*_PLANILHA` do `.Renviron`). No modo Google Sheets, compartilhe cada uma com a conta de serviço como leitor; sem acesso, o app usa as cópias em `data/`, que não guardam os textos abertos do acompanhamento nem nomes e descrições do fluxo de caixa.

- **Acompanhamento Quinzenal 26.2** (aba Respostas): como a pessoa se sentiu (Péssimo 1 a Excelente 5), motivação (1 a 5), o que foi bom e desafios. O painel mostra só números agregados.
- **Infrações 2026** (aba Registro): infrações ativas, pontuação média por membro e por diretoria, motivos e evolução por mês.
- **Fluxo de caixa 2026** (aba Registros): entradas, saídas, resultado, gasto por categoria e percentual investido no membro. Transferências entre contas ficam fora.

O filtro de diretoria no topo da página vale para acompanhamento, infrações, provas e aniversários. A diretoria de cada pessoa vem da coluna `diretoria` da aba `pessoas`, se você criar essa coluna; senão, da última resposta do acompanhamento ou da última infração.

## Filtro de pessoa

Negócios, Projetos e as demandas têm um filtro de pessoa com a opção "Toda a diretoria" (ou "Todas as pessoas"). Os nomes da planilha de vendas e do Pipefy são juntos num filtro só: formas diferentes do mesmo nome (com ou sem sobrenome do meio, acento, espaço duplo) viram uma pessoa (`mapa_pessoas` em `R/calculos.R`). Um primeiro nome sozinho só é ligado ao nome completo se houver uma única pessoa com esse primeiro nome.

## Leads: Pipefy mais planilha de vendas

`combinar_leads` liga cada contrato da planilha a um card do Pipefy pelo nome do cliente (o card mais recente do mesmo cliente criado até 30 dias depois da venda). O card ligado conta como fechado e passa a ser do assessor da planilha. Venda sem card vira um lead "só na planilha", criado na data da venda. Vendas de antes do primeiro card do Pipefy não viram lead. A página de Negócios lista as vendas sem card, para corrigir no Pipefy.

## Gráficos interativos

Clicar numa barra ou ponto filtra a página pelo mês: os cartões passam a mostrar só aquele mês e os gráficos continuam com o período inteiro, com o mês destacado. Clicar de novo no mesmo mês, ou em "Voltar ao período", desfaz. Clicar num item da legenda esconde ou mostra a série.

## Filtro de período

O calendário aceita digitar as datas ou escolher os dias, e tem atalhos (este mês, mês passado, últimos 30 dias, semestre e ano). "Manter este período" salva a escolha no navegador de cada pessoa (localStorage) e reaplica quando ela volta ao dashboard.

## Demandas e Slack

As demandas são criadas, editadas e excluídas pelo botão "Nova demanda" e pelo lápis de cada linha. Cada demanda pode ser ligada a um plano de ação ou marcada como pontual.

Os planos de ação também são criados e editados pelo dashboard: "Adicionar plano de ação" no fim de cada objetivo e o lápis ao lado de cada plano. O código do plano novo é gerado sozinho (próximo número do objetivo, ex.: 1.8). Um plano só pode ser excluído se não tiver demandas ligadas; senão, mude as demandas de plano ou marque o plano como Cancelado. Os planos ficam na aba `planos` da planilha de bases (ou em `data/planos.csv` no modo local).

Os responsáveis vêm da aba `pessoas` da planilha de bases (nome, e-mail da empresa, slack_id opcional, ativo). Se a aba não existir, o app cria com o conteúdo de `data/pessoas.csv`. Para tirar alguém da lista sem apagar, marque `ativo` como Não.

A coluna "Slack" mostra o que a automação deve fazer. O envio é feito pelo Apps Script da planilha (seção abaixo).

## Lembretes no Slack (Google Apps Script)

O código está em `apps_script/lembretes_slack.gs` e fica instalado dentro da planilha Painel ESTAT · Bases (Extensões > Apps Script). Ele roda nos servidores do Google, sem custo e sem nada ligado do nosso lado:

- Lê as abas `demandas` e `pessoas` e manda uma mensagem direta por pessoa, pelo app Painel ESTAT do Slack.
- Lembrete quando faltam 3 dias, 1 dia ou é o dia do prazo; cobrança das atrasadas só na segunda e na quinta. Roda todos os dias, inclusive sábado e domingo.
- Acha cada pessoa no Slack pelo e-mail da aba `pessoas` (ou pelo `slack_id`, se preenchido).
- Registra cada envio na aba `envios_slack` e não manda duas vezes no mesmo dia.

Configuração (uma vez): em Configurações do projeto > Propriedades do script, criar `SLACK_TOKEN` com o Bot User OAuth Token (`xoxb-`) do app Painel ESTAT. Depois rodar `previa` (mostra o que seria enviado, sem enviar), `testarComigo` (manda só para o e-mail de teste) e `configurar` (liga o envio diário, por volta das 9h, todos os dias). `desligar` desliga.

**Aviso na hora:** ao criar uma demanda no painel (ou trocar o responsável de uma demanda), o próprio painel manda uma mensagem direta para o responsável com nome, descrição, prazo, prioridade, plano e diretoria. Para isso, o `.Renviron` precisa da linha `SLACK_TOKEN=xoxb-...` (o mesmo token das Propriedades do script). O formulário tem a opção "Avisar o responsável no Slack agora" para quando não quiser avisar. O envio também fica registrado na aba `envios_slack`, com status começando por "nova demanda". Código em `R/slack.R`.

O app Painel ESTAT do Slack fica em api.slack.com/apps. Para a próxima gestão continuar mexendo nele, adicione a pessoa em Collaborators.

## Planilha de bases (Google Sheets)

Crie uma planilha no Google Sheets para as bases e coloque o ID dela em `ESTAT_PLANILHA_ID` no `.Renviron`. Ela tem uma aba LEIA-ME explicando cada aba, quem atualiza e quando. Abas: demandas, sugestoes, portal_bj, metas, objetivos, planos, premissas, clima, diversidade e csat_nps.

Com `ESTAT_ARMAZENAMENTO=gsheets`, o dashboard lê todas essas abas da planilha (em vez dos CSVs de `data/`) e grava demandas e sugestões nela. Sem essa variável, tudo continua vindo dos CSVs, o que serve para rodar localmente.

## Publicar no shinyapps.io (importante)

O shinyapps.io **apaga arquivos gravados pelo app quando ele reinicia**. Rodando lá com demandas em CSV, as demandas cadastradas somem. Por isso, lá o app precisa usar a planilha:

1. Crie uma conta de serviço no Google Cloud (com a Google Sheets API ativada) e baixe a chave JSON. O app procura a chave nesta ordem: o caminho em `ESTAT_CREDENCIAIS`, `credenciais.json` na pasta do app, `~/.estat/credenciais.json` e, por fim, qualquer chave de conta de serviço (.json) na pasta do app. Guardar em `~/.estat/credenciais.json` evita perder a chave quando a pasta do app é trocada por uma versão nova.
2. Compartilhe a planilha Painel ESTAT · Bases com o e-mail da conta de serviço, como editor.
3. Crie um arquivo `.Renviron` na pasta do app com a linha `ESTAT_ARMAZENAMENTO=gsheets`. O app autentica sozinho ao iniciar.

A página Diretoria Executiva mostra onde as edições estão sendo gravadas: uma faixa verde quando vão para a planilha, ou um aviso vermelho com o motivo quando estão indo só para os CSVs locais. Se algo foi gravado localmente nesse meio tempo, `source("scripts/enviar_csv_para_planilha.R")` leva para a planilha (só acrescenta, não apaga nada).

O arquivo `R/_disable_autoload.R` precisa continuar na pasta: ele impede o Shiny de carregar `R/` antes do `.Renviron`, o que deixava o app preso no modo CSV.

Essa mesma planilha é o que o Apps Script lê para mandar as cobranças no Slack.

## Dados simulados

`scripts/gerar_dados_simulados.R` recria os CSVs simulados (vendas, Pipefy, qualidade, clima e diversidade). Ele não mexe em demandas, objetivos, planos, premissas, Portal BJ e metas.
