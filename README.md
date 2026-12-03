# Credenciamento Docente PPGE

App R Shiny que diz se o docente atinge a pontuação de credenciamento a partir da nota (quartil empírico acumulado do SJR na área, de 0 a 1) das revistas dos seus artigos.

**Site:** https://joaomatoso.shinyapps.io/credenciamento-ppge/ (pede usuário e senha).

## Autores

| Nome | RA |
|---|---|
| Artur de Araújo Pan | 245001 |
| João Vitor Matoso Alvarenga | 273598 |
| João Vitor Saes Casagrande | 175886 |
| Mateus Parreiras Gratagliano Farah | 254775 |
| Pedro Blumtritt Campoi | 184278 |

## O que o site faz

O docente sobe o currículo Lattes (`.xml` ou o `.zip` baixado da Plataforma Lattes) e o app:

1. lê os artigos publicados e casa cada um com uma revista do SJR (Scimago Journal Rank), pelo ISSN ou pelo nome;
2. dá a cada revista uma nota de 0 a 1: a posição do seu maior SJR de 2022 a 2025 entre as revistas da mesma área (a melhor da área vale 1);
3. soma as notas dos 4 melhores artigos da janela de 2022 a 2025 e diz se o docente está credenciado (soma de pelo menos 1,25);
4. amplia a janela para trás se o docente teve licença maternidade/paternidade, de saúde ou é PcD, pedindo um captcha e uma declaração de veracidade nos dois últimos casos.

Abas do site:

| Aba | Para quê |
|---|---|
| **Avaliar** | Sobe o Lattes, informa as licenças e mostra a pontuação, se está credenciado e os artigos que formaram a nota |
| **Buscar** | Procura uma revista pelo nome ou ISSN e mostra a nota, a área, a posição na área e o maior SJR de 2022 a 2025 |
| **Onde publicar** | Simula quanto a pontuação sobe com um artigo novo numa revista e qual nota falta para credenciar |
| **Tutorial** | Explica como usar o app e como a nota é calculada |

## O que cada arquivo faz

**App**

| Arquivo | O que faz |
|---|---|
| `app.R` | Ponto de entrada: carrega a base do SJR na memória, monta o login e junta as abas |
| `R/config.R` | Todos os números das regras (janela, 4 artigos, nota de corte 1,25, anos por licença, limites do upload) |
| `R/regras.R` | Regras de credenciamento: janela de anos, extensão por licenças, escolha dos 4 melhores artigos, pontuação e simulação de artigo novo |
| `R/lattes.R` | Lê o Lattes (`.zip` ou `.xml`), confere o arquivo e devolve o nome do docente e a tabela de artigos |
| `R/match.R` | Casa cada artigo com uma revista do SJR: ISSN, nome exato, nome parecido (pede confirmação) ou escolha manual |
| `R/aliases.R` | Sinônimos de tags do Lattes e de colunas do CSV do SJR, para aceitar variações de formato |
| `R/captcha.R` | Gera e confere o captcha (imagem com texto distorcido feita no próprio app) |
| `R/db.R` | Lê `data/sjr.sqlite`, grava as avaliações em `app.sqlite` e sincroniza esse arquivo com um repositório privado no GitHub |
| `R/mod_avaliar.R` | Interface da aba Avaliar |
| `R/mod_buscar.R` | Interface da aba Buscar |
| `R/mod_onde_publicar.R` | Interface da aba Onde publicar |
| `R/mod_tutorial.R` | Interface da aba Tutorial |

Os arquivos `regras.R`, `lattes.R`, `match.R`, `captcha.R` e `db.R` não dependem do Shiny e são testados sozinhos.

**Dados do SJR**

| Arquivo | O que faz |
|---|---|
| `data/sjr.sqlite` | Base pronta usada pelo app: revistas, ISSNs e a nota de cada revista |
| `data-raw/baixar_sjr.R` | Confere quais CSVs do SJR já foram baixados e gera uma página com o link de cada um que falta |
| `data-raw/ler_sjr.R` | Lê os CSVs do SJR (ano, área, ISSNs) |
| `data-raw/construir_sqlite.Rmd` | Calcula a nota das revistas em SQL e monta o `data/sjr.sqlite`, documentando e conferindo cada passo |

**Testes e automação**

| Arquivo | O que faz |
|---|---|
| `tests/testthat/test-*.R` | Testes de cada parte: regras, leitura do Lattes, casamento, construção do SQLite, abas, captcha e persistência |
| `tests/testthat/helper-*.R`, `setup.R` | Base do SJR fictícia e funções de apoio aos testes |
| `tests/testthat/fixtures/` | Lattes fictício usado nos testes (nenhum dado real) |
| `.github/workflows/testes.yml` | Roda os testes a cada push |
| `.github/workflows/deploy.yml` | Publica o app no shinyapps.io quando os testes passam |
| `renv.lock`, `renv/`, `.Rprofile`, `DESCRIPTION` | Versões fixas dos pacotes R, para o app rodar igual em qualquer máquina |
