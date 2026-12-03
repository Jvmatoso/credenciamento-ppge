# Credenciamento Docente PPGE

App R Shiny que diz se o docente atinge a pontuação de credenciamento a partir da nota (quartil empírico acumulado do SJR na área, de 0 a 1) das revistas dos seus artigos.

**Site:** https://joaomatoso.shinyapps.io/credenciamento-ppge/ (pede usuário e senha).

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

## Rodar localmente

1. Crie `.Renviron` na raiz com `APP_USUARIO` e `APP_SENHA`.
2. No R: `renv::restore()` e depois `shiny::runApp()`.
3. Testes: `testthat::test_dir("tests/testthat")`.

## Dados dos docentes (`app.sqlite`)

Cada avaliação (docente, artigos casados, pontuação, janela e anos de extensão) é gravada em `app.sqlite`, alguns segundos depois de o resultado parar de mudar. Das licenças, só os anos de extensão são gravados, nunca o tipo ou o motivo (LGPD).

A hospedagem gratuita apaga os arquivos gravados ao reiniciar, então o `app.sqlite` é guardado num repositório **privado** no GitHub: o app baixa o arquivo ao subir e envia de volta após cada avaliação. Para ligar, defina no `.Renviron` (ou nos secrets da hospedagem):

| Variável | O que é |
|---|---|
| `APP_GITHUB_TOKEN` | Token *fine-grained* com acesso só a esse repositório e permissão **Contents: Read and write** |
| `APP_GITHUB_REPO` | `dono/repositorio` |
| `APP_GITHUB_ARQUIVO` | Opcional; caminho do arquivo no repositório (padrão `app.sqlite`) |
| `APP_GITHUB_BRANCH` | Opcional; padrão é a branch principal |
| `APP_DB` | Opcional; caminho local do banco (padrão `app.sqlite`) |

Sem `APP_GITHUB_TOKEN` e `APP_GITHUB_REPO`, o app grava só localmente. Se o download falhar ao subir, a sincronização fica desligada até reiniciar o app, para não sobrescrever no repositório os dados guardados com um banco vazio.

## Atualizar a base SJR


O scimagojr.com bloqueia download por script, então os CSVs são baixados à mão: um arquivo por área e ano, só Journals (o site dá erro ao baixar todas as áreas de uma vez).

1. `Rscript data-raw/baixar_sjr.R` confere `data-raw/sjr_csv/` (fora do Git) e gera `data-raw/sjr_csv/faltam.html` com o link de cada arquivo que falta. Para escolher os anos: `Rscript data-raw/baixar_sjr.R <ano_final> <ano_inicial>`.
2. Abra `faltam.html` no navegador; cada link abre o ranking de uma área. Clique em "Download data" no site e mova o CSV baixado para `data-raw/sjr_csv/`. Não renomeie: o ano é lido do conteúdo e, quando o CSV não traz a coluna `Areas`, a área vem do nome original do arquivo.
3. Repita o passo 1 até aparecer "Completo".
4. Gere `data-raw/construir_sqlite.Rmd` (botão **Knit** no RStudio, ou `rmarkdown::render("data-raw/construir_sqlite.Rmd")` na raiz do projeto). Ele lê os CSVs em R, calcula a nota das revistas em SQL, monta `data/sjr.sqlite` e gera `data-raw/construir_sqlite.html` (fora do Git), que documenta cada passo.

## Publicar (shinyapps.io)

O workflow `.github/workflows/deploy.yml` publica o app no shinyapps.io sempre que os testes passam na `main` (ou à mão, em **Actions → deploy → Run workflow**). O `.Renviron` do app é gerado no workflow a partir dos secrets e nunca entra no Git.

1. Crie uma conta grátis em shinyapps.io. Em **Account → Tokens**, gere um token e anote o nome da conta, o token e o secret.
2. (Para não perder os dados ao reiniciar) crie um repositório **privado** só para os dados e um token *fine-grained* com acesso só a ele e permissão **Contents: Read and write**.
3. No repositório do código, em **Settings → Secrets and variables → Actions**, crie os secrets:

| Secret | Valor |
|---|---|
| `SHINYAPPS_CONTA` | nome da conta no shinyapps.io |
| `SHINYAPPS_TOKEN` | token do shinyapps.io |
| `SHINYAPPS_SECRET` | secret do shinyapps.io |
| `APP_USUARIO` | usuário do login do app |
| `APP_SENHA` | senha do login do app |
| `APP_GITHUB_TOKEN` | token do repositório de dados (opcional) |
| `APP_GITHUB_REPO` | `dono/repositorio` dos dados (opcional) |

O endereço fica `https://<conta>.shinyapps.io/credenciamento-ppge/`. Para outro nome, crie a variável (não secret) `APP_NOME` na mesma tela.

Para trocar a senha: mude o secret `APP_SENHA` e rode o workflow de novo.
