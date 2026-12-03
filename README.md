# Credenciamento Docente PPGE

App R Shiny que diz se o docente atinge a pontuação de credenciamento a partir da nota (quartil empírico acumulado do SJR na área, de 0 a 1) das revistas dos seus artigos.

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
