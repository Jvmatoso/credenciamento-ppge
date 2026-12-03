# Conexões com data/sjr.sqlite (só leitura) e app.sqlite (docentes, artigos e
# avaliações), e a sincronização do app.sqlite com um repositório privado no
# GitHub. Não depende de Shiny.

# SJR ----------------------------------------------------------------------

conectar_sjr <- function(caminho = "data/sjr.sqlite") {
  if (!file.exists(caminho)) stop("Base SJR não encontrada: ", caminho)
  DBI::dbConnect(RSQLite::SQLite(), caminho, flags = RSQLite::SQLITE_RO)
}

# journal_nota inteira na memória (sourceid, nota, area, sjr_max, rank, n).
# Chamar uma vez ao subir o app.
carregar_notas <- function(con) {
  DBI::dbGetQuery(con, "SELECT * FROM journal_nota")
}

# Revistas com a nota, para a busca por revista. Revista sem nota vale 0.
carregar_revistas <- function(con) {
  r <- DBI::dbGetQuery(con, "
    SELECT j.sourceid, j.titulo, j.title_norm, n.nota, n.area, n.sjr_max, n.rank, n.n
    FROM journal j LEFT JOIN journal_nota n ON n.sourceid = j.sourceid")
  r$nota[is.na(r$nota)] <- 0
  r
}

carregar_issn <- function(con) {
  DBI::dbGetQuery(con, "SELECT issn, sourceid FROM journal_issn")
}

# Tudo o que o app usa do SJR, lido uma vez ao subir o app.
# Sem a base (ainda não construída), devolve NULL e o app avisa nas abas.
carregar_base_sjr <- function(caminho = "data/sjr.sqlite") {
  if (!file.exists(caminho)) return(NULL)
  con <- conectar_sjr(caminho)
  on.exit(DBI::dbDisconnect(con))
  list(notas = carregar_notas(con), revistas = carregar_revistas(con),
       issn = carregar_issn(con))
}

# app.sqlite ---------------------------------------------------------------
# Guarda o Lattes casado e a pontuação. Das licenças, só os anos de extensão
# aplicados: nunca o tipo ou o motivo (LGPD).

ESQUEMA_APP <- c(
  "CREATE TABLE IF NOT EXISTS docente (
     chave         TEXT PRIMARY KEY,   -- id do Lattes, ou 'nome:<nome>' sem id
     id_lattes     TEXT,
     nome          TEXT NOT NULL,
     atualizado_em TEXT NOT NULL)",
  "CREATE TABLE IF NOT EXISTS artigo (
     chave     TEXT NOT NULL REFERENCES docente(chave),
     titulo    TEXT, ano INTEGER, periodico TEXT, issn TEXT, doi TEXT,
     tipo      TEXT,                   -- publicado ou aceito
     sourceid  TEXT,                   -- NULL = fora do SJR
     metodo    TEXT,                   -- issn, nome, aproximado ou manual
     nota      REAL,
     conta     INTEGER)                -- 1 se está entre os que formam a nota",
  "CREATE INDEX IF NOT EXISTS artigo_chave ON artigo(chave)",
  "CREATE TABLE IF NOT EXISTS avaliacao (
     id            INTEGER PRIMARY KEY AUTOINCREMENT,
     chave         TEXT NOT NULL REFERENCES docente(chave),
     data          TEXT NOT NULL,
     pontuacao     REAL NOT NULL,
     credenciado   INTEGER NOT NULL,
     janela_inicio INTEGER NOT NULL,
     janela_fim    INTEGER NOT NULL,
     anos_extensao INTEGER NOT NULL)",
  "CREATE INDEX IF NOT EXISTS avaliacao_chave ON avaliacao(chave)"
)

# Abre (e cria, se preciso) o app.sqlite. Fechar com DBI::dbDisconnect().
conectar_app <- function(caminho = CONFIG$app_db) {
  con <- DBI::dbConnect(RSQLite::SQLite(), caminho)
  for (sql in ESQUEMA_APP) DBI::dbExecute(con, sql)
  con
}

# Chave do docente: o id do Lattes ou, sem ele, o nome.
chave_docente <- function(docente) {
  id <- docente$id_lattes
  if (length(id) == 1 && !is.na(id) && nzchar(trimws(id))) return(trimws(id))
  paste0("nome:", tolower(trimws(docente$nome)))
}

agora_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Grava uma avaliação: atualiza o docente, troca os artigos dele pelos atuais
# e acrescenta uma linha em `avaliacao`, tudo numa transação.
#   docente:   list(nome, id_lattes)
#   resultado: saída de avaliar() (artigos já casados e anotados)
salvar_avaliacao <- function(con, docente, resultado) {
  chave <- chave_docente(docente)
  a <- resultado$artigos
  coluna <- function(nome, tipo = NA_character_) {
    if (nome %in% names(a)) a[[nome]] else rep(tipo, nrow(a))
  }
  artigos <- data.frame(
    chave = rep(chave, nrow(a)),
    titulo = coluna("titulo"), ano = as.integer(a$ano),
    periodico = coluna("periodico"), issn = coluna("issn"), doi = coluna("doi"),
    tipo = coluna("tipo"), sourceid = as.character(a$sourceid),
    metodo = coluna("metodo"), nota = a$nota, conta = as.integer(a$conta),
    stringsAsFactors = FALSE
  )
  quando <- agora_utc()

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "
      INSERT INTO docente (chave, id_lattes, nome, atualizado_em) VALUES (?, ?, ?, ?)
      ON CONFLICT(chave) DO UPDATE SET nome = excluded.nome,
        id_lattes = excluded.id_lattes, atualizado_em = excluded.atualizado_em",
      params = list(chave, as.character(docente$id_lattes %||% NA), docente$nome, quando))
    DBI::dbExecute(con, "DELETE FROM artigo WHERE chave = ?", params = list(chave))
    if (nrow(artigos) > 0) DBI::dbAppendTable(con, "artigo", artigos)
    DBI::dbExecute(con, "
      INSERT INTO avaliacao (chave, data, pontuacao, credenciado, janela_inicio,
                             janela_fim, anos_extensao) VALUES (?, ?, ?, ?, ?, ?, ?)",
      params = list(chave, quando, resultado$pontuacao, as.integer(resultado$credenciado),
                    as.integer(min(resultado$janela)), as.integer(max(resultado$janela)),
                    as.integer(length(resultado$janela) - CONFIG$janela_base)))
  })
  invisible(chave)
}

# Sincronização com o GitHub -------------------------------------------------
# A hospedagem gratuita apaga os arquivos gravados ao reiniciar, então o
# app.sqlite fica guardado num repositório privado: baixa ao subir o app e
# envia após cada avaliação (API de conteúdo do GitHub). Configuração só por
# variáveis de ambiente (.Renviron local, secrets na hospedagem):
#   APP_GITHUB_TOKEN    token com permissão de escrita em Contents no repositório
#   APP_GITHUB_REPO     "dono/repositorio" (privado)
#   APP_GITHUB_ARQUIVO  caminho do arquivo no repositório (padrão: app.sqlite)
#   APP_GITHUB_BRANCH   branch (padrão: a principal do repositório)
# Sem token ou repositório, a sincronização fica desligada (uso local).

config_sync <- function() {
  token <- Sys.getenv("APP_GITHUB_TOKEN")
  repo  <- Sys.getenv("APP_GITHUB_REPO")
  if (!nzchar(token) || !nzchar(repo)) return(NULL)
  if (!grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$", repo)) {
    stop("APP_GITHUB_REPO deve ser 'dono/repositorio'.")
  }
  arquivo <- Sys.getenv("APP_GITHUB_ARQUIVO", "app.sqlite")
  branch  <- Sys.getenv("APP_GITHUB_BRANCH")
  list(token = token, repo = repo, arquivo = arquivo,
       branch = if (nzchar(branch)) branch else NULL)
}

# Requisição para o arquivo do app.sqlite na API de conteúdo do GitHub.
# Não lança erro por status HTTP: quem chama confere o status.
requisicao_github <- function(sync, accept = "application/vnd.github+json") {
  httr2::request("https://api.github.com") |>
    httr2::req_url_path_append("repos", strsplit(sync$repo, "/")[[1]],
                               "contents", strsplit(sync$arquivo, "/")[[1]]) |>
    httr2::req_url_query(ref = sync$branch) |>
    httr2::req_auth_bearer_token(sync$token) |>
    httr2::req_headers(Accept = accept, `X-GitHub-Api-Version` = "2022-11-28") |>
    httr2::req_user_agent("credenciamento-docente") |>
    httr2::req_timeout(CONFIG$sync_timeout_s) |>
    httr2::req_error(is_error = function(resp) FALSE)
}

erro_github <- function(acao, resp) {
  stop(sprintf("GitHub: não foi possível %s o app.sqlite (HTTP %d).",
               acao, httr2::resp_status(resp)), call. = FALSE)
}

# Baixa o app.sqlite do repositório para `destino`. Devolve TRUE se baixou e
# FALSE se o arquivo ainda não existe lá; outro problema é erro.
baixar_app_db <- function(sync, destino) {
  resp <- httr2::req_perform(requisicao_github(sync, "application/vnd.github.raw+json"))
  status <- httr2::resp_status(resp)
  if (status == 404) return(FALSE)
  if (status != 200) erro_github("baixar", resp)
  temp <- paste0(destino, ".baixando")
  writeBin(httr2::resp_body_raw(resp), temp)
  if (!file.rename(temp, destino)) stop("Não foi possível gravar ", destino)
  TRUE
}

# sha atual do arquivo no repositório (NULL se ainda não existe).
sha_remoto <- function(sync) {
  resp <- httr2::req_perform(requisicao_github(sync))
  status <- httr2::resp_status(resp)
  if (status == 404) return(NULL)
  if (status != 200) erro_github("consultar", resp)
  httr2::resp_body_json(resp)$sha
}

# Envia o app.sqlite local para o repositório (cria ou substitui o arquivo).
# Se o arquivo mudou no meio do caminho (409), tenta de novo uma vez com o sha
# novo: vale a versão local, que veio do repositório ao subir o app.
enviar_app_db <- function(sync, origem, tentativas = 2) {
  conteudo <- openssl::base64_encode(readBin(origem, "raw", file.size(origem)))
  for (i in seq_len(tentativas)) {
    corpo <- list(message = paste("Avaliação de", agora_utc()),
                  content = conteudo, sha = sha_remoto(sync), branch = sync$branch)
    resp <- requisicao_github(sync) |>
      httr2::req_method("PUT") |>
      httr2::req_body_json(Filter(Negate(is.null), corpo)) |>
      httr2::req_perform()
    status <- httr2::resp_status(resp)
    if (status %in% c(200, 201)) return(invisible(TRUE))
    if (status != 409 || i == tentativas) erro_github("enviar", resp)
  }
}

# Ao subir o app: baixa o app.sqlite do repositório e cria as tabelas que
# faltarem. Devolve a configuração de sincronização a usar dali em diante.
# Se o download falhar, a sincronização é desligada nesta execução: enviar
# um app.sqlite vazio apagaria o que já está guardado no repositório.
iniciar_app_db <- function(caminho = CONFIG$app_db, sync = config_sync()) {
  if (!is.null(sync)) {
    ok <- tryCatch({ baixar_app_db(sync, caminho); TRUE }, error = function(e) {
      warning(conditionMessage(e), " Sincronização desligada até reiniciar o app.",
              call. = FALSE)
      FALSE
    })
    if (!ok) sync <- NULL
  }
  DBI::dbDisconnect(conectar_app(caminho))
  sync
}

# Grava a avaliação no app.sqlite e, com a sincronização ligada, envia o
# arquivo ao repositório.
registrar_avaliacao <- function(docente, resultado, caminho = CONFIG$app_db, sync = NULL) {
  con <- conectar_app(caminho)
  salvar_avaliacao(con, docente, resultado)
  DBI::dbDisconnect(con)
  if (!is.null(sync)) enviar_app_db(sync, caminho)
  invisible(TRUE)
}
