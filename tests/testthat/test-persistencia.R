# Persistência do app.sqlite e sincronização com o GitHub (respostas da API
# simuladas: nada sai para a rede). Dados fictícios.

docente_ficticio <- list(nome = "Maria José da Conceição Fictícia", id_lattes = "0000000000000001")

artigos_ficticios <- function() {
  data.frame(titulo = c("A", "B", "C"), ano = c(2022L, 2023L, 2020L),
             periodico = c("Journal of Statistics", "Statistics and Computing", "Outra"),
             issn = c("12345678", NA, NA), doi = NA_character_,
             tipo = "publicado", sourceid = c("1", "2", NA),
             metodo = c("issn", "nome", "manual"), stringsAsFactors = FALSE)
}

resultado_ficticio <- function(licencas = NULL) {
  avaliar(artigos_ficticios(), criar_base_ficticia()$notas, licencas)
}

banco_temporario <- function(env = parent.frame()) {
  caminho <- withr::local_tempfile(fileext = ".sqlite", .local_envir = env)
  con <- conectar_app(caminho)
  withr::defer(DBI::dbDisconnect(con), envir = env)
  con
}

test_that("salvar_avaliacao grava docente, artigos e avaliação", {
  con <- banco_temporario()
  r <- resultado_ficticio()
  salvar_avaliacao(con, docente_ficticio, r)

  d <- DBI::dbReadTable(con, "docente")
  expect_equal(d$chave, "0000000000000001")
  expect_equal(d$nome, docente_ficticio$nome)

  a <- DBI::dbReadTable(con, "artigo")
  expect_equal(nrow(a), 3)
  expect_equal(a$nota, c(0.5, 1, 0))
  expect_equal(a$conta, c(1L, 1L, 0L))
  expect_true(is.na(a$sourceid[3]))

  v <- DBI::dbReadTable(con, "avaliacao")
  expect_equal(v$pontuacao, 1.5)
  expect_equal(v$credenciado, 1L)
  expect_equal(c(v$janela_inicio, v$janela_fim, v$anos_extensao), c(2022L, 2025L, 0L))
})

test_that("nova avaliação troca os artigos e acumula o histórico", {
  con <- banco_temporario()
  salvar_avaliacao(con, docente_ficticio, resultado_ficticio())
  parental <- data.frame(tipo = "parental", ano_inicio = 2023L, meses = NA)
  salvar_avaliacao(con, docente_ficticio, resultado_ficticio(parental))

  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM docente")$n, 1)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM artigo")$n, 3)
  v <- DBI::dbReadTable(con, "avaliacao")
  expect_equal(v$anos_extensao, c(0L, 2L))
  expect_equal(v$janela_inicio, c(2022L, 2020L))
})

test_that("só os anos de extensão são gravados, nunca o tipo da licença (LGPD)", {
  con <- banco_temporario()
  saude <- data.frame(tipo = "saude", ano_inicio = 2022L, meses = 3)
  salvar_avaliacao(con, docente_ficticio, resultado_ficticio(saude))
  colunas <- unlist(lapply(DBI::dbListTables(con), function(t) DBI::dbListFields(con, t)))
  expect_false(any(grepl("licen|saude|pcd|motivo|meses", colunas, ignore.case = TRUE)))
  valores <- unlist(lapply(DBI::dbListTables(con), function(t) DBI::dbReadTable(con, t)))
  expect_false(any(valores %in% c("saude", "parental")))
})

test_that("sem id do Lattes, o docente é identificado pelo nome", {
  expect_equal(chave_docente(list(nome = " Fulano  ", id_lattes = NA)), "nome:fulano")
  expect_equal(chave_docente(list(nome = "Fulano", id_lattes = "123")), "123")
})

test_that("sincronização desligada sem token ou repositório", {
  withr::local_envvar(APP_GITHUB_TOKEN = NA, APP_GITHUB_REPO = "dono/repo")
  expect_null(config_sync())
  withr::local_envvar(APP_GITHUB_TOKEN = "t", APP_GITHUB_REPO = "dono/repo")
  s <- config_sync()
  expect_equal(s$arquivo, "app.sqlite")
  withr::local_envvar(APP_GITHUB_REPO = "https://github.com/dono/repo")
  expect_error(config_sync(), "dono/repositorio")
})

sync_ficticio <- list(token = "token-ficticio", repo = "dono/repo",
                      arquivo = "dados/app.sqlite", branch = NULL)

test_that("baixar_app_db grava o arquivo, ou devolve FALSE se não existe", {
  destino <- withr::local_tempfile(fileext = ".sqlite")
  httr2::local_mocked_responses(function(req) {
    expect_match(req$url, "/repos/dono/repo/contents/dados/app.sqlite$")
    expect_equal(req$headers$Accept, "application/vnd.github.raw+json")
    httr2::response(200, body = as.raw(1:5))
  })
  expect_true(baixar_app_db(sync_ficticio, destino))
  expect_equal(readBin(destino, "raw", 10), as.raw(1:5))

  httr2::local_mocked_responses(function(req) httr2::response(404))
  expect_false(baixar_app_db(sync_ficticio, destino))

  httr2::local_mocked_responses(function(req) httr2::response(401))
  expect_error(baixar_app_db(sync_ficticio, destino), "HTTP 401")
})

test_that("enviar_app_db manda o conteúdo com o sha atual e tenta de novo no 409", {
  origem <- withr::local_tempfile(fileext = ".sqlite")
  writeBin(as.raw(1:5), origem)
  puts <- list()
  shas <- c("sha1", "sha2")
  httr2::local_mocked_responses(function(req) {
    if (httr2::req_get_method(req) == "GET") {
      sha <- shas[1]; shas <<- shas[-1]
      return(httr2::response_json(body = list(sha = sha)))
    }
    puts[[length(puts) + 1]] <<- req$body$data
    httr2::response(if (length(puts) == 1) 409 else 200)
  })
  enviar_app_db(sync_ficticio, origem)
  expect_length(puts, 2)
  expect_equal(puts[[2]]$sha, "sha2")
  expect_equal(openssl::base64_decode(puts[[2]]$content), as.raw(1:5))
})

test_that("arquivo novo no repositório vai sem sha", {
  origem <- withr::local_tempfile(fileext = ".sqlite")
  writeBin(as.raw(1:5), origem)
  corpo <- NULL
  httr2::local_mocked_responses(function(req) {
    if (httr2::req_get_method(req) == "GET") return(httr2::response(404))
    corpo <<- req$body$data
    httr2::response(201)
  })
  enviar_app_db(sync_ficticio, origem)
  expect_null(corpo$sha)
})

test_that("falha ao baixar desliga a sincronização (não apaga o repositório)", {
  caminho <- withr::local_tempfile(fileext = ".sqlite")
  httr2::local_mocked_responses(function(req) httr2::response(500))
  expect_warning(s <- iniciar_app_db(caminho, sync_ficticio), "desligada")
  expect_null(s)
  con <- DBI::dbConnect(RSQLite::SQLite(), caminho)
  on.exit(DBI::dbDisconnect(con))
  expect_setequal(DBI::dbListTables(con), c("docente", "artigo", "avaliacao", "sqlite_sequence"))
})

test_that("registrar_avaliacao grava e envia ao repositório", {
  caminho <- withr::local_tempfile(fileext = ".sqlite")
  enviados <- 0
  httr2::local_mocked_responses(function(req) {
    if (httr2::req_get_method(req) == "GET") return(httr2::response(404))
    enviados <<- enviados + 1
    httr2::response(201)
  })
  registrar_avaliacao(docente_ficticio, resultado_ficticio(), caminho, sync_ficticio)
  expect_equal(enviados, 1)
  con <- DBI::dbConnect(RSQLite::SQLite(), caminho)
  on.exit(DBI::dbDisconnect(con))
  expect_equal(nrow(DBI::dbReadTable(con, "avaliacao")), 1)
})
