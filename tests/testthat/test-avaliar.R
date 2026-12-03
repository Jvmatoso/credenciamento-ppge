# Aba Avaliar (módulo Shiny), com shiny::testServer. Base e Lattes fictícios.
source(file.path(raiz, "R", "mod_avaliar.R"), encoding = "UTF-8")

xml_ficticio <- normalizePath(test_path("fixtures", "lattes_ficticio.xml"))
arquivo <- function(caminho, nome = basename(caminho)) {
  data.frame(name = nome, size = file.size(caminho), type = "", datapath = caminho)
}
responder <- function(session, id, valor) {
  do.call(session$setInputs, stats::setNames(list(valor), id))
}

# No Lattes fictício: notas 0.5 (2022), 1 (2023), 0.25, 0.75, 1 (2021, fora da
# janela base), 0.5 (nome aproximado), fora do SJR e um aceito.

test_that("upload, confirmação de revista e licenças recalculam a nota", {
  shiny::testServer(mod_avaliar_server, args = list(base = criar_base_ficticia()), {
    session$setInputs(arquivo = arquivo(xml_ficticio))
    expect_null(erro())
    expect_equal(docente()$nome, "Maria José da Conceição Fictícia")
    expect_equal(resultado()$pontuacao, 2.75)
    expect_true(resultado()$credenciado)
    expect_equal(pendentes(), 6)
    expect_s3_class(output$resultado$html, "html")

    # recusa a revista de nome parecido: nota 0
    responder(session, id_aprox(6), "nao")
    expect_length(pendentes(), 0)
    expect_true(is.na(artigos()$sourceid[6]))
    expect_equal(resultado()$pontuacao, 2.5)

    # parental: janela de 6 anos, o artigo de 2021 (nota 1) entra
    session$setInputs(tipo = "parental", ano = "2023", meses = NA, adicionar = 1)
    expect_equal(nrow(licencas()), 1)
    expect_equal(length(resultado()$janela), 6)
    expect_equal(resultado()$pontuacao, 3.25)

    # saúde sem meses não entra
    session$setInputs(tipo = "saude", ano = "2022", meses = NA, adicionar = 2)
    expect_equal(nrow(licencas()), 1)

    # saúde só amplia depois do captcha + declaração
    session$setInputs(meses = 3, adicionar = 3)
    expect_equal(nrow(licencas()), 2)
    expect_true(precisa())
    expect_equal(length(resultado()$janela), 6)

    session$setInputs(resposta = captcha(), declaracao = FALSE, confirmar = 1)
    expect_false(verificado())
    antigo <- captcha()
    session$setInputs(resposta = "errado", declaracao = TRUE, confirmar = 2)
    expect_false(verificado())
    expect_false(identical(captcha(), antigo))   # imagem nova após erro
    session$setInputs(resposta = tolower(captcha()), confirmar = 3)
    expect_true(verificado())
    expect_equal(length(resultado()$janela), 7)

    # PcD pede verificar de novo
    session$setInputs(pcd = TRUE)
    expect_false(verificado())
    expect_equal(length(resultado()$janela), 6)
    session$setInputs(resposta = captcha(), confirmar = 4)
    expect_equal(length(resultado()$janela), 8)

    # remover a licença de saúde
    session$setInputs(tabela_licencas_rows_selected = 2, remover = 1)
    expect_equal(licencas()$tipo, "parental")
    expect_equal(length(resultado()$janela), 7)

    # Excel
    f <- output$baixar
    expect_true(file.exists(f))
  })
})

test_that("arquivo errado dá erro amigável e limpa o resultado", {
  shiny::testServer(mod_avaliar_server, args = list(base = criar_base_ficticia()), {
    session$setInputs(arquivo = arquivo(xml_ficticio, "curriculo.pdf"))
    expect_match(erro(), ".zip ou .xml", fixed = TRUE)
    expect_null(artigos())

    nao_lattes <- withr::local_tempfile(fileext = ".xml")
    writeLines("<?xml version='1.0'?><OUTRO/>", nao_lattes)
    session$setInputs(arquivo = arquivo(nao_lattes))
    expect_match(erro(), "Lattes")

    session$setInputs(arquivo = arquivo(xml_ficticio))
    expect_null(erro())
    expect_false(is.null(artigos()))
  })
})

test_that("sem base do SJR o app avisa em vez de quebrar", {
  shiny::testServer(mod_avaliar_server, args = list(base = NULL), {
    session$setInputs(arquivo = arquivo(xml_ficticio))
    expect_match(erro(), "base do SJR")
    expect_null(artigos())
  })
})

test_that("tabela de artigos explica cada situação", {
  a <- casar_artigos(ler_lattes(xml_ficticio)$artigos, criar_base_ficticia())
  t <- tabela_artigos(avaliar(a, criar_base_ficticia()$notas)$artigos)
  expect_equal(t$Casamento[c(1, 3, 6, 7)],
               c("Pelo ISSN", "Pelo nome", "Nome parecido: confirme acima", "Não está no SJR (nota 0)"))
  expect_equal(t$`Situação`[c(1, 5, 8)],
               c("Conta na nota", "Fora da janela de anos", "Aceito, ainda não publicado: não conta"))
})

test_that("tabela da tela junta a revista numa coluna só", {
  a <- casar_artigos(ler_lattes(xml_ficticio)$artigos, criar_base_ficticia())
  r <- avaliar(a, criar_base_ficticia()$notas)$artigos
  t <- tabela_tela(r, situacao = FALSE)
  expect_false(any(c("Periódico no Lattes", "Situação") %in% names(t)))
  expect_equal(t$Revista[c(2, 7)], c("Statistics and Computing", r$periodico[7]))
})

test_that("a avaliação é gravada quando o resultado para de mudar, uma vez por mudança", {
  gravadas <- list()
  persistir <- function(docente, resultado) {
    gravadas[[length(gravadas) + 1]] <<- list(docente = docente, resultado = resultado)
  }
  shiny::testServer(mod_avaliar_server,
                    args = list(base = criar_base_ficticia(), persistir = persistir), {
    session$setInputs(arquivo = arquivo(xml_ficticio))
    expect_length(gravadas, 0)                  # ainda dentro da espera
    session$elapse(CONFIG$salvar_espera_ms + 100)
    expect_length(gravadas, 1)
    expect_equal(gravadas[[1]]$resultado$pontuacao, 2.75)
    expect_equal(gravadas[[1]]$docente$nome, "Maria José da Conceição Fictícia")

    session$elapse(CONFIG$salvar_espera_ms + 100)
    expect_length(gravadas, 1)                  # nada mudou: não grava de novo

    session$setInputs(tipo = "parental", ano = "2023", meses = NA, adicionar = 1)
    session$elapse(CONFIG$salvar_espera_ms + 100)
    expect_length(gravadas, 2)
    expect_equal(length(gravadas[[2]]$resultado$janela), 6)
  })
})

test_that("erro ao gravar não derruba a aba", {
  shiny::testServer(mod_avaliar_server,
                    args = list(base = criar_base_ficticia(),
                                persistir = function(...) stop("sem rede")), {
    session$setInputs(arquivo = arquivo(xml_ficticio))
    expect_warning(session$elapse(CONFIG$salvar_espera_ms + 100), "sem rede")
    expect_equal(resultado()$pontuacao, 2.75)
  })
})
