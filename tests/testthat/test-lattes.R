# Leitura do Lattes. Currículo fictício feito à mão (fixtures/), em ISO-8859-1.

xml_ficticio <- test_path("fixtures", "lattes_ficticio.xml")
zip_ficticio <- test_path("fixtures", "lattes_ficticio.zip")

test_that("lê nome, id e artigos do .xml, com acento", {
  l <- ler_lattes(xml_ficticio)
  expect_equal(l$nome, "Maria José da Conceição Fictícia")
  expect_equal(l$id_lattes, "0000000000000001")
  a <- l$artigos
  expect_named(a, c("titulo", "ano", "periodico", "issn", "doi", "tipo"))
  expect_equal(nrow(a), 8)
  expect_type(a$ano, "integer")
  expect_equal(a$titulo[1], "Estimação robusta em séries temporais")
  expect_equal(a$periodico[3], "Revista Brasileira de Estatística")
  expect_equal(a$periodico[4], "Probability & Analysis")
  expect_equal(a$issn[1:2], c("1234-5678", "8765432x"))
  expect_true(is.na(a$issn[3]))   # ISSN vazio vira NA
  expect_true(is.na(a$doi[2]))
  expect_equal(a$doi[1], "10.0000/ficticio.1")
})

test_that("artigo aceito vem marcado e separado dos publicados", {
  a <- ler_lattes(xml_ficticio)$artigos
  expect_equal(a$tipo, c(rep(CONFIG$tipos_artigo[["conta"]], 7), CONFIG$tipos_artigo[["nao_conta"]]))
  expect_equal(a$titulo[8], "Inferência bayesiana")
})

test_that("o .zip dá o mesmo resultado que o .xml (lê só o curriculo.xml)", {
  expect_identical(ler_lattes(zip_ficticio), ler_lattes(xml_ficticio))
})

test_that("zip ou xml é decidido pelo conteúdo, não pela extensão", {
  sem_ext <- withr::local_tempfile()
  file.copy(zip_ficticio, sem_ext)
  expect_equal(nrow(ler_lattes(sem_ext)$artigos), 8)
})

test_that("zip sem curriculo.xml, XML que não é Lattes e lixo dão erro claro", {
  expect_error(ler_lattes(test_path("fixtures", "sem_curriculo.zip")), "curriculo.xml")
  outro <- withr::local_tempfile(fileext = ".xml")
  writeLines('<?xml version="1.0"?><RAIZ/>', outro)
  expect_error(ler_lattes(outro), "Lattes")
  lixo <- withr::local_tempfile(fileext = ".xml")
  writeLines("isto não é xml", lixo)
  expect_error(ler_lattes(lixo), "XML")
  expect_error(ler_lattes(tempfile()), "não encontrado")
})

test_that("entidade externa não é expandida", {
  segredo <- withr::local_tempfile(fileext = ".txt")
  writeLines("SEGREDO", segredo)
  xxe <- withr::local_tempfile(fileext = ".xml")
  writeLines(c(
    '<?xml version="1.0" encoding="ISO-8859-1"?>',
    sprintf('<!DOCTYPE CURRICULO-VITAE [<!ENTITY x SYSTEM "file:///%s">]>',
            utils::URLencode(normalizePath(segredo, winslash = "/"))),
    '<CURRICULO-VITAE><DADOS-GERAIS NOME-COMPLETO="A"/><NOME>&x;</NOME></CURRICULO-VITAE>'
  ), xxe)
  texto <- tryCatch(as.character(ler_xml_lattes(xxe)), error = function(e) "")
  expect_false(grepl("SEGREDO", texto))
})

test_that("currículo sem artigos devolve tabela vazia com as colunas", {
  vazio <- withr::local_tempfile(fileext = ".xml")
  writeLines('<CURRICULO-VITAE><DADOS-GERAIS NOME-COMPLETO="Fulano"/></CURRICULO-VITAE>', vazio)
  l <- ler_lattes(vazio)
  expect_equal(l$nome, "Fulano")
  expect_true(is.na(l$id_lattes))
  expect_equal(nrow(l$artigos), 0)
  expect_named(l$artigos, c("titulo", "ano", "periodico", "issn", "doi", "tipo"))
})

test_that("validar_upload aceita só .zip/.xml até o limite do CONFIG", {
  expect_null(validar_upload("curriculo.zip", 1000))
  expect_null(validar_upload("CURRICULO.XML", 1000))
  expect_match(validar_upload("curriculo.pdf", 1000), ".zip ou .xml", fixed = TRUE)
  expect_match(validar_upload("semextensao", 1000), ".zip ou .xml", fixed = TRUE)
  expect_match(validar_upload("c.zip", CONFIG$upload_max_mb * 1024^2 + 1), "MB")
  expect_match(validar_upload("c.xml", 0), "vazio")
})
