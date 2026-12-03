# Casamento artigo -> periódico do SJR. Base e currículo fictícios.

base_ficticia <- criar_base_ficticia()  # helper-base.R

casados <- casar_artigos(ler_lattes(test_path("fixtures", "lattes_ficticio.xml"))$artigos,
                         base_ficticia)

test_that("casa por ISSN com ou sem hífen e com x minúsculo", {
  expect_equal(casados$sourceid[1:2], c("1", "2"))
  expect_equal(casados$metodo[1:2], c("issn", "issn"))
  expect_equal(casados$revista_sjr[2], "Statistics and Computing")
})

test_that("casa pelo nome normalizado: acento, & e The", {
  expect_equal(casados$sourceid[3:5], c("3", "4", "5"))
  expect_equal(casados$metodo[3:5], rep("nome", 3))  # o 4 tem ISSN fora do SJR
  expect_equal(casados$similaridade[1:5], rep(1, 5))
  expect_false(any(casados$confirmar[1:5]))
})

test_that("nome aproximado casa e pede confirmação", {
  expect_equal(casados$sourceid[6], "6")
  expect_equal(casados$metodo[6], "aproximado")
  expect_true(casados$confirmar[6])
  expect_gte(casados$similaridade[6], CONFIG$jw_minimo)
})

test_that("sem casamento fica para escolha manual, com sourceid NA", {
  expect_true(is.na(casados$sourceid[7]))
  expect_equal(casados$metodo[7], "manual")
  expect_true(is.na(casados$revista_sjr[7]))
  expect_false(casados$confirmar[7])
})

test_that("o limiar de Jaro-Winkler vem do CONFIG", {
  antigo <- CONFIG
  withr::defer(CONFIG <<- antigo)
  CONFIG$jw_minimo <<- 0.9999
  r <- casar_artigos(casados[6, c("periodico", "issn")], base_ficticia)
  expect_equal(r$metodo, "manual")
})

test_that("artigo aceito também é casado (aba Onde publicar)", {
  expect_equal(casados$sourceid[8], "1")
  expect_equal(casados$tipo[8], CONFIG$tipos_artigo[["nao_conta"]])
})

test_that("periódico vazio ou NA não casa e tabela vazia funciona", {
  r <- casar_artigos(data.frame(periodico = c(NA, "", "!!!"), issn = NA), base_ficticia)
  expect_equal(r$metodo, rep("manual", 3))
  expect_equal(nrow(casar_artigos(data.frame(periodico = character(), issn = character()),
                                  base_ficticia)), 0)
})

test_that("definir_revista grava a escolha manual e valida o sourceid", {
  r <- definir_revista(casados, c(6, 7), c("6", NA), base_ficticia)
  expect_equal(r$sourceid[6:7], c("6", NA))
  expect_equal(r$metodo[6:7], c("manual", "manual"))
  expect_false(any(r$confirmar))
  expect_error(definir_revista(casados, 7, "999", base_ficticia), "não encontrado")
})

test_that("a saída do casamento entra direto em avaliar()", {
  r <- avaliar(casados, base_ficticia$notas)
  # na janela 2022-2025, publicados: 1 (0.5), 2 (1), 3 (0.25), 4 (0.75),
  # 6 (0.5), 7 (fora do SJR); o 5 é de 2021 e o 8 é aceito
  expect_equal(which(r$artigos$conta), c(1, 2, 4, 6))
  expect_equal(r$pontuacao, 2.75)
  expect_true(r$credenciado)
})
