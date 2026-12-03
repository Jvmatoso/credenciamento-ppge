# Aba Onde publicar (módulo Shiny), com shiny::testServer. Base e Lattes fictícios.
source(file.path(raiz, "R", "mod_avaliar.R"), encoding = "UTF-8")
source(file.path(raiz, "R", "mod_onde_publicar.R"), encoding = "UTF-8")

base_op <- criar_base_ficticia()
lattes_op <- casar_artigos(
  ler_lattes(test_path("fixtures", "lattes_ficticio.xml"))$artigos, base_op)
# Linhas 1 e 3 na janela (0.5 + 0.25), 5 fora (2021), 7 fora do SJR, 8 aceito (0.5).
lattes_op <- lattes_op[c(1, 3, 5, 7, 8), ]

avaliacao_fixa <- function(artigos, licencas = NULL) {
  list(docente = shiny::reactive(list(nome = "Docente Fictício")),
       artigos = shiny::reactive(artigos),
       extensoes = shiny::reactive(list(licencas = licencas, pcd = FALSE)))
}

test_that("situação atual, aceitos e simulação de uma revista", {
  shiny::testServer(mod_onde_publicar_server,
                    args = list(base = base_op, avaliacao = avaliacao_fixa(lattes_op)), {
    expect_equal(atual()$pontuacao, 0.75)
    expect_equal(necessaria(), 0.5)
    expect_s3_class(output$situacao$html, "html")

    expect_equal(aceitos()$pontuacao, 1.25)
    expect_true(aceitos()$credenciado)

    session$setInputs(termo = "statistics")
    session$elapse(500)
    expect_equal(nrow(achadas()), 3)
    i <- which(achadas()$titulo == "Statistics and Computing")
    session$setInputs(achadas_rows_selected = i)
    expect_equal(simulacao()$depois$pontuacao, 1.75)
    expect_true(simulacao()$depois$credenciado)
    expect_s3_class(output$simulacao$html, "html")
    expect_false(is.null(output$tabela_simulada))

    # lista da área: sugere a área mais frequente e só traz nota >= 0.5
    expect_s3_class(output$escolha_area$html, "html")
    session$setInputs(area = "Mathematics")
    expect_false(is.null(output$suficientes))
  })
})

test_that("licença da aba Avaliar amplia a janela da simulação", {
  lic <- data.frame(tipo = "parental", ano_inicio = 2023, meses = NA)
  shiny::testServer(mod_onde_publicar_server,
                    args = list(base = base_op, avaliacao = avaliacao_fixa(lattes_op, lic)), {
    expect_equal(atual()$pontuacao, 1.75)   # o de 2021 (nota 1) entra
    expect_equal(necessaria(), 0)
  })
})

test_that("sem Lattes parte de zero; sem base avisa", {
  shiny::testServer(mod_onde_publicar_server,
                    args = list(base = base_op, avaliacao = avaliacao_fixa(NULL)), {
    expect_equal(atual()$pontuacao, 0)
    expect_equal(necessaria(), CONFIG$pontuacao_minima)
    expect_match(as.character(output$situacao$html), "aba Avaliar")
    session$setInputs(termo = "annals")
    session$elapse(500)
    session$setInputs(achadas_rows_selected = 1)
    expect_equal(simulacao()$depois$pontuacao, 1)
    expect_false(simulacao()$depois$credenciado)
  })
  shiny::testServer(mod_onde_publicar_server,
                    args = list(base = NULL, avaliacao = avaliacao_fixa(NULL)), {
    expect_match(as.character(output$situacao$html), "Base do SJR")
  })
})

test_that("texto da nota necessária cobre os três casos", {
  expect_match(texto_necessaria(0), "já atinge")
  expect_match(texto_necessaria(0.5), "0,500 ou mais")
  expect_match(texto_necessaria(1.25), "Nenhuma revista")
})
