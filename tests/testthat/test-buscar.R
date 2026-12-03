# Busca por revista (nome ou ISSN). Dados fictícios.

revistas <- data.frame(
  sourceid = 1:4,
  titulo = c("Journal of Statistics", "Statistics and Computing",
             "Revista Brasileira de Estatística", "Annals of Statistics"),
  nota = c(0.75, 1, 0, 0.5),
  rank = c(2L, 1L, NA, 3L), n = 3L,
  area = "Mathematics",
  sjr_max = c(1.2, 3.1, NA, 0.8)
)
revistas$title_norm <- normalizar_titulo(revistas$titulo)
issn <- data.frame(issn = c("12345678", "8765432X"), sourceid = c(2, 3))

test_that("busca por parte do nome, sem caixa nem acento", {
  r <- buscar_revista("statistics", revistas, issn)
  expect_setequal(r$sourceid, c(1, 2, 4))
  expect_equal(buscar_revista("ESTATISTICA brasileira", revistas, issn)$sourceid, 3)
})

test_that("nome exato vem primeiro", {
  expect_equal(buscar_revista("the annals of statistics", revistas, issn)$sourceid[1], 4)
})

test_that("busca por ISSN, com ou sem hífen", {
  expect_equal(buscar_revista("1234-5678", revistas, issn)$sourceid, 2)
  expect_equal(buscar_revista("8765432x", revistas, issn)$sourceid, 3)
  expect_equal(nrow(buscar_revista("0000-0000", revistas, issn)), 0)
})

test_that("termo vazio ou sem resultado devolve tabela vazia", {
  expect_equal(nrow(buscar_revista("", revistas, issn)), 0)
  expect_equal(nrow(buscar_revista("   ", revistas, issn)), 0)
  expect_equal(nrow(buscar_revista("física", revistas, issn)), 0)
  expect_equal(nrow(buscar_revista("!!!", revistas, issn)), 0)
})
