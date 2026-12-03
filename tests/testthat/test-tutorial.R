# Aba Tutorial: o texto usa os números de CONFIG.
source(file.path(raiz, "R", "mod_avaliar.R"), encoding = "UTF-8")
source(file.path(raiz, "R", "mod_tutorial.R"), encoding = "UTF-8")

test_that("o tutorial mostra as regras com os valores de CONFIG", {
  texto <- as.character(mod_tutorial_ui("tutorial"))
  expect_match(texto, "1,25")
  expect_match(texto, "2022 a 2025")
  expect_match(texto, paste0("+", CONFIG$anos_por_parental, " anos por licença"), fixed = TRUE)
  expect_match(texto, "janela de 5 anos")
  expect_match(texto, paste(CONFIG$max_artigos, "de maior nota"))
})

test_that("o exemplo da nota bate com Fn", {
  expect_match(exemplo_nota(200, 150), "150/200 = 0,75")
})
