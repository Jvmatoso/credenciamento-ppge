# Simulação da aba "Onde publicar" (sem Shiny). Dados fictícios.

notas_sim <- data.frame(sourceid = as.character(1:6),
                        nota = c(0.50, 0.25, 0.20, 0.90, 0.45, 0.80))
artigos_sim <- function(sourceid, ano = 2024, tipo = "publicado") {
  data.frame(sourceid = as.character(sourceid), ano = ano, tipo = tipo)
}

test_that("artigo novo entra no ano final da janela com a nota da revista", {
  s <- simular_publicacao(artigos_sim(c(1, 2)), notas_sim, "4")
  expect_equal(s$antes$pontuacao, 0.75)
  expect_equal(s$depois$pontuacao, 1.65)
  expect_equal(s$nota_revista, 0.9)
  expect_equal(s$ganho, 0.9)
  expect_false(s$antes$credenciado)
  expect_true(s$depois$credenciado)
  novo <- s$depois$artigos[s$depois$artigos$simulado, ]
  expect_equal(novo$ano, CONFIG$ano_final_janela)
  expect_true(novo$conta)
})

test_that("com 4 artigos, o novo só substitui o de menor nota", {
  a <- artigos_sim(c(1, 2, 3, 5))                     # 0.5+0.25+0.2+0.45 = 1.4
  s <- simular_publicacao(a, notas_sim, "6")          # 0.8 entra no lugar de 0.2
  expect_equal(s$depois$pontuacao, 2.0)
  expect_equal(sum(s$depois$artigos$conta), CONFIG$max_artigos)
  s0 <- simular_publicacao(a, notas_sim, "999")       # fora do SJR: nada muda
  expect_equal(s0$nota_revista, 0)
  expect_equal(s0$ganho, 0)
})

test_that("sem Lattes, a simulação parte de zero", {
  s <- simular_publicacao(NULL, notas_sim, "4")
  expect_equal(s$antes$pontuacao, 0)
  expect_equal(s$depois$pontuacao, 0.9)
  expect_equal(nota_necessaria(s$antes), CONFIG$pontuacao_minima)  # > 1: nenhuma basta
})

test_that("nota necessária usa as max_artigos - 1 melhores da janela", {
  # 0.9 + 0.8 + 0.5 = 2.2 >= 1.25: já credenciado
  expect_equal(nota_necessaria(avaliar(artigos_sim(c(4, 6, 1)), notas_sim)), 0)
  # 0.5 + 0.25 = 0.75: precisa de 0.5
  r <- avaliar(artigos_sim(c(1, 2)), notas_sim)
  expect_equal(nota_necessaria(r), 0.5)
  # e 0.5 exatamente basta
  expect_true(nota_basta(0.5, nota_necessaria(r)))
  expect_false(nota_basta(0.45, nota_necessaria(r)))
  expect_true(simular_publicacao(artigos_sim(c(1, 2)), notas_sim, "1")$depois$credenciado)
  # 4 artigos fracos (0.25+0.2+0.2+0.2 = 0.85): o novo tira o de menor nota
  r4 <- avaliar(artigos_sim(c(2, 3, 3, 3)), notas_sim)
  expect_equal(nota_necessaria(r4), 1.25 - 0.65)
  # artigos fora da janela não ajudam
  fora <- avaliar(artigos_sim(c(4, 6), ano = CONFIG$ano_final_janela + 1), notas_sim)
  expect_equal(nota_necessaria(fora), CONFIG$pontuacao_minima)
})

test_that("artigo aceito simulado como publicado no ano final da janela", {
  a <- artigos_sim(c(1, 2, 4, 6), ano = c(2023, 2024, 2026, 2019),
                   tipo = c("publicado", "publicado", "aceito", "aceito"))
  expect_equal(avaliar(a, notas_sim)$pontuacao, 0.75)
  s <- simular_aceitos(a, notas_sim)
  expect_equal(s$linha, c(3, 4))
  expect_equal(s$nota, c(0.9, 0.8))
  expect_equal(s$pontuacao, c(1.65, 1.55))
  expect_equal(s$credenciado, c(TRUE, TRUE))
  expect_equal(nrow(simular_aceitos(artigos_sim(1), notas_sim)), 0)
  expect_equal(nrow(simular_aceitos(NULL, notas_sim)), 0)
})

test_that("licenças valem na simulação", {
  a <- artigos_sim(c(4, 6), ano = 2020)    # fora da janela base
  expect_equal(simular_publicacao(a, notas_sim, "1")$depois$pontuacao, 0.5)
  lic <- data.frame(tipo = "parental", ano_inicio = 2023, meses = NA)
  expect_equal(simular_publicacao(a, notas_sim, "1", lic)$depois$pontuacao, 2.2)
})

test_that("revistas suficientes: só da área e com nota que basta", {
  rev <- data.frame(sourceid = as.character(1:5), titulo = c("A", "B", "C", "D", "E"),
                    nota = c(0.4, 0.6, 0.9, 1, 0.6),
                    area = c("Math", "Math", "Math", "Physics", NA))
  r <- revistas_suficientes(rev, "Math", 0.6)
  expect_equal(r$titulo, c("C", "B"))
  expect_equal(nrow(revistas_suficientes(rev, "Math", 1.1)), 0)
})
