# Testes das regras de credenciamento (Artigos X e Y). Dados fictícios.

# journal_nota fictício: revista 1..6 com nota fixa (não depende do ano).
notas <- data.frame(sourceid = 1:6, nota = c(0.50, 0.25, 0.24, 0.90, 0.45, 0.80))

arts <- function(sourceid, ano = 2024) {
  data.frame(sourceid = sourceid, ano = ano)
}

# A nota é calculada pelo SQL de data-raw/construir_sqlite.Rmd: estes testes
# montam um banco com uma área fictícia e leem journal_nota.
test_that("nota = Fn empírica: maior SJR da área vale 1, menor vale 1/n", {
  expect_equal(notas_de_uma_area(c(8, 6, 4, 2, 1))$nota, c(1, 0.8, 0.6, 0.4, 0.2))
  # ordem não importa; depende da posição do SJR, não da distância entre valores
  r <- notas_de_uma_area(c(1, 100, 2, 50))
  expect_equal(r$nota, c(0.25, 1, 0.5, 0.75))
  expect_equal(r$rank, c(4, 1, 3, 2))
  # uma revista "estrela" não achata a nota das demais
  expect_equal(notas_de_uma_area(c(1000, 3, 2, 1))$nota, c(1, 0.75, 0.5, 0.25))
})

test_that("nota = Fn empírica: empate, NA e área sem diferença", {
  r <- notas_de_uma_area(c(5, 5, 1, 1))
  expect_equal(r$rank, c(1, 1, 3, 3))
  expect_equal(r$nota, c(1, 1, 0.5, 0.5))  # empatadas contam juntas em Fn
  # sem SJR: fica fora de journal_nota (vale 0 nas regras) e fora do n
  expect_equal(notas_de_uma_area(c(2, NA, 1, 3))$nota, c(2/3, NA, 1/3, 1))
  expect_equal(notas_de_uma_area(3)$nota, 1)
  expect_equal(notas_de_uma_area(c(2, 2, 2))$nota, c(1, 1, 1))
})

test_that("exatamente 1.25 passa", {
  r <- avaliar(arts(c(1, 2, 2, 2)), notas)
  expect_equal(r$pontuacao, 1.25)
  expect_true(r$credenciado)
  # soma sujeita a erro de ponto flutuante (0.45 + 0.80)
  expect_true(avaliar(arts(c(5, 6)), notas)$credenciado)
})

test_that("logo abaixo de 1.25 não passa", {
  r <- avaliar(arts(c(1, 2, 2, 3)), notas)
  expect_equal(r$pontuacao, 1.24)
  expect_false(r$credenciado)
})

test_that("toda nota conta, inclusive abaixo de 0.25", {
  r <- avaliar(arts(c(3, 3, 3, 3)), notas)
  expect_equal(r$pontuacao, 0.96)
  expect_true(all(r$artigos$conta))
  m <- data.frame(sourceid = 1:2, nota = c(0.01, 0))
  expect_equal(avaliar(arts(1:2), m)$pontuacao, 0.01)
})

test_that("periódico fora do SJR vale 0", {
  r <- avaliar(arts(c(NA, 999, 4)), notas)
  expect_equal(r$artigos$nota, c(0, 0, 0.90))
  expect_equal(r$pontuacao, 0.90)
})

na_janela <- function(anos, ...) {
  avaliar(arts(4, ano = anos), notas, ...)$artigos$na_janela
}

test_that("janela base são 4 anos terminando em 2025", {
  expect_equal(tamanho_janela(), 4)
  expect_equal(anos_janela(), 2022:2025)
  expect_equal(avaliar(arts(4), notas)$janela, 2022:2025)
  expect_equal(na_janela(c(2025, 2022, 2021, 2026)), c(TRUE, TRUE, FALSE, FALSE))
})

test_that("artigo de 2026 não conta", {
  r <- avaliar(arts(4, ano = 2026), notas)
  expect_false(r$artigos$na_janela)
  expect_equal(r$pontuacao, 0)
})

# Licenças fictícias (tipo, ano de início, meses).
lic <- function(tipo, ano_inicio = 2023, meses = NA) {
  data.frame(tipo = tipo, ano_inicio = ano_inicio, meses = meses)
}
parental <- function(n = 1, ano = 2023) lic(rep("parental", n), ano)
saude <- function(meses, ano = 2023) lic("saude", ano, meses)

test_that("maternidade/paternidade dá +2 anos por licença, sem teto", {
  expect_equal(tamanho_janela(parental(1)), 6)
  expect_equal(tamanho_janela(parental(2)), 8)
  expect_equal(tamanho_janela(parental(3)), 10)
  expect_equal(avaliar(arts(4), notas, licencas = parental(1))$janela, 2020:2025)
  expect_equal(avaliar(arts(4), notas, licencas = parental(2))$janela, 2018:2025)
})

test_that("licença de saúde: 1 a 12 meses dá +1 ano, 13 dá +2, e assim por diante", {
  expect_equal(anos_licencas(saude(1)), 1)
  expect_equal(anos_licencas(saude(12)), 1)
  expect_equal(anos_licencas(saude(13)), 2)
  expect_equal(anos_licencas(saude(24)), 2)
  expect_equal(anos_licencas(saude(25)), 3)
  expect_equal(avaliar(arts(4), notas, licencas = saude(6))$janela, 2021:2025)
})

test_that("várias licenças de saúde somam os meses antes de arredondar", {
  expect_equal(anos_licencas(saude(c(3, 4), ano = c(2022, 2024))), 1)
  expect_equal(anos_licencas(saude(c(6, 7), ano = c(2022, 2024))), 2)
})

test_that("só contam licenças com início de 2022 a 2025", {
  expect_equal(anos_licencas(parental(1, ano = 2021)), 0)
  expect_equal(anos_licencas(parental(1, ano = 2026)), 0)
  expect_equal(anos_licencas(parental(1, ano = 2022)), 2)
  expect_equal(anos_licencas(parental(1, ano = 2025)), 2)
  expect_equal(anos_licencas(saude(c(12, 12), ano = c(2021, 2025))), 1)
})

test_that("todas as licenças e o PcD somam, sem teto geral", {
  todas <- rbind(parental(2), saude(c(10, 5)))
  expect_equal(anos_licencas(todas), 2 * 2 + 2)
  expect_equal(tamanho_janela(todas), 10)
  expect_equal(tamanho_janela(todas, pcd = TRUE), 11)
  expect_equal(avaliar(arts(4), notas, licencas = todas, pcd = TRUE)$janela, 2015:2025)
})

test_that("sem licença a janela fica em 4 anos", {
  expect_equal(tamanho_janela(), 4)
  expect_equal(tamanho_janela(NULL), 4)
  expect_equal(tamanho_janela(lic(character(0), numeric(0), numeric(0))), 4)
})

test_that("PcD para em 5 anos", {
  expect_equal(tamanho_janela(pcd = TRUE), 5)
  expect_equal(avaliar(arts(4), notas, pcd = TRUE)$janela, 2021:2025)
  expect_equal(na_janela(c(2021, 2020), pcd = TRUE), c(TRUE, FALSE))
})

test_that("licença inválida dá erro", {
  expect_error(anos_licencas(lic("ferias")), "Tipo de licença desconhecido: ferias")
  expect_error(anos_licencas(lic("parental", NA)), "ano de início")
  expect_error(anos_licencas(saude(NA)), "meses")
  expect_error(anos_licencas(saude(0)), "meses")
  expect_error(anos_licencas(saude(2.5)), "meses")
  expect_error(tamanho_janela(pcd = NA))
  expect_error(tamanho_janela(pcd = "sim"))
})

test_that("tipo de licença ignora caixa e espaços", {
  expect_equal(anos_licencas(lic(" Parental ")), 2)
  expect_equal(anos_licencas(lic("SAUDE", meses = 3)), 1)
})

test_that("artigo na janela ampliada: entra o do ano limite, sai o anterior", {
  expect_equal(na_janela(c(2020, 2019), licencas = parental(1)), c(TRUE, FALSE))
  expect_equal(na_janela(c(2021, 2020), licencas = saude(12)), c(TRUE, FALSE))
  expect_equal(na_janela(c(2020, 2019), licencas = saude(13)), c(TRUE, FALSE))
})

test_that("artigo de 2025 entra na janela e pontua", {
  r <- avaliar(arts(4, ano = 2025), notas)
  expect_true(r$artigos$na_janela)
  expect_true(r$artigos$conta)
  expect_equal(r$pontuacao, 0.90)
})

test_that("artigo de ano_final - tamanho fica fora da janela", {
  r <- avaliar(arts(c(4, 4), ano = c(2021, 2022)), notas)
  expect_equal(r$artigos$na_janela, c(FALSE, TRUE))
  expect_equal(r$pontuacao, 0.90)
})

test_that("artigo antigo só entra com a janela ampliada", {
  a <- arts(4, ano = 2020)
  expect_equal(avaliar(a, notas)$pontuacao, 0)
  expect_equal(avaliar(a, notas, licencas = parental(1))$pontuacao, 0.90)
})

test_that("artigo de 2020 com licença recebe a nota da revista (SJR 2022-2025)", {
  # a nota é da revista, não do ano do artigo: a tabela não tem ano
  expect_false("ano" %in% names(notas))
  r <- avaliar(arts(4, ano = 2020), notas, licencas = saude(24))
  expect_equal(r$artigos$nota, 0.90)
  expect_equal(r$pontuacao, 0.90)
})

test_that("só os 4 melhores artigos entram", {
  r <- avaliar(arts(c(2, 4, 4, 1, 4, 4)), notas)
  expect_equal(sum(r$artigos$conta), 4)
  expect_equal(r$pontuacao, 3.60)
})

test_that("o app escolhe sozinho os 4 de maior nota, em qualquer ordem", {
  r <- avaliar(arts(c(2, 4, 1, 4, 1)), notas)
  expect_equal(r$artigos$conta, c(FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(r$pontuacao, 2.80)
})

test_that("docente sem artigos não é credenciado", {
  r <- avaliar(arts(numeric(0), numeric(0)), notas)
  expect_equal(r$pontuacao, 0)
  expect_false(r$credenciado)
})

test_that("sourceid em texto casa com a nota", {
  m <- data.frame(sourceid = "21100000001", nota = 0.75)
  expect_equal(avaliar(arts("21100000001"), m)$pontuacao, 0.75)
})

test_that("artigo apenas aceito não conta na pontuação", {
  m <- data.frame(sourceid = 1:2, nota = c(0.75, 0.60))
  a <- data.frame(sourceid = 1:2, ano = 2024, tipo = c("publicado", "aceito"))
  r <- avaliar(a, m)
  expect_equal(r$pontuacao, 0.75)
  expect_false(r$credenciado)
  expect_equal(r$artigos$na_janela, c(TRUE, FALSE))
  expect_equal(r$artigos$conta, c(TRUE, FALSE))
})

# Publicado 0.75 + um segundo artigo 0.60 cujo `tipo` varia.
m_tipo <- data.frame(sourceid = 1:2, nota = c(0.75, 0.60))
arts_tipo <- function(tipo2) {
  data.frame(sourceid = 1:2, ano = 2024, tipo = c("publicado", tipo2))
}

test_that("tipo ignora caixa e espaços", {
  for (t in c("ACEITO", " aceito ", "Aceito")) {
    r <- avaliar(arts_tipo(t), m_tipo)
    expect_equal(r$pontuacao, 0.75)
    expect_false(r$credenciado)
  }
  r <- avaliar(arts_tipo(" PUBLICADO "), m_tipo)
  expect_equal(r$pontuacao, 1.35)
})

test_that("tipo como fator funciona", {
  a <- arts_tipo("aceito")
  a$tipo <- factor(a$tipo)
  r <- avaliar(a, m_tipo)
  expect_equal(r$pontuacao, 0.75)
  expect_equal(r$artigos$conta, c(TRUE, FALSE))
})

test_that("tipo desconhecido ou NA dá erro", {
  expect_error(avaliar(arts_tipo("accepted"), m_tipo),
               "Tipo de artigo desconhecido: accepted")
  expect_error(avaliar(arts_tipo(NA), m_tipo),
               "Tipo de artigo desconhecido: NA")
})

# Captcha + declaração (licença de saúde e PcD) ------------------------------

lic_mista <- data.frame(tipo = c("parental", "saude"), ano_inicio = c(2023, 2022),
                        meses = c(NA, 3))

test_that("só saúde e PcD pedem verificação", {
  expect_false(precisa_verificacao(NULL, FALSE))
  expect_false(precisa_verificacao(lic_mista[1, ], FALSE))
  expect_true(precisa_verificacao(lic_mista, FALSE))
  expect_true(precisa_verificacao(NULL, TRUE))
  expect_false(precisa_verificacao(lic_mista[0, ], FALSE))
})

test_that("sem verificação, saúde e PcD não ampliam a janela; parental sim", {
  e <- extensoes_aplicadas(lic_mista, pcd = TRUE, verificado = FALSE)
  expect_equal(e$licencas$tipo, "parental")
  expect_false(e$pcd)
  expect_equal(tamanho_janela(e$licencas, e$pcd), CONFIG$janela_base + CONFIG$anos_por_parental)
})

test_that("com verificação, tudo vale", {
  e <- extensoes_aplicadas(lic_mista, pcd = TRUE, verificado = TRUE)
  expect_equal(nrow(e$licencas), 2)
  expect_true(e$pcd)
  expect_equal(tamanho_janela(e$licencas, e$pcd), 4 + 2 + 1 + 1)
  expect_false(extensoes_aplicadas(NULL, pcd = FALSE, verificado = TRUE)$pcd)
})
