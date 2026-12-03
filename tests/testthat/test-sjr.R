# Testes do pipeline do SJR com CSVs fictícios (nada é baixado).
# Apoio (leitura, cabeçalho, construir_banco): helper-sjr.R.

source(file.path(raiz_sjr, "data-raw", "baixar_sjr.R"), encoding = "UTF-8")

mat_2023 <- c(
  '1;100;The Annals of Statistics;journal;"00905364, 21688966";5,123;90;United States;IMS;IMS;"Statistics";"Mathematics; Decision Sciences"',
  '2;200;"Probability & Analysis";journal;"1234567X";2,5;80;Brazil;SBM;SBM;"Probability";"Mathematics"',
  '3;21100000001;Revista Fictícia;journal;"11112222";0,9;70;Brazil;Editora A;Editora A;"Algebra";"Medicine; Mathematics"',
  '4;400;Sem Nota;journal;-;;10;Brazil;Editora B;Editora B;"Geometry";"Mathematics"'
)
med_2023 <- c(
  '1;21100000001;Revista Fictícia;journal;"11112222";0,9;70;Brazil;Editora A;Editora A;"Algebra";"Medicine; Mathematics"',
  '2;500;Outra Revista;journal;"33334444";0,1;20;Brazil;Editora C;Editora C;"Cardiology";"Medicine"'
)
mat_2024 <- c(
  '1;200;"Probability & Analysis";journal;"1234567X, 99998888";3,0;85;Brazil;SBM;SBM;"Probability";"Mathematics"',
  '2;100;Annals of Statistics;journal;"00905364, 21688966";2,0;95;United States;IMS;IMS;"Statistics";"Mathematics; Decision Sciences"'
)
med_2024 <- c(
  '1;500;Outra Revista;journal;"33334444";0,1;20;Brazil;Editora C;Editora C;"Cardiology";"Medicine"'
)

# Pasta com Matemática e Medicina de 2023 e 2024, com nomes de arquivo
# quaisquer (como o navegador salva). Em 2023 o periódico 21100000001 (11
# dígitos) é 3º de 4 em Matemática e 1º de 2 em Medicina.
pasta_exemplo <- function() {
  pasta <- withr::local_tempdir(.local_envir = parent.frame())
  escrever <- function(nome, ano, linhas, areas = TRUE) {
    if (!areas) linhas <- sub(';"[^"]*"$', "", linhas)
    writeLines(c(cabecalho(ano, areas), linhas), file.path(pasta, nome), useBytes = TRUE)
  }
  escrever("scimagojr 2023  Subject Area - Mathematics.csv", 2023, mat_2023)
  escrever("scimagojr 2023  Subject Area - Medicine.csv", 2023, med_2023, areas = FALSE)
  escrever("outro (1).csv", 2024, mat_2024)
  escrever("outro (2).csv", 2024, med_2024)
  pasta
}

# O exemplo só tem 2 das 27 áreas.
local_duas_areas <- function(env = parent.frame()) {
  local_config_sjr(c("2600", "2700"), 2023:2024, env)  # o exemplo cobre 2023 e 2024
}

test_that("normalizar_titulo segue as regras do title_norm", {
  expect_equal(normalizar_titulo("The Annals of Statistics"), "annals of statistics")
  expect_equal(normalizar_titulo("Probability & Analysis"), "probability and analysis")
  expect_equal(normalizar_titulo("Revista Brasileira de Educação: Série A."),
               "revista brasileira de educacao serie a")
  expect_equal(normalizar_titulo("Theory of Games"), "theory of games")
})

test_that("normalizar_issn tira o hífen, sobe o X e rejeita lixo", {
  expect_equal(normalizar_issn(c("0090-5364", " 1234567x", "-", "123", NA)),
               c("00905364", "1234567X", NA, NA, NA))
})

test_that("renomear_por_alias acusa coluna obrigatória ausente", {
  expect_error(renomear_por_alias(data.frame(Rank = 1), ALIASES_SJR), "sourceid")
})

test_that("ler_csv_sjr usa a coluna Areas e o rank do arquivo", {
  df <- ler_csv_sjr(file.path(pasta_exemplo(), "scimagojr 2023  Subject Area - Mathematics.csv"))
  expect_equal(df$rank, 1:4)
  expect_equal(df$sjr, c(5.123, 2.5, 0.9, NA))
  expect_equal(unique(df$area), "Mathematics")
  expect_equal(unique(df$ano), 2023L)
  expect_equal(df$editora[1], "IMS")
  expect_type(df$sourceid, "character")
})

test_that("sem a coluna Areas, a área vem do nome do arquivo", {
  df <- ler_csv_sjr(file.path(pasta_exemplo(), "scimagojr 2023  Subject Area - Medicine.csv"))
  expect_equal(unique(df$area), "Medicine")
  # nome que não diz a área e sem coluna Areas: erro claro
  pasta <- pasta_exemplo()
  file.copy(file.path(pasta, "scimagojr 2023  Subject Area - Medicine.csv"),
            file.path(pasta, "download.csv"))
  expect_error(ler_csv_sjr(file.path(pasta, "download.csv")), "área")
})

test_that("ler_csv_sjr recusa o que não é CSV do SJR", {
  pasta <- pasta_exemplo()
  html <- file.path(pasta, "erro.csv")
  writeLines("<html>erro</html>", html)
  expect_error(ler_csv_sjr(html), "erro.csv")
})

test_that("arquivo repetido é ignorado e as faltas são listadas", {
  local_duas_areas()
  pasta <- pasta_exemplo()
  file.copy(file.path(pasta, "outro (1).csv"), file.path(pasta, "outro (3).csv"))
  expect_message(sjr <- ler_pasta_sjr(pasta), "Repetidos")
  expect_equal(nrow(sjr), 4 + 2 + 2 + 1)
  faltam <- faltantes_sjr(sjr, 2023:2025)
  expect_equal(faltam$ano, c(2025, 2025))
  expect_setequal(faltam$area, c("Mathematics", "Medicine"))
})

test_that("conferir_sjr gera a página de links do que falta", {
  local_duas_areas()
  pasta <- pasta_exemplo()
  expect_message(faltam <- conferir_sjr(pasta, ano_final = 2024, ano_inicial = 2022), "Faltam 2")
  expect_equal(faltam$ano, c(2022, 2022))  # 2023 e 2024 já estão na pasta
  html <- readLines(file.path(pasta, "faltam.html"), encoding = "UTF-8")
  expect_true(any(grepl("type=j&amp;area=2700&amp;year=2022", html, fixed = TRUE)))
  expect_false(any(grepl("year=2023", html, fixed = TRUE)))
  expect_message(conferir_sjr(pasta, ano_final = 2024, ano_inicial = 2023), "Completo")
  expect_false(file.exists(file.path(pasta, "faltam.html")))
})

test_that("construir_sqlite.Rmd para se faltar arquivo", {
  local_duas_areas()
  pasta <- pasta_exemplo()
  file.remove(file.path(pasta, "outro (2).csv"))
  destino <- tempfile(fileext = ".sqlite")
  expect_error(construir_banco(pasta, destino), "Faltam 1")
  expect_false(file.exists(destino))
})

test_that("construir_sqlite.Rmd monta journal, journal_issn e journal_nota", {
  destino <- file.path(withr::local_tempdir(), "sjr.sqlite")
  local_duas_areas()
  construir_banco(pasta_exemplo(), destino)
  expect_setequal(DBI::dbListTables(con <- conectar_sjr(destino)),
                  c("journal", "journal_issn", "journal_nota", "meta"))
  DBI::dbDisconnect(con)
  con <- conectar_sjr(destino)
  withr::defer(DBI::dbDisconnect(con))

  notas <- carregar_notas(con)
  nota <- function(id) notas[notas$sourceid == id, ]
  # uma linha por revista com SJR; a "Sem Nota" (400) não entra
  expect_setequal(notas$sourceid, c("100", "200", "21100000001", "500"))
  # Matemática: maior SJR de 2023-2024 de 100, 200 e 21100000001 = 5.123, 3, 0.9
  expect_equal(nota("100")$sjr_max, 5.123)
  expect_equal(nota("100")$nota, 1)      # maior SJR da área vale 1
  expect_equal(nota("200")$sjr_max, 3)   # o maior é o de 2024, não o de 2023
  expect_equal(nota("200")$nota, 2/3)    # Fn: 2 de 3 revistas com SJR <= 3
  expect_equal(c(nota("200")$rank, nota("200")$n), c(2, 3))
  # revista em duas áreas fica com a maior nota: 1ª em Medicina (1) vence
  # 3ª de 3 em Matemática (1/3)
  expect_equal(nota("21100000001")$nota, 1)
  expect_equal(nota("21100000001")$area, "Medicine")
  expect_equal(nota("500")$nota, 1 / nota("500")$n)  # menor SJR da área vale 1/n
  expect_false("quartil" %in% names(notas))

  journal <- DBI::dbGetQuery(con, "SELECT * FROM journal")
  expect_equal(nrow(journal), 5)
  # título do ano mais recente; `the` inicial e `&` normalizados
  expect_equal(journal$titulo[journal$sourceid == "100"], "Annals of Statistics")
  expect_equal(journal$title_norm[journal$sourceid == "200"], "probability and analysis")
  expect_equal(journal$title_norm[journal$sourceid == "21100000001"], "revista ficticia")

  issn <- DBI::dbGetQuery(con, "SELECT * FROM journal_issn")
  expect_setequal(issn$issn[issn$sourceid == "100"], c("00905364", "21688966"))
  expect_setequal(issn$issn[issn$sourceid == "200"], c("1234567X", "99998888"))
  expect_false("400" %in% issn$sourceid)  # sem ISSN
  expect_equal(anyDuplicated(issn), 0)

  # a base alimenta as regras; revista fora do SJR vale 0
  expect_equal(nota_artigos(c("21100000001", "999"), notas), c(1, 0))
  expect_error(DBI::dbExecute(con, "DELETE FROM journal"), "readonly")
})
