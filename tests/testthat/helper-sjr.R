# Apoio aos testes do SJR: CSVs fictícios (nada é baixado) e construção do
# banco pelo próprio data-raw/construir_sqlite.Rmd, para testar o SQL de verdade.

raiz_sjr <- normalizePath(testthat::test_path("..", ".."))
source(file.path(raiz_sjr, "R", "db.R"), encoding = "UTF-8")
source(file.path(raiz_sjr, "data-raw", "ler_sjr.R"), encoding = "UTF-8")

# Roda o Rmd (só o knitr, sem Pandoc) com a pasta de CSVs e o banco de destino.
# Usa o CONFIG em vigor no teste (o Rmd só carrega config.R se não houver um).
construir_banco <- function(pasta, destino, env = parent.frame()) {
  knit_env <- new.env(parent = env)
  knit_env$params <- list(pasta = pasta, destino = destino)
  saida <- tempfile(fileext = ".md")
  on.exit(unlink(c(saida, file.path(dirname(saida), "figure")), recursive = TRUE))
  knitr::knit(file.path(raiz_sjr, "data-raw", "construir_sqlite.Rmd"),
              output = saida, envir = knit_env, quiet = TRUE)
  invisible(destino)
}

# Cabeçalhos como no site: a coluna Publisher vem repetida; os arquivos mais
# novos trazem a coluna Areas, os antigos terminam em Categories.
cabecalho <- function(ano, areas = TRUE) {
  paste0("Rank;Sourceid;Title;Type;Issn;SJR;Total Docs. (", ano,
         ");Country;Publisher;Publisher;Categories", if (areas) ";Areas")
}

# Restringe o CONFIG às áreas e anos do exemplo até o fim do teste.
local_config_sjr <- function(codigos, anos, env = parent.frame()) {
  antigo <- CONFIG
  CONFIG$sjr_areas <<- CONFIG$sjr_areas[codigos]
  CONFIG$sjr_ano_inicial <<- min(anos)
  CONFIG$sjr_ano_final <<- max(anos)
  withr::defer(CONFIG <<- antigo, envir = env)
}

# journal_nota de uma área só (Matemática, 2023) com os SJR dados, na ordem
# dada. NA = revista sem SJR (fica sem nota).
notas_de_uma_area <- function(sjr) {
  local_config_sjr("2600", 2023)
  pasta <- withr::local_tempdir()
  ids <- as.character(seq_along(sjr))
  linhas <- sprintf('%d;%s;Revista %s;journal;-;%s;10;Brazil;Ed;Ed;"Algebra";"Mathematics"',
                    seq_along(sjr), ids, ids,
                    ifelse(is.na(sjr), "", sub(".", ",", format(sjr, scientific = FALSE, trim = TRUE), fixed = TRUE)))
  writeLines(c(cabecalho(2023), linhas), file.path(pasta, "mat.csv"), useBytes = TRUE)
  destino <- file.path(pasta, "sjr.sqlite")
  construir_banco(pasta, destino)
  con <- conectar_sjr(destino)
  withr::defer(DBI::dbDisconnect(con))  # on.exit() sem add apagaria a volta do CONFIG
  notas <- carregar_notas(con)
  notas[match(ids, notas$sourceid), c("nota", "rank")]
}
